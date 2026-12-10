/* Adoption: hand memory that C code owns, and its ownership, to a PJRT buffer,
 * through pjrt's C interface (pjrt/api.h). On a CPU the buffer is the memory,
 * read-only, with no copy, and XLA calls `release` when the buffer's last use
 * ends: at pjrt_buffer_delete(), at its finalizer, or later if an execution
 * still reads it. On another device the memory is copied there once and
 * released when that copy is done. `release` may run on an XLA thread, so it
 * must not touch R. */
#include <R.h>
#include <Rinternals.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

#include "pjrt/api.h"

typedef struct {
  const PJRT_Api *api;
  void (*release)(void *);
  void *p;
} adopt_done;

static void error_destroy(const PJRT_Api *api, PJRT_Error *err) {
  PJRT_Error_Destroy_Args d = {0};
  d.struct_size = PJRT_Error_Destroy_Args_STRUCT_SIZE;
  d.error = err;
  api->PJRT_Error_Destroy_(&d);
}

/* Copies the message out and frees the error; the caller raises. */
static void error_text(const PJRT_Api *api, PJRT_Error *err, char *buf, size_t n) {
  PJRT_Error_Message_Args m = {0};
  m.struct_size = PJRT_Error_Message_Args_STRUCT_SIZE;
  m.error = err;
  api->PJRT_Error_Message_(&m);
  snprintf(buf, n, "%.*s", (int) m.message_size, m.message);
  error_destroy(api, err);
}

static void event_destroy(const PJRT_Api *api, PJRT_Event *ev) {
  PJRT_Event_Destroy_Args d = {0};
  d.struct_size = PJRT_Event_Destroy_Args_STRUCT_SIZE;
  d.event = ev;
  api->PJRT_Event_Destroy_(&d);
}

static void event_await(const PJRT_Api *api, PJRT_Event *ev) {
  PJRT_Event_Await_Args a = {0};
  a.struct_size = PJRT_Event_Await_Args_STRUCT_SIZE;
  a.event = ev;
  PJRT_Error *err = api->PJRT_Event_Await_(&a);
  if (err != NULL) error_destroy(api, err);
}

static void buffer_destroy(const PJRT_Api *api, PJRT_Buffer *b) {
  PJRT_Buffer_Destroy_Args d = {0};
  d.struct_size = PJRT_Buffer_Destroy_Args_STRUCT_SIZE;
  d.buffer = b;
  PJRT_Error *err = api->PJRT_Buffer_Destroy_(&d);
  if (err != NULL) error_destroy(api, err);
}

/* Destroys a buffer that never left us and waits until XLA has let go of its
 * memory, which then still belongs to `mem`. */
static void abandon(const PJRT_Api *api, PJRT_Buffer *b, PJRT_Event *done) {
  buffer_destroy(api, b);
  event_await(api, done);
  event_destroy(api, done);
}

/* pjrt's message for the call that just failed. Every interface call
 * clears it, so read it before the next one. */
static void pjrt_fail(void) {
  const char *e = pjrt_c_last_error();
  Rf_error("pjrt: %s", e == NULL ? "unknown error" : e);
}

/* PJRT passes the callback ownership of `error`. */
static void on_done(PJRT_Error *error, void *arg) {
  adopt_done *d = (adopt_done *) arg;
  if (error != NULL) error_destroy(d->api, error);
  d->release(d->p);
  free(d);
}

/* `mem` (external pointer) holds `bytes` of f32 row-major `dims`; `release`
 * (an R_MakeExternalPtrFn) frees it. On success `mem` is cleared; on any error
 * it keeps the memory and `release` is not called. */
SEXP garry_pjrt_adopt(SEXP client, SEXP device, SEXP mem, SEXP bytes_, SEXP release,
                      SEXP dims_, SEXP cpu_) {
  /* pjrt is loaded by now (the R caller used it), so the interface can be
   * checked against the version garry was built with. */
  static int checked = 0;
  if (!checked) {
    pjrt_c_api_init();
    checked = 1;
  }
  const PJRT_Api *api = pjrt_c_client_api(client);
  if (api == NULL) pjrt_fail();
  PJRT_Client *c = pjrt_c_client(client);
  if (c == NULL) pjrt_fail();
  PJRT_Device *dev = pjrt_c_device(device);
  if (dev == NULL) pjrt_fail();
  void *data = R_ExternalPtrAddr(mem);
  void (*rel)(void *) = (void (*)(void *)) R_ExternalPtrAddrFn(release);
  if (data == NULL || rel == NULL) {
    Rf_error("`mem` or `release` is a null pointer");
  }
  const int cpu = Rf_asLogical(cpu_);
  if (cpu && (uintptr_t) data % 64 != 0) {
    Rf_error("`mem` must be aligned to 64 bytes");
  }
  if (TYPEOF(dims_) != REALSXP || LENGTH(dims_) > 8) {
    Rf_error("`dims` must be a double vector of at most 8 dimensions");
  }
  const int rank = LENGTH(dims_);
  int64_t dims[8];
  double need = 4;
  for (int i = 0; i < rank; i++) {
    dims[i] = (int64_t) REAL(dims_)[i];
    need *= REAL(dims_)[i];
  }
  if (need != Rf_asReal(bytes_)) {
    Rf_error("`mem` holds %.0f bytes but the shape needs %.0f", Rf_asReal(bytes_), need);
  }

  adopt_done *d = malloc(sizeof *d);
  if (d == NULL) {
    Rf_error("no memory");
  }
  d->api = api;
  d->release = rel;
  d->p = data;

  PJRT_Client_BufferFromHostBuffer_Args a = {0};
  a.struct_size = PJRT_Client_BufferFromHostBuffer_Args_STRUCT_SIZE;
  a.client = c;
  a.data = data;
  a.type = PJRT_Buffer_Type_F32;
  a.dims = dims;
  a.num_dims = (size_t) rank;
  a.host_buffer_semantics = cpu ? PJRT_HostBufferSemantics_kImmutableZeroCopy
                                : PJRT_HostBufferSemantics_kImmutableUntilTransferCompletes;
  a.device = dev;
  char msg[512];
  PJRT_Error *err = api->PJRT_Client_BufferFromHostBuffer_(&a);
  if (err != NULL) {
    free(d);
    error_text(api, err, msg, sizeof msg);
    Rf_error("adoption refused: %s", msg);
  }
  if (a.done_with_host_buffer == NULL) {
    free(d);
    buffer_destroy(api, a.buffer);
    Rf_error("PJRT gave no done_with_host_buffer event");
  }
  if (cpu) {
    PJRT_Buffer_UnsafePointer_Args u = {0};
    u.struct_size = PJRT_Buffer_UnsafePointer_Args_STRUCT_SIZE;
    u.buffer = a.buffer;
    err = api->PJRT_Buffer_UnsafePointer_(&u);
    if (err != NULL || u.buffer_pointer != (uintptr_t) data) {
      if (err != NULL) error_destroy(api, err);
      abandon(api, a.buffer, a.done_with_host_buffer);
      free(d);
      Rf_error("PJRT copied adopted memory instead of aliasing it");
    }
  }

  SEXP buf = PROTECT(pjrt_c_buffer_wrap(client, a.buffer));
  if (buf == R_NilValue) {
    /* A failed wrap leaves the buffer with us. */
    const char *e = pjrt_c_last_error();
    snprintf(msg, sizeof msg, "%s", e == NULL ? "unknown error" : e);
    abandon(api, a.buffer, a.done_with_host_buffer);
    free(d);
    Rf_error("pjrt: %s", msg);
  }
  PJRT_Event_OnReady_Args o = {0};
  o.struct_size = PJRT_Event_OnReady_Args_STRUCT_SIZE;
  o.event = a.done_with_host_buffer;
  o.callback = on_done;
  o.user_arg = d;
  err = api->PJRT_Event_OnReady_(&o);
  event_destroy(api, a.done_with_host_buffer);
  if (err != NULL) {
    /* Nothing will release the memory, and the buffer may still read it:
     * leave it to neither owner. */
    free(d);
    R_ClearExternalPtr(mem);
    error_text(api, err, msg, sizeof msg);
    Rf_error("pjrt: %s", msg);
  }
  /* Cleared last: nothing after it can fail with the memory unowned. */
  R_ClearExternalPtr(mem);
  UNPROTECT(1);
  return buf;
}
