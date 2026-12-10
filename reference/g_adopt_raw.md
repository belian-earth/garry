# Hand C memory to an AnvlArray with no R copy.

`mem` holds `prod(dim)` elements of `dtype` in ROW-major element order,
aligned to 64 bytes. The array owns it from here. On the CPU XLA reads
those bytes in place and
[`g_delete()`](https://belian-earth.github.io/garry/reference/g_delete.md)
frees them with no gc; on another device they are copied there once and
freed as soon as the copy lands. R's heap never holds them, so a read
need not wait for a collection to go.

## Usage

``` r
g_adopt_raw(mem, bytes, release, dtype, dim, device = NULL)
```

## Arguments

- mem:

  External pointer to the memory, cleared on success. Its finalizer must
  do nothing on a null address.

- bytes:

  Size of `mem`.

- release:

  External pointer to the C function that frees `mem`. It can run on an
  XLA thread, so it must not touch R.

- dtype:

  garry dtype string; only `"f32"` for now.

- dim:

  Integer dims, `[nr, nc]` or `[t, nr, nc]`.

- device:

  `NULL` for the default device, or the device to adopt onto.

## Value

An `AnvlArray` on `device`.
