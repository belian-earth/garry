/* Nearest-neighbour reads of a source in another projection, without the
 * warper: which source pixel each target cell takes (garry_nn_map()), and
 * the cells of a source window taken through it (garry_nn_gather()). See
 * gdal_lookup_window() in R/gdal_adapter.R. */

#include <R.h>
#include <Rinternals.h>
#include <limits.h>
#include <math.h>
#include <string.h>

/* The source column and row of every cell of a w x h target window, from
 * its source coordinates at a lattice of cell centres `step` cells apart.
 * `X` and `Y` are mx x my (x fastest), in source pixels from the file's
 * first, and begin one node before the window's first cell.
 *
 * Between nodes the coordinates are bilinear. That errs by at most
 * step^2 / 8 of the second derivatives along x and y, which the nodes'
 * second differences measure: a cell nearer a pixel edge than twice that
 * could take the wrong pixel, so it is listed for the caller to transform
 * itself, as is a cell beside a node that did not transform. The rest are
 * the exact transform's own pixels.
 *
 * `geo` = (step, w, h, nx, ny, flip); rows count from the north when the
 * file is south-up (`flip`). Returns (col, row, exact): -1 where the cell
 * lies off the source, and the 0-based cells left to transform. */
SEXP garry_nn_map(SEXP X, SEXP Y, SEXP geo) {
  if (TYPEOF(X) != REALSXP || TYPEOF(Y) != REALSXP || TYPEOF(geo) != REALSXP ||
      LENGTH(geo) != 6) {
    error("double lattices and (step, w, h, nx, ny, flip) expected");
  }
  const double *g = REAL(geo);
  const R_xlen_t s = (R_xlen_t) g[0], w = (R_xlen_t) g[1], h = (R_xlen_t) g[2];
  const double nx = g[3], ny = g[4];
  const int flip = g[5] != 0;
  if (s < 1 || w < 1 || h < 1) error("an empty window has no map");
  const R_xlen_t mx = (w - 1) / s + 4, my = (h - 1) / s + 4;
  if (XLENGTH(X) != mx * my || XLENGTH(Y) != mx * my) {
    error("a %lld x %lld window at step %lld takes %lld nodes, not %lld",
          (long long) w, (long long) h, (long long) s, (long long) (mx * my),
          (long long) XLENGTH(X));
  }
  const double *x = REAL(X), *y = REAL(Y);
  const char *names[] = {"col", "row", "exact", ""};
  SEXP out = PROTECT(mkNamed(VECSXP, names));
  SEXP col = SET_VECTOR_ELT(out, 0, allocVector(INTSXP, w * h));
  SEXP row = SET_VECTOR_ELT(out, 1, allocVector(INTSXP, w * h));
  int *pc = INTEGER(col), *pr = INTEGER(row);
  /* a node's bound on the error beside it, NaN where a neighbour is not finite */
  double *ex = (double *) R_alloc(mx * my, sizeof(double));
  double *ey = (double *) R_alloc(mx * my, sizeof(double));
  for (R_xlen_t i = 0; i < mx * my; i++) ex[i] = ey[i] = NAN;
  for (R_xlen_t j = 1; j < my - 1; j++) {
    for (R_xlen_t i = 1; i < mx - 1; i++) {
      const R_xlen_t k = j * mx + i;
      ex[k] = fabs(x[k - 1] - 2 * x[k] + x[k + 1]) + fabs(x[k - mx] - 2 * x[k] + x[k + mx]);
      ey[k] = fabs(y[k - 1] - 2 * y[k] + y[k + 1]) + fabs(y[k - mx] - 2 * y[k] + y[k + mx]);
    }
  }
  R_xlen_t n_exact = 0;
  for (R_xlen_t r = 0; r < h; r++) {
    const R_xlen_t j = r / s + 1;
    const double v = (double) (r % s) / (double) s;
    for (R_xlen_t i = 1; (i - 1) * s < w; i++) {
      const R_xlen_t k = j * mx + i, q0 = (i - 1) * s;
      const R_xlen_t q1 = q0 + s < w ? q0 + s : w;
      const double bx = ex[k] + ex[k + 1] + ex[k + mx] + ex[k + mx + 1];
      const double by = ey[k] + ey[k + 1] + ey[k + mx] + ey[k + mx + 1];
      int *c = pc + r * w, *o = pr + r * w;
      if (!R_FINITE(bx) || !R_FINITE(by)) {
        for (R_xlen_t q = q0; q < q1; q++) c[q] = -2;
        n_exact += q1 - q0;
        continue;
      }
      const double tx = fmax(fmax(ex[k], ex[k + 1]), fmax(ex[k + mx], ex[k + mx + 1])) / 4 + 1e-6;
      const double ty = fmax(fmax(ey[k], ey[k + 1]), fmax(ey[k + mx], ey[k + mx + 1])) / 4 + 1e-6;
      /* a jump between nodes (a longitude's wrap): no interpolation holds */
      if (tx >= 0.5 || ty >= 0.5) {
        for (R_xlen_t q = q0; q < q1; q++) c[q] = -2;
        n_exact += q1 - q0;
        continue;
      }
      const double x0 = x[k] + v * (x[k + mx] - x[k]);
      const double y0 = y[k] + v * (y[k + mx] - y[k]);
      const double dx = (x[k + 1] + v * (x[k + mx + 1] - x[k + 1]) - x0) / (double) s;
      const double dy = (y[k + 1] + v * (y[k + mx + 1] - y[k + 1]) - y0) / (double) s;
      for (R_xlen_t q = q0; q < q1; q++) {
        const double px = x0 + (double) (q - q0) * dx, py = y0 + (double) (q - q0) * dy;
        if (px < -tx || py < -ty || px > nx + tx || py > ny + ty) {
          c[q] = o[q] = -1;
          continue;
        }
        const double fx = floor(px), fy = floor(py);
        if (px - fx < tx || fx + 1 - px < tx || py - fy < ty || fy + 1 - py < ty) {
          c[q] = -2;
          n_exact++;
          continue;
        }
        /* a whole tolerance inside its pixel, so inside the source or out */
        if (fx < 0 || fy < 0 || fx >= nx || fy >= ny) {
          c[q] = o[q] = -1;
          continue;
        }
        c[q] = (int) fx;
        o[q] = (int) (flip ? ny - 1 - fy : fy);
      }
    }
  }
  SEXP exact = SET_VECTOR_ELT(out, 2, allocVector(REALSXP, n_exact));
  double *pe = REAL(exact);
  for (R_xlen_t i = 0, m = 0; i < w * h; i++) {
    if (pc[i] == -2) {
      pe[m++] = (double) i;
      pc[i] = pr[i] = -1;
    }
  }
  UNPROTECT(1);
  return out;
}

/* Set the cells `exact` of a map (garry_nn_map()) from their own source
 * coordinates, in place, as GDAL's nearest kernel takes a pixel: within 1e-10
 * before a pixel edge counts as past it, so a cell on the source's far edge is
 * off it.
 * `geo` = (nx, ny, flip). */
SEXP garry_nn_fix(SEXP map, SEXP X, SEXP Y, SEXP geo) {
  int *pc = INTEGER(VECTOR_ELT(map, 0)), *pr = INTEGER(VECTOR_ELT(map, 1));
  const double *pe = REAL(VECTOR_ELT(map, 2)), *x = REAL(X), *y = REAL(Y);
  const R_xlen_t n = XLENGTH(VECTOR_ELT(map, 2));
  const double nx = REAL(geo)[0], ny = REAL(geo)[1];
  const int flip = REAL(geo)[2] != 0;
  if (XLENGTH(X) != n || XLENGTH(Y) != n) error("one coordinate a cell expected");
  for (R_xlen_t i = 0; i < n; i++) {
    const R_xlen_t k = (R_xlen_t) pe[i];
    pc[k] = pr[k] = -1;
    if (!R_FINITE(x[i]) || !R_FINITE(y[i]) || x[i] < 0 || y[i] < 0 ||
        x[i] + 1e-10 > nx || y[i] + 1e-10 > ny) {
      continue;
    }
    const double fx = fmin(floor(x[i] + 1e-10), nx - 1);
    const double fy = fmin(floor(y[i] + 1e-10), ny - 1);
    pc[k] = (int) fx;
    pr[k] = (int) (flip ? ny - 1 - fy : fy);
  }
  return map;
}

/* The source window a part of the map takes: (first col, first row, width,
 * height, cells), no cells where it lies off the source. `geo` = (w, q0, r0,
 * q1, r1), the map's width and the part's columns and rows. */
SEXP garry_nn_box(SEXP map, SEXP geo) {
  const int *pc = INTEGER(VECTOR_ELT(map, 0)), *pr = INTEGER(VECTOR_ELT(map, 1));
  const double *g = REAL(geo);
  const R_xlen_t w = (R_xlen_t) g[0];
  int c0 = INT_MAX, r0 = INT_MAX, c1 = -1, r1 = -1;
  double n = 0;
  for (R_xlen_t r = (R_xlen_t) g[2]; r < (R_xlen_t) g[4]; r++) {
    for (R_xlen_t i = r * w + (R_xlen_t) g[1]; i < r * w + (R_xlen_t) g[3]; i++) {
      if (pc[i] < 0) continue;
      n++;
      if (pc[i] < c0) c0 = pc[i];
      if (pc[i] > c1) c1 = pc[i];
      if (pr[i] < r0) r0 = pr[i];
      if (pr[i] > r1) r1 = pr[i];
    }
  }
  SEXP out = allocVector(REALSXP, 5);
  double *o = REAL(out);
  o[0] = n ? c0 : 0;
  o[1] = n ? r0 : 0;
  o[2] = n ? (double) c1 - c0 + 1 : 0;
  o[3] = n ? (double) r1 - r0 + 1 : 0;
  o[4] = n;
  return out;
}

/* Lay the valid (non-NaN) cells a part of the map takes from `src`, the
 * (nb, box height, box width) f32 payload of its garry_nn_box(), over the
 * (nb, y, x) f32 buffer `dst`, in place: garry_paste_f32() through the map.
 * `geo` = (nb, x, y, c0, r0, w, q0, r0 and q1, r1 of the part, then the
 * box's col, row, width, height), the map's first cell being (c0, r0) of
 * `dst`. */
SEXP garry_nn_gather(SEXP dst, SEXP src, SEXP map, SEXP geo) {
  if (TYPEOF(dst) != RAWSXP || TYPEOF(src) != RAWSXP || LENGTH(geo) != 14) {
    error("raw f32 payloads and 14 numbers of geometry expected");
  }
  const int *pc = INTEGER(VECTOR_ELT(map, 0)), *pr = INTEGER(VECTOR_ELT(map, 1));
  const double *g = REAL(geo);
  const R_xlen_t nb = (R_xlen_t) g[0], x = (R_xlen_t) g[1], y = (R_xlen_t) g[2];
  const R_xlen_t c0 = (R_xlen_t) g[3], r0 = (R_xlen_t) g[4], w = (R_xlen_t) g[5];
  const R_xlen_t q0 = (R_xlen_t) g[6], p0 = (R_xlen_t) g[7];
  const R_xlen_t q1 = (R_xlen_t) g[8], p1 = (R_xlen_t) g[9];
  const R_xlen_t bc = (R_xlen_t) g[10], br = (R_xlen_t) g[11];
  const R_xlen_t bw = (R_xlen_t) g[12], bh = (R_xlen_t) g[13];
  if (c0 < 0 || r0 < 0 || c0 + w > x || r0 + p1 > y || q0 < 0 || p0 < 0 ||
      q1 > w || p1 * w > XLENGTH(VECTOR_ELT(map, 0)) ||
      XLENGTH(dst) != nb * x * y * 4 || XLENGTH(src) != nb * bw * bh * 4) {
    error("a map at (%lld, %lld) does not fit a %lld x %lld window",
          (long long) c0, (long long) r0, (long long) x, (long long) y);
  }
  const float *s = (const float *) RAW(src);
  float *d = (float *) RAW(dst);
  for (R_xlen_t b = 0; b < nb; b++) {
    const float *sp = s + b * bw * bh;
    for (R_xlen_t r = p0; r < p1; r++) {
      const int *c = pc + r * w, *o = pr + r * w;
      float *dr = d + (b * y + r0 + r) * x + c0;
      for (R_xlen_t q = q0; q < q1; q++) {
        if (c[q] < 0) continue;
        const R_xlen_t i = (R_xlen_t) o[q] - br, k = (R_xlen_t) c[q] - bc;
        if (i < 0 || k < 0 || i >= bh || k >= bw) error("a cell lies outside its source window");
        const float v = sp[i * bw + k];
        if (!isnan(v)) dr[q] = v;
      }
    }
  }
  return dst;
}
