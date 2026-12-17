# The anvl parity harness: every op in the vocabulary, traced through
# jit(), must match the pure-R oracle on NaN-bearing inputs to f32
# tolerance. Extends test-ops-oracle.R (decision D9/D14).


.f32tol <- 1e-5

.parity2d <- function(seed = 30, n = 24, m = 17, frac = 0.25) {
  set.seed(seed)
  x <- matrix(runif(n * m), n, m)
  x[sample(length(x), length(x) * frac)] <- NaN
  x
}

test_that("elementwise ops match under tracing", {
  x <- .parity2d()
  y <- .parity2d(seed = 31)

  jf <- g_jit(function(inputs) {
    a <- inputs[[1L]]; b <- inputs[[2L]]
    list(
      arith  = (a - b) / (a + b + 2),
      select = g_ifelse(g_is_nodata(a), 0, a),
      isnd   = g_cast(g_is_nodata(a), "f32"),
      casted = g_cast(a * 10, "i32")
    )
  })
  got <- g_download(jf(list(g_upload(x, "f32"), g_upload(y, "f32"))))

  expect_equal(got$arith, (x - y) / (x + y + 2), tolerance = .f32tol)
  expect_equal(got$select, g_ifelse(g_is_nodata(x), 0, x),
               tolerance = .f32tol)
  expect_equal(got$isnd, matrix(as.numeric(is.nan(x)), nrow(x)),
               tolerance = 0)
  # i32 cast truncates toward zero; NaN cells are undefined in XLA int
  # casts, so compare valid cells only.
  ok <- !is.nan(x)
  expect_equal(got$casted[ok], trunc(x[ok] * 10), tolerance = 0)
})

test_that("pad and shifted slices match under tracing", {
  x <- .parity2d(seed = 32, frac = 0)
  n <- nrow(x); m <- ncol(x)
  jf <- g_jit(function(inputs) {
    xp <- g_pad(inputs[[1L]], 1L, value = 0)
    list(
      centre = g_shift_slice(xp, 0L, 0L, n, m, 1L),
      ne     = g_shift_slice(xp, -1L, 1L, n, m, 1L)
    )
  })
  got <- g_download(jf(list(g_upload(x, "f32"))))
  xp <- g_pad(x, 1L, value = 0)
  expect_equal(got$centre, x, tolerance = .f32tol)
  expect_equal(got$ne, g_shift_slice(xp, -1L, 1L, n, m, 1L),
               tolerance = .f32tol)
})

test_that("reductions match under tracing (2D and 3D, nan_rm both ways)", {
  x <- .parity2d(seed = 33)
  set.seed(34)
  a3 <- array(runif(5 * 12 * 9), c(5, 12, 9))
  a3[sample(length(a3), 120)] <- NaN

  jf <- g_jit(function(inputs) {
    x2 <- inputs[[1L]]; x3 <- inputs[[2L]]
    list(
      s  = g_sum(x2, nan_rm = TRUE),
      mn = g_mean(x2, nan_rm = TRUE),
      lo = g_min(x2, nan_rm = TRUE),
      hi = g_max(x2, nan_rm = TRUE),
      ct = g_count(x2),
      tmean = g_mean(x3, dims = 1L, nan_rm = TRUE),
      tmed  = g_median(x3, dims = 1L, nan_rm = TRUE),
      poison = g_mean(x2)                     # NaN propagates
    )
  })
  got <- g_download(jf(list(g_upload(x, "f32"), g_upload(a3, "f32"))))

  expect_equal(got$s, g_sum(x, nan_rm = TRUE), tolerance = .f32tol)
  expect_equal(got$mn, g_mean(x, nan_rm = TRUE), tolerance = .f32tol)
  expect_equal(got$lo, g_min(x, nan_rm = TRUE), tolerance = .f32tol)
  expect_equal(got$hi, g_max(x, nan_rm = TRUE), tolerance = .f32tol)
  expect_equal(got$ct, g_count(x), tolerance = 0)
  expect_equal(got$tmean, g_mean(a3, dims = 1L, nan_rm = TRUE),
               tolerance = .f32tol)
  oracle_med <- g_median(a3, dims = 1L, nan_rm = TRUE)
  expect_equal(got$tmed, oracle_med, tolerance = .f32tol)
  expect_true(is.nan(got$poison))
})

# Comparators (i, j) of .sort_pairs() run over the rows of `x`: wires are
# columns, the lesser value stays at i.
.run_net <- function(x, pairs) {
  for (cp in pairs) {
    lo <- pmin(x[, cp[[1L]]], x[, cp[[2L]]])
    x[, cp[[2L]]] <- pmax(x[, cp[[1L]]], x[, cp[[2L]]])
    x[, cp[[1L]]] <- lo
  }
  x
}

test_that("every sorting network sorts", {
  # The 0-1 principle: a comparator network that sorts all 2^n binary inputs
  # sorts every input, so this is a proof up to n = 16, with no XLA.
  for (n in 2:16) {
    bits <- as.matrix(do.call(expand.grid, rep(list(0:1), n)))
    out <- .run_net(bits, garry:::.sort_pairs(n))
    expect_false(any(out[, -n] > out[, -1L]), info = n)
  }
  # Past that 2^n inputs are too many: random permutations, at every size
  # g_median runs a network for.
  set.seed(37)
  for (n in 17:garry:::.g_median_net_max) {
    perms <- t(replicate(500L, sample.int(n)))
    expect_identical(
      .run_net(perms, garry:::.sort_pairs(n)),
      matrix(seq_len(n), 500L, n, byrow = TRUE),
      info = n
    )
  }
})

test_that("a plane is picked by index at every length", {
  for (n in 1:garry:::.g_median_net_max) {
    planes <- lapply(seq_len(n) - 1L, function(v) array(v, n))
    i <- array(seq_len(n) - 1L, n)
    expect_equal(garry:::.g_pick_plane(planes, i), i, info = n)
  }
})

test_that("g_median's sorting network matches anvl's median exactly", {
  # Each row of a sweep is a cold compile, and the larger networks are the
  # slow ones. A network depends only on n, so the sweep is over n: the other
  # axes and the dtype each join once.
  same <- function(a, dt = "f32", ax = 1L, rm = TRUE) {
    jf <- g_jit(function(inputs) {
      list(
        net = g_median(inputs[[1L]], dims = ax, nan_rm = rm),
        anvl = anvl::nv_median(inputs[[1L]], axes = ax, nan_rm = rm)
      )
    })
    got <- g_download(jf(list(g_upload(a, dt))))
    expect_identical(got$net, got$anvl, info = paste(dt, ax, rm, dim(a)[[1L]]))
    got
  }
  set.seed(36)
  holed <- function(n) {
    a <- array(round(rnorm(n * 6 * 5), 1), c(n, 6L, 5L)) # ties included
    a[sample(length(a), length(a) %/% 4)] <- NaN
    a[, 1L, 1L] <- NaN # an all-NaN slice
    a
  }
  for (n in c(2L, 3L, 7L, 13L, 16L, 32L, 48L, 64L, garry:::.g_median_net_max)) {
    a <- holed(n)
    same(a)
    same(a, rm = FALSE)
  }
  a <- holed(7L)
  same(a, ax = 2L)
  same(a, ax = 3L)
  a <- holed(13L)
  same(a, "f64")
  same(a, "f64", rm = FALSE)
  # integer input: a median between two integers comes back as f32
  q <- array(sample(0:9, 7 * 4 * 3, TRUE), c(7L, 4L, 3L))
  same(q, "i16", rm = FALSE)
  # two middle values near the f32 limit: the average stays finite
  got <- same(array(c(1, 3e38, 3.1e38, 3.2e38), c(4L, 1L, 1L)), rm = FALSE)
  expect_true(is.finite(got$net))
})

test_that("bitwise family matches under tracing", {
  set.seed(35)
  qa <- matrix(sample(0:65535, 60, replace = TRUE), 6, 10)

  jf <- g_jit(function(inputs) {
    q <- inputs[[1L]]
    list(
      cloud = g_bitand(g_shiftr(q, 10L), 1L),
      orred = g_bitor(q, 255L),
      xored = g_bitxor(q, 43690L),
      shl   = g_shiftl(g_shiftr(q, 4L), 4L)
    )
  })
  got <- g_download(jf(list(g_upload(qa, "i32"))))

  expect_equal(got$cloud, g_bitand(g_shiftr(qa, 10L), 1L), tolerance = 0)
  expect_equal(got$orred, g_bitor(qa, 255L), tolerance = 0)
  expect_equal(got$xored, g_bitxor(qa, 43690L), tolerance = 0)
  expect_equal(got$shl, g_shiftl(g_shiftr(qa, 4L), 4L), tolerance = 0)
})

test_that("g_ifelse with two scalar branches runs traced", {
  x <- lazy_source(fixture_gradient_f32())
  y <- lazy_map(x, fn = function(v) g_ifelse(v > 2000, 1, 0), dtype = "f32")
  got <- collect(y)
  expect_equal(as.vector(got), as.numeric(as.vector(collect(x)) > 2000), ignore_attr = TRUE)
})

test_that("g_pad, g_stack and the pred cast agree with their oracles", {
  traced <- function(f, x) {
    jf <- garry:::g_jit(function(inputs) list(out = f(inputs[[1L]])))
    g_download(jf(list(g_upload(x, "f32"))))$out
  }
  cube <- array(c(1, NaN, 3:12), c(3, 2, 2))
  expect_equal(
    traced(function(x) g_pad(x, 1L, value = -1), cube),
    g_pad(cube, 1L, value = -1),
    ignore_attr = TRUE
  )
  m <- matrix(c(0, 2, NaN, -1), 2, 2)
  expect_equal(
    traced(function(x) g_cast(g_cast(x, "pred"), "f32"), m),
    g_cast(g_cast(m, "pred"), "f32") + 0,
    ignore_attr = TRUE
  )
  expect_identical(g_stack(list(1, 2, 3)), c(1, 2, 3))
  # the new axis leads, traced or not
  want <- array(c(rbind(as.vector(m), as.vector(m) * 2)), c(2L, 2L, 2L))
  expect_equal(g_stack(list(m, m * 2)), want, ignore_attr = TRUE)
  expect_equal(
    traced(function(x) g_stack(list(x, x * 2)), m),
    want,
    ignore_attr = TRUE
  )
})
