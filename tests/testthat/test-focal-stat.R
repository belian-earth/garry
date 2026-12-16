# focal_stat() and focal_map(offsets = ), held to a plain R window loop that
# drops the cells past the raster edge, as NaN cells, from each window.

.fs_stats <- c("median", "mean", "sum", "min", "max", "count")

.ref_focal_stat <- function(m, stat, window, nan_rm = TRUE) {
  h <- window %/% 2L
  f <- function(v) {
    n <- sum(!is.na(v))
    if (stat == "count") return(n)
    if (!nan_rm && n < length(v)) return(NaN)
    v <- v[!is.na(v)]
    if (!n) return(if (stat == "sum") 0 else NaN)
    switch(stat, median = stats::median(v), mean = mean(v), sum = sum(v), min = min(v), max = max(v))
  }
  pad <- matrix(NaN, nrow(m) + 2L * h[[1L]], ncol(m) + 2L * h[[2L]])
  pad[h[[1L]] + seq_len(nrow(m)), h[[2L]] + seq_len(ncol(m))] <- m
  out <- m
  for (i in seq_len(nrow(m))) for (j in seq_len(ncol(m))) {
    out[i, j] <- f(pad[i + 0:(window[[1L]] - 1L), j + 0:(window[[2L]] - 1L)])
  }
  out
}

# 23 x 17 noise: a tenth of it holes, and a block of nodata that some
# windows fall wholly inside.
.fs_plane <- function() {
  set.seed(71)
  m <- .as_f32(matrix(rnorm(23 * 17, 10, 4), 23, 17))
  m[sample(length(m), 40)] <- NaN
  m[8:16, 5:12] <- NaN
  m
}

.fs_source <- function(m = .fs_plane()) .slice_sources(array(m, c(1L, dim(m))))[[1L]]

test_that("focal_stat matches a window loop, across chunk seams", {
  m <- .fs_plane()
  x <- .fs_source(m)
  for (w in list(c(3L, 3L), c(7L, 1L), c(1L, 5L), c(5L, 3L))) {
    for (stat in .fs_stats) {
      for (nan_rm in c(TRUE, FALSE)) {
        expect_plan(
          focal_stat(x, stat, window = w, nan_rm = nan_rm),
          .ref_focal_stat(m, stat, w, nan_rm), "f32", px = 40, file = FALSE,
          info = paste(stat, paste(w, collapse = "x"), nan_rm), tolerance = 1e-6
        )
      }
    }
  }
  expect_true(anyNA(.ref_focal_stat(m, "median", c(3L, 3L))))
})

test_that("the window body gives the same untraced", {
  m <- .fs_plane()
  off <- expand.grid(dx = -1:1, dy = -2:2)
  pad <- g_pad(m, 2L, NaN)
  sh <- lapply(seq_len(nrow(off)), function(i) {
    g_shift_slice(pad, off$dy[[i]], off$dx[[i]], nrow(m), ncol(m), 2L)
  })
  for (stat in .fs_stats) {
    for (nan_rm in c(TRUE, FALSE)) {
      .expect_cells(
        .focal_stat_fn(stat, nan_rm)(sh), .ref_focal_stat(m, stat, c(5L, 3L), nan_rm),
        paste(stat, nan_rm), tolerance = 1e-12
      )
    }
  }
})

test_that("a window of one cell is the cell", {
  m <- .fs_plane()
  for (stat in c("median", "mean", "min")) {
    expect_plan(focal_stat(.fs_source(m), stat, window = 1L), m, "f32", file = FALSE, info = stat)
  }
})

test_that("an infinite cell counts as valid", {
  m <- .fs_plane()
  m[3, 3] <- Inf
  m[20, 15] <- -Inf
  x <- .fs_source(m)
  for (stat in c("median", "mean", "min", "max", "count")) {
    expect_plan(focal_stat(x, stat), .ref_focal_stat(m, stat, c(3L, 3L)), "f32", file = FALSE,
                info = stat, tolerance = 1e-6)
  }
})

test_that("the largest median runs, and a larger one is refused", {
  m <- .fs_plane()
  x <- .fs_source(m)
  expect_plan(focal_stat(x, window = 9L), .ref_focal_stat(m, "median", c(9L, 9L)), "f32",
              file = FALSE, tolerance = 1e-6)
  expect_error(focal_stat(x, window = 11L), "at most 81 cells")
})

test_that("a wide window of the other statistics runs as two passes", {
  m <- .fs_plane()
  x <- .fs_source(m)
  for (stat in setdiff(.fs_stats, "median")) {
    y <- focal_stat(x, stat, window = c(11L, 15L))
    expect_plan(y, .ref_focal_stat(m, stat, c(11L, 15L)), "f32", px = 120, file = FALSE,
                info = stat, tolerance = 1e-6)
  }
  expect_identical(.stage_flops_per_px(y@graph, y@node_id), 15)
})

test_that("maps around the window see the raster edge as nodata", {
  # the map before it fills every hole, so only the edge cuts windows
  m <- .fs_plane()
  x <- .fs_source(m)
  d <- lazy_map(x, fn = function(v) g_ifelse(g_is_nodata(v), 0, v))
  z <- focal_stat(d, "median", window = c(7L, 1L))
  got <- lazy_map(x, z, fn = function(v, z) g_ifelse(g_is_nodata(v), v, v - z))
  filled <- ifelse(is.na(m), 0, m)
  expect_plan(got, m - .ref_focal_stat(filled, "median", c(7L, 1L)), "f32", px = 40,
              file = FALSE, tolerance = 1e-5)
})

test_that("focal_stat filters integers, stacks and datasets", {
  v <- matrix(seq_len(80L) %% 13L, 8, 10)
  i16 <- lazy_source(fixture_tile(t(v), "Int16", nx = 10L, ny = 8L))
  expect_plan(focal_stat(i16, "mean"), .ref_focal_stat(v, "mean", c(3L, 3L)), "f32",
              file = FALSE, tolerance = 1e-6)

  cube <- .hampel_cube()
  want <- cube
  for (k in seq_len(dim(cube)[[1L]])) want[k, , ] <- .ref_focal_stat(cube[k, , ], "median", c(5L, 1L))
  expect_plan(focal_stat(.hampel_stack(), window = c(5L, 1L)), .outer_last(want), "f32",
              px = 30, file = FALSE, tolerance = 1e-6)

  fx <- fixture_multiband()
  grid <- grid_spec("EPSG:32632", extent = c(500000, 4599600, 500600, 4600000), dims = c(60L, 40L))
  ds <- lazy_dataset(fx$path, grid)
  b <- names(ds)
  one <- focal_stat(ds, "max", window = c(1L, 3L), bands = b[[1L]])
  expect_equal(collect(one[[b[[1L]]]]), collect(focal_stat(ds[[b[[1L]]]], "max", window = c(1L, 3L))))
  expect_equal(collect(one[[b[[2L]]]]), collect(ds[[b[[2L]]]]))
})

test_that("focal_map passes fn the offsets' shifts in row order", {
  m <- .fs_plane()
  off <- rbind(c(2, 0), c(-1, 1))
  x <- focal_map(.fs_source(m), fn = function(sh) sh[[1L]] - 2 * sh[[2L]], radius = 2L, offsets = off)
  at <- function(dy, dx) {
    i <- row(m) + dy
    j <- col(m) + dx
    ok <- i >= 1 & i <= nrow(m) & j >= 1 & j <= ncol(m)
    out <- m * NaN
    out[ok] <- m[cbind(i[ok], j[ok])]
    out
  }
  expect_plan(x, at(2, 0) - 2 * at(-1, 1), "f32", px = 40, file = FALSE, tolerance = 1e-5)
})

test_that("offsets are part of a kernel's identity and price", {
  x <- .fs_source()
  fn <- function(sh) sh[[1L]]
  plan <- function(...) plan_lazy(focal_map(x, fn, radius = 2L, offsets = rbind(...)))
  sig <- function(p) {
    s <- Filter(function(s) s@kind == "compute", p@stages)[[1L]]
    .kernel_sig(p@graph, s@input_nodes, s@members, s@members, halo = 2L)
  }
  up <- plan(c(-2, 0))
  expect_identical(sig(up), sig(plan(c(-2, 0))))
  expect_false(identical(sig(up), sig(plan(c(2, 0)))))

  chain <- function(off) {
    list(graph_get(focal_map(x, fn, radius = 2L, offsets = off)@graph,
                   focal_map(x, fn, radius = 2L, offsets = off)@node_id))
  }
  expect_false(identical(.cd_chain_sig(chain(rbind(c(-2, 0)))), .cd_chain_sig(chain(rbind(c(2, 0))))))

  flops <- function(y) .stage_flops_per_px(y@graph, y@node_id)
  expect_identical(flops(focal_stat(x, window = c(21L, 1L))), 21)
  expect_identical(flops(focal_map(x, fn, radius = 10L)), 441)
})

test_that("focal_stat and offsets validate", {
  x <- .fs_source()
  for (w in list(2L, c(3, 4), 0, c(3, 3, 3), NA, "3", 1.5)) {
    expect_error(focal_stat(x, window = w), "odd whole numbers")
  }
  expect_error(focal_stat(x, "mode"), "must be one of")
  expect_error(focal_stat(x, nan_rm = NA), "nan_rm")
  fn <- function(sh) sh[[1L]]
  expect_error(focal_map(x, fn, 1L, offsets = c(0, 1)), "two columns")
  expect_error(focal_map(x, fn, 1L, offsets = matrix(0, 0, 2)), "two columns")
  expect_error(focal_map(x, fn, 1L, offsets = cbind(0, 0.5)), "two columns")
  expect_error(focal_map(x, fn, 1L, offsets = cbind(0, 2)), "within")
  expect_error(
    FocalNode(id = 2L, parents = 1L, grid = x@grid, fn = fn, radius = 1L,
              weights = rep(1, 9), offsets = cbind(0L, 1L)),
    "cannot be combined"
  )
})

local({
  local_pools(2, 1)

  test_that("a column median on daemons holds its reference", {
    m <- .fs_plane()
    expect_plan(focal_stat(.fs_source(m), window = c(7L, 1L)),
                .ref_focal_stat(m, "median", c(7L, 1L)), "f32", legs = list(.comp), px = 40,
                file = FALSE, tolerance = 1e-6)
  })
})
