# .stage_bytes_per_px(): a compute task's resident bytes a pixel, its
# inputs on device, two copies of its widest member and every export with
# its download, each at its own dtype.

.sm_stage <- function(x) {
  p <- plan_lazy(x)
  s <- Filter(function(s) s@kind == "compute", p@stages)
  expect_length(s, 1L)
  list(p = p, s = s[[1L]])
}

.sm_bpx <- function(st) {
  .stage_bytes_per_px(st$p@graph, st$s@members, st$s@input_nodes, st$s@exports)
}

test_that("a stage is priced at its own dtypes", {
  x <- lazy_source(fixture_tile(seq_len(16)))
  f32 <- .sm_stage(lazy_map(x, fn = function(v) v * 2, dtype = "f32") + 1)
  f64 <- .sm_stage(lazy_map(x, fn = function(v) v * 2, dtype = "f64") + 1)
  # an f32 input (4), two f32 working copies (8), one f32 export and its
  # download (8)
  expect_identical(.sm_bpx(f32), 20)
  # the same input, two f64 copies (16), an f64 export and its download (16)
  expect_identical(.sm_bpx(f64), 36)
})

test_that("every export is priced, with its download", {
  x <- lazy_source(fixture_tile(seq_len(16)))
  r <- lazy_map(x, fn = function(v) v * 2, dtype = "f64")
  one <- .sm_stage(r + 1)
  three <- .sm_stage(list(a = r + 1, b = r * 3, c = r - 4))
  expect_length(three$s@exports, 3L)
  # each further f64 export adds its device plane and its download
  expect_identical(.sm_bpx(three) - .sm_bpx(one), 2 * 16)
})

test_that("an integer export downloads as R numbers", {
  x <- lazy_source(fixture_tile(seq_len(16)))
  st <- .sm_stage(lazy_map(x, fn = function(v) g_cast(v, "i16"), dtype = "i16"))
  # an f32 input (4), two i16 copies (4), an i16 export (2) downloaded as
  # 8-byte R numbers
  expect_identical(.sm_bpx(st), 4 + 4 + 2 + 8)
})

test_that("a band stack's planes all count", {
  g <- graph_new()
  xs <- lapply(1:3, function(i) {
    lazy_source(fixture_tile(seq_len(16) * i), graph = g)
  })
  st <- .sm_stage(lazy_stack(lapply(xs, function(x) x * 2), along = "band"))
  # three f32 inputs (12), two copies of the 3-band stack (24), the
  # 3-band export and its download (24)
  expect_identical(.sm_bpx(st), 60)
})
