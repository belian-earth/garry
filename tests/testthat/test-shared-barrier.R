# A map that two or more maps, band stacks or exports of a stage read is
# computed once, behind an optimization barrier (.stage_barrier_maps);
# nothing else takes one. A reader then rounds as it would across a stage
# boundary: XLA can no longer fuse a multiply-add through the map.

.sb_tile <- function(m) {
  fixture_tile(
    t(m),
    nx = ncol(m),
    ny = nrow(m),
    gt = c(0, 10, 0, 10 * nrow(m), 0, -10)
  )
}

.sb_a <- matrix(seq(0.1, 2, length.out = 12 * 9), 9, 12)
.sb_b <- matrix(seq(3, 0.5, length.out = 12 * 9), 9, 12)

# The compute stage holding node `id`, and its program text: traced
# programs are cached by signature, so each stage takes its own.
.sb_stage <- function(p, id) {
  Find(function(s) s@kind == "compute" && id %in% s@members, p@stages)
}
.sb_src <- function(p, s) {
  sig <- .stage_kernel_sig(p@graph, s)
  pg <- .stage_as_program(
    p@graph,
    s,
    sig,
    .exec_in_meta(p@graph, s, p@stages),
    0L,
    FALSE
  )
  unclass(pg$set)[[1L]]$src
}
.sb_count <- function(src) {
  lengths(regmatches(
    src,
    gregexpr("stablehlo.optimization_barrier", src, fixed = TRUE)
  ))
}

test_that("a map two members read is computed once, behind a barrier", {
  g <- graph_new()
  x <- lazy_source(.sb_tile(.sb_a), graph = g)
  y <- lazy_source(.sb_tile(.sb_b), graph = g)
  r <- lazy_map(x, y, fn = function(p, q) exp(p) / (q + 1))
  out <- list(s = r * 2, t = lazy_map(r, x, fn = function(v, p) v + p))
  p <- plan_lazy(out)
  s <- .sb_stage(p, r@node_id)
  expect_identical(
    as.integer(.stage_barrier_maps(p@graph, s@members, s@exports)),
    r@node_id
  )
  expect_identical(.sb_count(.sb_src(p, s)), 1L)

  v <- collect(out)
  a <- matrix(as.numeric(as.single(.sb_a)), 9)
  b <- matrix(as.numeric(as.single(.sb_b)), 9)
  want <- exp(a) / (b + 1)
  expect_equal(as.numeric(v$s), as.numeric(2 * want), tolerance = 1e-6)
  expect_equal(as.numeric(v$t), as.numeric(want + a), tolerance = 1e-6)
})

test_that("an export counts as one of a map's reads", {
  g <- graph_new()
  x <- lazy_source(.sb_tile(.sb_a), graph = g)
  r <- lazy_map(x, fn = function(p) log(p) * 3)
  p <- plan_lazy(list(r = r, s = r + 1))
  s <- .sb_stage(p, r@node_id)
  expect_identical(
    as.integer(.stage_barrier_maps(p@graph, s@members, s@exports)),
    r@node_id
  )
})

test_that("a map read once, and a shared reduction, take no barrier", {
  g <- graph_new()
  x <- lazy_source(.sb_tile(.sb_a), graph = g)
  y <- lazy_source(.sb_tile(.sb_b), graph = g)
  # read once: chained into one consumer
  r <- lazy_map(x, y, fn = function(p, q) p / q)
  p <- plan_lazy(r * 2)
  for (s in Filter(function(s) s@kind == "compute", p@stages)) {
    expect_length(.stage_barrier_maps(p@graph, s@members, s@exports), 0L)
    expect_identical(.sb_count(.sb_src(p, s)), 0L)
  }

  # a map read by two reductions: each fuses the map into its own input
  v <- lazy_map(lazy_stack(list(x, y)), fn = function(p) p * 2 + 1)
  p <- plan_lazy(list(
    a = reduce_over(v, "median", "t"),
    b = reduce_over(v, "max", "t")
  ))
  s <- .sb_stage(p, v@node_id)
  expect_false(is.null(s))
  expect_length(.stage_barrier_maps(p@graph, s@members, s@exports), 0L)
  expect_identical(.sb_count(.sb_src(p, s)), 0L)

  # a map read by a map and a reduction: the reduction fuses it, so none
  w <- lazy_map(lazy_stack(list(x, y)), fn = function(p) p * 3 - 1)
  p <- plan_lazy(list(a = reduce_over(w, "median", "t"), b = w + 1))
  s <- .sb_stage(p, w@node_id)
  expect_false(is.null(s))
  expect_length(.stage_barrier_maps(p@graph, s@members, s@exports), 0L)

  # a median read twice: XLA materialises a reduction itself
  m <- reduce_over(lazy_stack(list(x, y)), "median", "t")
  p <- plan_lazy(list(a = m * 2, b = m + 1))
  s <- .sb_stage(p, m@node_id)
  skip_if(is.null(s), "the median is not a compute-stage member")
  b <- .stage_barrier_maps(p@graph, s@members, s@exports)
  expect_false(m@node_id %in% unlist(b))
})

test_that("off the trace a barrier is the identity", {
  a <- array(runif(24), c(2L, 3L, 4L))
  expect_identical(.g_barrier(a), a)
})
