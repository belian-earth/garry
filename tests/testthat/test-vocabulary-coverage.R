# Direct contracts for exported functions no other test names: the g_*
# shape and bitwise ops (traced against their pure-R oracles), every
# documented reduce_over() op through collect(), the GTI index builder
# and the GDAL config helper.

.traced1 <- function(f, ...) {
  args <- list(...)
  jf <- garry:::g_jit(function(inputs) list(out = do.call(f, inputs)))
  g_download(jf(lapply(args, g_upload, dtype = "f32")))$out
}

test_that("g_* shape and bitwise ops match their oracles when traced", {
  set.seed(3)
  cube <- array(runif(4 * 3 * 5), c(4, 3, 5))
  plane <- matrix(runif(15), 3, 5)
  eq <- function(f, ...) {
    expect_equal(.traced1(f, ...), f(...), tolerance = 1e-6, ignore_attr = TRUE)
  }
  eq(function(x) g_slice_t(x, 2L, 3L), cube)
  eq(function(x, p) g_concat_t(list(x, p)), cube, plane)
  eq(function(x) g_expand(x, 2L, 4L), plane)
  eq(function(x) g_squeeze1(g_slice_t(x, 2L, 2L)), cube)
  eq(function(x, w) {
    b <- g_broadcast_arrays(x, w)
    b[[1L]] * b[[2L]]
  }, cube, array(1:4, c(4, 1, 1)))
  eq(function(x) g_round(x * 10), plane)
  eq(function(x) g_clamp(x, 0.2, 0.8), plane)
  ints <- matrix(c(0, 1, 5, 12), 2, 2)
  expect_equal(
    .traced1(function(x) g_cast(g_bitnot(g_cast(x, "i32")), "f32"), ints),
    g_bitnot(ints) + 0,
    ignore_attr = TRUE
  )
})

test_that("g_lookup reads a table by code, traced as in R, with the default where a code has no entry", {
  tab <- c(10.5, 20.25, 30, 40.125, 50)                 # codes -3 to 1
  codes <- matrix(c(-3, -2, -1, 0, 1, 2, NaN, -4, 1.9, -2.9, 1e9, -1e9, 1e10, Inf, -Inf), 3, 5)
  # 1.9 and -2.9 are truncated toward zero; 2, -4, nodata and the huge
  # codes have no entry, those past the i32 range too (clamped before the
  # cast, which would otherwise wrap them)
  want <- matrix(c(10.5, 20.25, 30, 40.125, 50, NaN, NaN, NaN, 50, 20.25, NaN, NaN, NaN, NaN, NaN), 3, 5)
  f <- function(x) g_lookup(x, tab, lo = -3L)
  expect_identical(f(codes), want)
  expect_identical(.traced1(f, codes) + 0, want)
  expect_identical(.traced1(function(x) g_lookup(x, tab, lo = -3L, default = -1), codes) + 0, replace(want, is.nan(want), -1))

  # f64 keeps the table's doubles where f32 rounds them
  third <- (1:4) / 3
  one <- matrix(c(1, 2, 3, 4), 2, 2)
  expect_identical(.traced1(function(x) g_lookup(x, third, dtype = "f64"), one) + 0, matrix(third, 2, 2))
  expect_false(identical(.traced1(function(x) g_lookup(x, third), one) + 0, matrix(third, 2, 2)))

  # integer codes and an integer table: a class remap
  remap <- function(x) g_cast(g_lookup(g_cast(x, "i16"), c(7, 8, 9), lo = 0L, dtype = "u8", default = 255), "f32")
  cls <- matrix(c(0, 1, 2, 3, -1, 2), 2, 3)
  expect_equal(.traced1(remap, cls), matrix(c(7, 8, 9, 255, 255, 9), 2, 3), ignore_attr = TRUE)
  expect_equal(g_lookup(cls, c(7, 8, 9), lo = 0L, dtype = "u8", default = 255), matrix(c(7, 8, 9, 255, 255, 9), 2, 3))
  expect_error(g_lookup(cls, c(7, 8, 9), dtype = "u8"), class = "garry_kernel_error")
  # a table the dtype cannot hold: the kernel would cast it, R would not
  expect_error(g_lookup(cls, c(7.7, 8, 9), lo = 0L, dtype = "u8", default = 0), class = "garry_kernel_error")
  expect_error(g_lookup(cls, c(7, 300, 9), lo = 0L, dtype = "u8", default = 0), class = "garry_kernel_error")
  expect_error(g_lookup(cls, c(7, 8, 9), lo = 0L, dtype = "u8", default = -1), class = "garry_kernel_error")

  # a cube keeps its shape
  cube <- array(rep(c(1, 2, 3, NaN), 6), c(2, 3, 4))
  expect_equal(.traced1(function(x) g_lookup(x, c(5, 6, 7)), cube), g_lookup(cube, c(5, 6, 7)), ignore_attr = TRUE)
})

test_that("every documented reduce_over op runs through collect", {
  a <- lazy_source(fixture_gradient_f32())
  st <- lazy_stack(list(a, a * 2, a * 4))
  m <- .fixture_values(60, 40)
  v <- array(c(m, m * 2, m * 4), c(40L, 60L, 3L))
  base_op <- list(
    sum = sum, mean = mean, min = min, max = max, median = stats::median,
    count = function(z) sum(!is.na(z))
  )
  for (op in garry:::.reduce_ops) {
    got <- collect(reduce_over(st, op, "t"))
    want <- apply(v, c(1, 2), base_op[[op]])
    expect_equal(got, want, tolerance = 1e-5, ignore_attr = TRUE, info = op)
  }
})

test_that("stac_gti_index writes one footprint per item of an asset", {
  src <- data.frame(
    item_id = c("a", "b"),
    asset = "B1",
    location = c("x.tif", "y.tif"),
    datetime = c("2023-01-01T00:00:00Z", "2023-01-02T00:00:00Z"),
    cloud_cover = NA_real_,
    xmin = c(0, 1), ymin = 0, xmax = c(1, 2), ymax = 1
  )
  src <- stac_time_slices(src, "day")
  idx <- stac_gti_index(src, "B1", path = withr::local_tempfile(fileext = ".gti.fgb"))
  expect_true(file.exists(paste0(idx, ".meta.rds")))
  meta <- readRDS(paste0(idx, ".meta.rds"))
  expect_identical(nrow(meta$entries), 2L)
  # the index itself: one feature per item, its box padded 1% to stay a superset
  lyr <- methods::new(gdalraster::GDALVector, idx)
  on.exit(lyr$close(), add = TRUE)
  feats <- lyr$fetch(-1)
  expect_identical(feats$location, c("x.tif", "y.tif"))
  expect_equal(
    unname(gdalraster::g_envelope(feats$geom)),
    rbind(c(-0.01, 1.01, -0.01, 1.01), c(0.99, 2.01, -0.01, 1.01)),
    tolerance = 1e-9
  )
})

# What garry_gdal_config() sets, read off its calls. Its options are
# process-wide: set for real, EMPTY_DIR alone would hide every sidecar from
# the tests after it on this worker.
.gdal_config_set <- function() {
  set <- list()
  testthat::local_mocked_bindings(
    set_config_option = function(key, value) set[[key]] <<- value,
    .package = "gdalraster"
  )
  garry_gdal_config()
  set
}

test_that("garry_gdal_config sets the network options it documents", {
  expect_identical(.gdal_config_set()$GDAL_HTTP_MAX_RETRY, "10")
})

test_that("garry_gdal_config admits Zarr keys and keeps GDAL's retry codes", {
  set <- .gdal_config_set()
  ext <- strsplit(set$CPL_VSIL_CURL_ALLOWED_EXTENSIONS, ",")[[1]]
  expect_true(all(c(".tif", ".json", "{noext}", ".zarray", ".zmetadata", "0") %in% ext))
  expect_false(".xml" %in% ext)
  expect_false("GDAL_HTTP_RETRY_CODES" %in% names(set))
})
