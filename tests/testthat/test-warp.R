# Phase 4b gate: warp = lazy VRT, GDAL owns cross-CRS pixel math (D5).
# gdalwarp through .geo_oracle() is the reference: both sides are GDAL with the
# exact transformer (garry.warp_tolerance = 0), so this gates garry's wiring of grid,
# resampling and nodata. Target grids use dims that do NOT align target pixel centres with
# source cell edges. Tie-breaking at an exact cell boundary is not contractual,
# so nearest allows the odd pixel, but no more: losing the exact transformer
# moves 0.2 to 0.4% of picks here, which .warp_agree is set to catch.

.warp_agree <- 0.999


.warp_target <- function(dims = c(71L, 47L)) {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid
  b <- gdalraster::transform_bounds(g@extent, g@crs, "EPSG:4326")
  grid_spec("EPSG:4326", extent = b, dims = dims)
}

test_that("align + collect matches gdalwarp (bilinear)", {
  withr::local_options(garry.warp_tolerance = 0)
  f <- fixture_gradient_f32()
  target <- .warp_target()
  a <- lazy_source(f)
  got <- collect(align_to(a, target, resampling = "bilinear"))
  want <- .geo_oracle(f, target, "bilinear")

  expect_gt(mean(is.nan(got) == is.nan(want)), .warp_agree)
  ok <- !is.nan(got) & !is.nan(want)
  expect_gt(mean(ok), 0.5)
  expect_equal(got[ok], want[ok], tolerance = 1e-6)
})

test_that("align + collect matches gdalwarp (nearest, tie-tolerant)", {
  withr::local_options(garry.warp_tolerance = 0)
  f <- fixture_gradient_f32()
  target <- .warp_target()
  a <- lazy_source(f)
  got <- collect(align_to(a, target, resampling = "nearest"))
  want <- .geo_oracle(f, target, "near")

  ok <- !is.nan(got) & !is.nan(want)
  expect_gt(mean(ok), 0.5)
  agree <- got[ok] == want[ok]
  expect_gt(mean(agree), .warp_agree)
  # Disagreements are boundary ties: one source cell apart at most.
  if (any(!agree)) {
    d <- abs(got[ok][!agree] - want[ok][!agree])
    expect_true(all(d %in% c(1, 99, 100, 101)))
  }
})

test_that("warp is chunk-invariant (VRT window reads == whole warp)", {
  f <- fixture_gradient_f32()
  a <- lazy_source(f)
  w <- align_to(a, .warp_target(), resampling = "bilinear")

  whole <- .with_chunk_px(1e6, collect(w))
  chunked <- .with_chunk_px(17 * 13, collect(w))
  expect_identical(is.nan(chunked), is.nan(whole))
  ok <- !is.nan(whole)
  expect_equal(chunked[ok], whole[ok], tolerance = 1e-7)
})

test_that("warp propagates integer nodata correctly", {
  withr::local_options(garry.warp_tolerance = 0)
  f <- fixture_i16_nodata()
  g <- gdal_grid_spec(f)$grid
  b <- gdalraster::transform_bounds(g@extent, g@crs, "EPSG:4326")
  target <- grid_spec("EPSG:4326", extent = b, dims = c(59L, 41L))

  a <- lazy_source(f)                    # f32 + NaN (D8)
  got <- collect(align_to(a, target, resampling = "nearest"))
  want <- .geo_oracle(f, target, "near")

  expect_gt(mean(is.nan(got) == is.nan(want)), .warp_agree)
  ok <- !is.nan(got) & !is.nan(want)
  expect_gt(mean(got[ok] == want[ok]), .warp_agree)
})

test_that("warping a computed raster raises the structured error", {
  f <- fixture_gradient_f32()
  a <- lazy_source(f)
  m <- a * 2
  expect_error(collect(align_to(m, .warp_target()), plan_only = TRUE),
               class = "garry_warp_unsupported_error")
})

test_that("align to the identical grid pastes: no WarpNode, no warp
           stage, bit-exact reads (gap 7)", {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid
  a <- lazy_source(f)

  # no-op at the IR level (any resampling: nothing is resampled)
  same <- align_to(a, g, resampling = "bilinear")
  expect_identical(same@node_id, a@node_id)
  expect_identical(align_to(a, a)@node_id, a@node_id)

  p <- collect(same + 0, plan_only = TRUE)
  expect_false(any(vapply(p@stages, function(s) s@kind == "warp",
                          logical(1))))
  expect_equal(collect(same),
               gdal_read_window(f, 1L, 0L, 0L,
                                unname(g@dims[["x"]]),
                                unname(g@dims[["y"]])),
               ignore_attr = "gis")

  # a half-pixel-shifted grid is NOT a paste: it must warp
  g2 <- grid_spec(g@crs,
                  extent = g@extent + g@transform[[2L]] / 2,
                  dims = unname(g@dims[c("x", "y")]),
                  dtype = g@dtype)
  shifted <- align_to(a, g2, resampling = "nearest")
  expect_false(identical(shifted@node_id, a@node_id))
  p2 <- collect(shifted, plan_only = TRUE)
  expect_true(any(vapply(p2@stages, function(s) s@kind == "warp",
                         logical(1))))
})

test_that("a user-declared nodata stays out of warps and decimated reads", {
  f <- withr::local_tempfile(fileext = ".tif")
  ds <- gdalraster::create("GTiff", f, 4, 4, 1, "Float32", return_obj = TRUE)
  ds$setGeoTransform(c(0, 10, 0, 40, 0, -10))
  ds$setProjection(gdalraster::srs_to_wkt("EPSG:3857"))
  v <- rep(100, 16)
  v[6] <- -9999 # the file declares no nodata
  ds$write(1, 0, 0, 4, 4, v)
  ds$close()
  x <- lazy_source(f, nodata = -9999)

  # cells outside the footprint are nodata, not 0
  big <- grid_spec("EPSG:3857", extent = c(-20, -20, 60, 60), dims = c(8L, 8L))
  a <- collect(align_to(x, big, resampling = "near"))
  expect_identical(sum(is.nan(a)), 49L) # 48 outside + the sentinel cell
  expect_true(all(a[!is.nan(a)] == 100))

  # the sentinel is never blended into resampled values
  fine <- grid_spec("EPSG:3857", extent = c(0, 0, 40, 40), dims = c(8L, 8L))
  b <- collect(align_to(x, fine, resampling = "bilinear"))
  expect_true(all(b[!is.nan(b)] == 100))
  coarse <- grid_spec("EPSG:3857", extent = c(0, 0, 40, 40), dims = c(2L, 2L))
  d <- collect(align_to(x, coarse, resampling = "average"))
  expect_true(all(d == 100))
})

test_that("align_to takes only the target's spatial geometry", {
  a <- lazy_source(fixture_gradient_f32())
  g <- a@grid
  coarse <- grid_spec(
    crs = grid_crs(g),
    extent = grid_bbox(g),
    dims = as.integer(c(g@dims[["x"]], g@dims[["y"]]) / 2)
  )
  stack <- lazy_stack(list(
    align_to(a, coarse, "average"),
    align_to(lazy_source(fixture_gradient_f32()), coarse, "near")
  ))
  w <- align_to(a, stack, resampling = "average")
  expect_identical(dim(w), dim(align_to(a, coarse, "average")))
  expect_null(time_labels(w))
  # a spatially identical target is a no-op whatever its outer axes
  same <- lazy_stack(list(a, a * 2))
  expect_identical(align_to(a, same)@node_id, a@node_id)
})

test_that("resampling names are checked when the node is built", {
  a <- lazy_source(fixture_gradient_f32())
  expect_error(align_to(a, a@grid, resampling = "bilnear"), "must be one of")
  expect_error(
    lazy_source(fixture_gradient_f32(), resampling = "bogus"),
    "must be one of"
  )
})

test_that("a band stack cannot be warped, before or after a collect collapses it", {
  mb <- fixture_multiband()
  g <- graph_new()
  st <- lazy_stack(list(
    a = lazy_source(mb$path, band = 1L, graph = g),
    b = lazy_source(mb$path, band = 2L, graph = g)
  ), along = "band")
  gr <- st@grid
  coarse <- grid_spec(
    crs = grid_crs(gr),
    extent = grid_bbox(gr),
    dims = as.integer(c(gr@dims[["x"]], gr@dims[["y"]]) / 2)
  )
  expect_error(collect(align_to(st, coarse), plan_only = TRUE),
               class = "garry_warp_unsupported_error")
  invisible(collect(st * 2)) # collapses the stack into a multi-band read
  expect_error(collect(align_to(st, coarse)),
               class = "garry_warp_unsupported_error")
})

test_that("align_to refuses a computed raster when it is built", {
  a <- lazy_source(fixture_gradient_f32())
  g <- a@grid
  coarse <- grid_spec(crs = grid_crs(g), extent = grid_bbox(g), dims = c(30L, 20L))
  expect_error(align_to(a * 2, coarse), class = "garry_warp_unsupported_error")
  x2 <- a * 2
  expect_identical(align_to(x2, x2)@node_id, x2@node_id) # same grid: a no-op
})

test_that("a warp of a source opened with options reads what they select", {
  gti <- .gg_gti(list(s1 = .gg_val(0), s2 = .gg_val(1000)))
  s1 <- .gg_slice(gti, "s1", graph_new())
  half <- grid_spec("EPSG:3857", extent = c(0, 0, 600, 400), dims = c(30L, 20L))
  got <- collect(align_to(s1, half), distributed = FALSE)
  expect_lt(max(got), 1000) # every cell of slice 2 is above 1000
})

test_that("a Zarr warp keeps its source's open options", {
  g <- grid_spec("EPSG:3857", extent = c(0, 0, 40, 40), dims = c(4L, 4L))
  s <- SourceNode(id = 1L, parents = integer(0), grid = g,
                  path = "ZARR:\"/x.zarr\":/a", band = 1L, nodata = numeric(0),
                  block_dim = integer(0), open_options = "KEY=1")
  half <- grid_spec("EPSG:3857", extent = c(0, 0, 40, 40), dims = c(2L, 2L))
  w <- WarpNode(id = 2L, parents = 1L, grid = half, target_grid = half,
                resampling = "near")
  expect_identical(.warp_read_plan(w, s)$open_options, "KEY=1")
})

test_that("gdal_warp_window reads what the open options select", {
  gti <- .gg_gti(list(s1 = .gg_val(0), s2 = .gg_val(1000)))
  oo <- gti_open_options(.gg_grid, filter = "slice = 's1'", sort_field = "datetime")
  m <- gdal_warp_window(paste0("GTI:", gti), 1L, .gg_grid, 0L, 0L, 60L, 40L,
                        open_options = oo)
  expect_equal(m, .gg_val(0), ignore_attr = TRUE)
})

test_that("a warp of a GTI source keeps the source's own resampling", {
  gti <- .gg_gti(list(s1 = .gg_val(0)))
  x <- lazy_source(paste0("GTI:", gti), grid = .gg_grid, block_dim = c(60L, 40L),
                   open_options = gti_open_options(.gg_grid), resampling = "bilinear")
  half <- grid_spec("EPSG:3857", extent = c(0, 0, 600, 400), dims = c(30L, 20L))
  w <- align_to(x, half)
  rp <- .warp_read_plan(graph_get(w@graph, w@node_id), graph_get(w@graph, x@node_id))
  expect_true(any(grepl("bilinear.gti", readLines(rp$path), fixed = TRUE)))
})

test_that("an integer warp marks the cells past its footprint as missing", {
  big <- grid_spec("EPSG:3857", extent = c(-20, -20, 60, 60), dims = c(8L, 8L))
  ranges <- list(Byte = c(0, 255), Int8 = c(-128, 127), UInt16 = c(0, 65535),
                 Int16 = c(-32768, 32767), UInt32 = c(0, 4294967295),
                 Int32 = c(-2147483647, 2147483647))
  for (type in names(ranges)) {
    x <- align_to(lazy_source(fixture_tile(ranges[[type]], type)), big)
    m <- collect(x, distributed = FALSE)
    expect_identical(sum(is.nan(m)), 48L)
    # the ends of the band's range stay data
    expect_equal(sort(unique(as.numeric(m[3:6, 3:6]))), ranges[[type]])
    expect_error(collect(x + 1L, distributed = FALSE), class = "garry_nodata_error")
  }
  # an interpolated read still rounds to the band's type
  fine <- grid_spec("EPSG:3857", extent = c(0, 0, 40, 40), dims = c(8L, 8L))
  b <- collect(align_to(lazy_source(fixture_tile(1:16, "Byte")), fine, "bilinear"),
               distributed = FALSE)
  expect_true(all(b[!is.nan(b)] == round(b[!is.nan(b)])))
  expect_false(all(is.nan(b)))
})

test_that("a 32-bit band's warp says nothing of the Int64 band garry widens it to", {
  big <- grid_spec("EPSG:3857", extent = c(-20, -20, 60, 60), dims = c(8L, 8L))
  src <- lazy_source(fixture_tile(c(0, 4294967295), "UInt32"))
  x <- align_to(src, big)
  rp <- .warp_read_plan(graph_get(x@graph, x@node_id), graph_get(x@graph, src@node_id))
  expect_true(any(grepl('dataType="Int64"', readLines(rp$path), fixed = TRUE)))
  # each collect warps to a VRT of its own, which the read opens
  expect_no_warning(m <- collect(x, distributed = FALSE))
  expect_identical(sort(unique(as.numeric(m[!is.nan(m)]))), c(0, 4294967295))
  expect_no_message(collect(x, distributed = FALSE), message = "Int64")
  # any other Int64 open keeps the note: the same VRT under a name of its own
  own <- file.path(dirname(rp$path), "own-int64.vrt")
  expect_true(file.copy(rp$path, own))
  withr::defer(unlink(own))
  expect_warning(expect_message(gdal_grid_spec(own), "Int64"), "handled as 'double'", fixed = TRUE)
})

test_that("a warp of an integer band keeps its values whatever marks the empty cells", {
  big <- grid_spec("EPSG:3857", extent = c(-20, -20, 60, 60), dims = c(8L, 8L))
  f <- fixture_tile(c(0, 3, 0, 3), "Byte")
  # a float copy of the warp, under a window
  m <- collect(focal_map(align_to(lazy_source(f), big), function(sh) sh[[5L]], 1L),
               distributed = FALSE)
  expect_true(all(m[3:6, c(3L, 5L)] == 0) && all(m[3:6, c(4L, 6L)] == 3))
  expect_identical(sum(is.nan(m)), 48L)
  # a sentinel the band cannot hold
  n <- collect(align_to(lazy_source(f, nodata = -1), big), distributed = FALSE)
  expect_true(all(n[3:6, c(3L, 5L)] == 0) && all(n[3:6, c(4L, 6L)] == 3))
  expect_identical(sum(is.nan(n)), 48L)
})

test_that("numbers reach GDAL with every digit", {
  v <- c(-999.99999, 0.123456789, -13627665.27123, 500010.123456, 1 / 3)
  expect_identical(as.numeric(.gdal_num(v)), v)
  # a grid past a double's 15th digit is its own grid
  g <- grid_spec("EPSG:3857", extent = c(1, 0, 41, 40), dims = c(4L, 4L))
  g2 <- grid_spec("EPSG:3857", extent = c(1 + 2e-15, 0, 41, 40), dims = c(4L, 4L))
  expect_false(identical(gdal_blank_vrt(g), gdal_blank_vrt(g2)))
  # a fractional sentinel still matches on a window warp
  sent <- 0.123456789
  f <- fixture_tile(c(sent, 1, 1, 1), "Float64")
  m <- gdal_warp_window(f, 1L, lazy_source(f)@grid, 0L, 0L, 4L, 4L, nodata = sent)
  expect_true(all(is.nan(m[, 1L])))
  expect_true(all(m[, 2:4] == 1))
})

test_that("open options apply to one plain source", {
  a <- fixture_tile(1)
  b <- fixture_tile(2, gt = c(40, 10, 0, 40, 0, -10))
  g <- grid_spec("EPSG:3857", extent = c(0, 0, 80, 40), dims = c(8L, 4L), dtype = "f32")
  expect_error(lazy_source(c(a, b), grid = g, open_options = "KEY=1"),
               class = "garry_source_error")
  expect_error(lazy_source(fixture_tile(1, "Byte"), decode = dequantize_aef,
                           open_options = "KEY=1"),
               class = "garry_source_error")
})

test_that("planning asks a warp's route without building its VRT", {
  x <- align_to(lazy_source(fixture_gradient_f32()), .warp_target(), resampling = "bilinear")
  n <- 0L
  real <- garry:::gdal_warp_vrt
  testthat::local_mocked_bindings(
    gdal_warp_vrt = function(...) {
      n <<- n + 1L
      real(...)
    },
    .package = "garry"
  )
  p <- plan_lazy(x)
  expect_identical(n, 0L)
  invisible(collect(x, distributed = FALSE))
  expect_gte(n, 1L)
})

test_that("a file on a warped file's grid takes its VRT with the source renamed", {
  # /vsimem, not a temporary directory: a VRT beside its source names it
  # relatively, and that VRT is built each time.
  dir <- "/vsimem/warp-alike"
  withr::defer(gdalraster::vsi_rmdir(dir, recursive = TRUE))
  a <- file.path(dir, "a.tif")
  b <- file.path(dir, "b.tif")
  gone <- file.path(dir, "gone.tif")
  for (i in 1:2) {
    ds <- gdalraster::create("GTiff", c(a, b)[[i]], 60, 40, 1, "Float32", return_obj = TRUE)
    ds$setGeoTransform(c(500000, 10, 0, 4600000, 0, -10))
    ds$setProjection(gdalraster::srs_to_wkt("EPSG:32632"))
    ds$write(1, 0, 0, 60, 40, as.numeric(t(.fixture_values(60, 40))) * i)
    ds$close()
  }

  target <- .warp_target()
  alike <- list(gdal_grid_spec(a)$grid)
  warp <- function(path, alike = NULL) {
    gdal_warp_vrt(path, 1L, target, "bilinear", alike = alike)
  }
  read <- function(vrt) gdal_read_window(vrt, 1L, 0L, 0L, 71L, 47L)

  memo <- garry:::.gdal_cache$warp_vrt
  rm(list = ls(memo), envir = memo)
  first <- warp(a, alike)
  renamed <- warp(b, alike)
  expect_length(ls(memo), 1L)
  expect_identical(readLines(renamed), readLines(warp(b)))
  expect_equal(mean(read(renamed), na.rm = TRUE), 2 * mean(read(first), na.rm = TRUE), tolerance = 1e-6)

  # no open comes with a rename, and any other `alike` opens to build
  expect_no_error(warp(gone, alike))
  # this report names no file
  expect_error(.gdal_hushed(warp(gone, list("another grid")), "No such file or directory"))

  # an exact warp is a VRT of its own
  expect_true(any(grepl("MaxError", readLines(first), fixed = TRUE)))
  withr::local_options(garry.warp_tolerance = 0)
  expect_false(any(grepl("MaxError", readLines(warp(a, alike)), fixed = TRUE)))
  expect_length(ls(memo), 2L)
})

# A warped VRT holds its file's type and row order, and a source's grid shows
# neither: a sentinel or scale widens the type, and a south-up file's grid is
# north-up. /vsimem for the reason given above.
test_that("a file takes a warped VRT only from one storing the same type and row order", {
  dir <- "/vsimem/warp-product"
  withr::defer(gdalraster::vsi_rmdir(dir, recursive = TRUE))
  tif <- function(name, type, values, nodata = NULL, gt = c(500000, 10, 0, 4600000, 0, -10)) {
    f <- file.path(dir, name)
    ds <- gdalraster::create("GTiff", f, 60, 40, 1, type, return_obj = TRUE)
    ds$setGeoTransform(gt)
    ds$setProjection(gdalraster::srs_to_wkt("EPSG:32632"))
    if (!is.null(nodata)) ds$setNoDataValue(1, nodata)
    ds$write(1, 0, 0, 60, 40, as.numeric(t(values)))
    ds$close()
    f
  }
  target <- .warp_target()
  memo <- garry:::.gdal_cache$warp_vrt
  fresh <- function() rm(list = ls(memo), envir = memo)
  read <- function(x) collect(align_to(x, target), distributed = FALSE)
  alone <- function(f) {
    fresh()
    read(lazy_source(f))
  }
  after <- function(first, f) {
    fresh()
    read(lazy_source(first))
    read(lazy_source(f))
  }
  cells <- outer(1:40, 1:60, `+`)

  # both read as f32: an Int16 working type rounds the second file
  i16 <- tif("i16.tif", "Int16", cells, nodata = -9999)
  f32 <- tif("f32.tif", "Float32", cells + 0.5, nodata = -9999)
  expect_identical(lazy_source(i16)@grid@dtype, lazy_source(f32)@grid@dtype)
  expect_true(any(alone(f32) %% 1 == 0.5, na.rm = TRUE))
  expect_identical(after(i16, f32), alone(f32))

  # a Byte working type clamps it
  u8 <- tif("u8.tif", "Byte", cells, nodata = 0)
  u16 <- tif("u16.tif", "UInt16", cells + 1000, nodata = 0)
  expect_gt(min(alone(u16), na.rm = TRUE), 255)
  expect_identical(after(u8, u16), alone(u16))

  # a stack in one plan warps its files one after the other
  fresh()
  both <- lazy_stack(list(align_to(lazy_source(u8), target), align_to(lazy_source(u16), target)), along = "band")
  expect_identical(c(collect(both, distributed = FALSE)[, , 2L]), c(alone(u16)))

  # the same cells stored from the south warp to the same place
  north <- tif("north.tif", "Float32", cells)
  south <- tif("south.tif", "Float32", cells[40:1, ], gt = c(500000, 10, 0, 4599600, 0, 10))
  expect_true(grid_equal(lazy_source(north)@grid, lazy_source(south)@grid))
  expect_identical(after(south, north), alone(north))
  expect_identical(after(north, south), alone(north))
  # lazy_dataset() declares the grid it found, so it says the same
  fresh()
  ds <- function(f) collect(lazy_dataset(f, target), distributed = FALSE)
  from_north <- ds(north)
  expect_identical(ds(south), from_north)

  # a source given its grid is not opened, so it shares nothing
  fresh()
  read(lazy_source(north))
  given <- read(lazy_source(south, grid = gdal_grid_spec(south)$grid))
  expect_identical(given, alone(north))

  # one product still shares
  fresh()
  read(lazy_source(u16))
  read(lazy_source(tif("u16b.tif", "UInt16", cells + 2000, nodata = 0)))
  expect_length(ls(memo), 1L)
})

test_that("a warp's cells do not depend on its chunks at GDAL's tolerance", {
  f <- withr::local_tempfile(fileext = ".tif")
  nx <- 1400L
  ny <- 400L
  ds <- gdalraster::create("GTiff", f, nx, ny, 1, "Float32", return_obj = TRUE)
  ds$setGeoTransform(c(500000, 30, 0, 4600000, 0, -30))
  ds$setProjection(gdalraster::srs_to_wkt("EPSG:32632"))
  ds$write(1, 0, 0, nx, ny, as.numeric(t(outer(seq_len(ny), seq_len(nx), function(y, x) {
    1000 * sin(x / 3) * cos(y / 5)
  }))))
  ds$close()
  g <- gdal_grid_spec(f)$grid
  b <- gdalraster::transform_bounds(g@extent, g@crs, "EPSG:4326")
  target <- grid_spec("EPSG:4326", extent = b, dims = c(1300L, 380L), dtype = "f32")
  warped <- align_to(lazy_source(f), target, resampling = "bilinear")

  whole <- collect(warped, distributed = FALSE)
  # the same VRT, read straight, shows what the chunks would do without blocks
  vrt <- gdal_warp_vrt(f, 1L, target, "bilinear")
  raw <- methods::new(gdalraster::GDALRaster, vrt)
  withr::defer(raw$close())
  one <- raw$read(1L, 0L, 0L, 1300L, 380L, 1300L, 380L)
  two <- c(raw$read(1L, 0L, 0L, 700L, 380L, 700L, 380L), raw$read(1L, 700L, 0L, 600L, 380L, 600L, 380L))
  expect_false(isTRUE(all.equal(sort(one), sort(two), tolerance = 0)))

  withr::with_options(list(garry.read_target_px = 2^14, garry.chunk_target_px = 2^14), {
    split <- collect(warped, distributed = FALSE)
    stage <- collect(warped, plan_only = TRUE, distributed = FALSE)@stages[[1L]]
  })
  expect_lt(prod(stage@chunks@chunk_dim), 1300L * 380L)
  expect_identical(c(split), c(whole))
  expect_identical(gdalraster::get_config_option("GDAL_VRT_WARP_USE_DATASET_RASTERIO"), "")

  # exact warps stay close to the default's cells
  withr::local_options(garry.warp_tolerance = 0)
  expect_lt(max(abs(c(collect(warped, distributed = FALSE)) - c(whole)), na.rm = TRUE), 200)
})

# A lat/lon field off East Antarctica in 128 x 128 tiles and the polar grid it
# warps onto: by blocks its rotated footprint takes many round trips, as MUR
# SST does, so its windows prefetch.
polar_warp_fixture <- function(env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".tif", .local_envir = env)
  ds <- gdalraster::create(
    "GTiff", f, 1600, 400, 1, "Int16",
    options = c("TILED=YES", "BLOCKXSIZE=128", "BLOCKYSIZE=128"),
    return_obj = TRUE
  )
  ds$setGeoTransform(c(60, 0.025, 0, -60, 0, -0.025))
  ds$setProjection(gdalraster::srs_to_wkt("EPSG:4326"))
  ds$write(1, 0, 0, 1600, 400, as.numeric(round(t(outer(seq_len(400), seq_len(1600), function(y, x) {
    1000 * sin(x / 3) * cos(y / 5)
  })))))
  ds$close()
  src <- lazy_source(f, nodata = -32768)
  node <- graph_get(src@graph, src@node_id)
  list(
    path = f,
    src = src,
    node = node,
    info = garry:::.gdal_warp_prefetch_src("/vsicurl/https://example.com/a.tif", node@grid, node@stored, node@block_dim, character(0), "bilinear"),
    target = grid_spec("EPSG:3031", extent = c(1.5e6, -1e6, 3.5e6, 1e6), dims = c(1000L, 1000L), dtype = "f32")
  )
}

# A warped VRT of `path` onto `target`, closed with the caller
warp_vrt_handle <- function(path, target, band = 1L, env = parent.frame()) {
  h <- methods::new(gdalraster::GDALRaster, gdal_warp_vrt(path, band, target, "bilinear"))
  withr::defer(h$close(), envir = env)
  h
}

test_that("a warp's prefetch of its source leaves its cells as the blocks give them", {
  fx <- polar_warp_fixture()
  # a computed warp: a read-only one reads under GDAL_NUM_THREADS
  warped <- align_to(fx$src, fx$target, resampling = "bilinear") + 1
  layouts <- function() {
    lapply(c(Inf, 2^19, 2^14), function(px) {
      opts <- if (is.finite(px)) list(garry.read_target_px = px, garry.chunk_target_px = px)
      withr::with_options(opts, c(collect(warped, distributed = FALSE)))
    })
  }
  blocks <- layouts()
  option <- gdalraster::get_config_option("GDAL_VRT_WARP_USE_DATASET_RASTERIO")

  # a local file is never prefetched; stand it in for a remote one
  expect_null(garry:::.gdal_warp_prefetch_src(fx$path, fx$node@grid, fx$node@stored, fx$node@block_dim, character(0), "bilinear"))
  ran <- 0L
  plan <- garry:::.gdal_warp_prefetch_plan
  local_mocked_bindings(
    .gdal_warp_prefetch_src = function(...) fx$info,
    .gdal_warp_prefetch_plan = function(ds, src, win) {
      p <- plan(ds, src, win)
      ran <<- ran + !is.null(p)
      p
    }
  )
  expect_identical(layouts(), blocks)
  expect_gt(ran, 0L)
  expect_identical(gdalraster::get_config_option("GDAL_VRT_WARP_USE_DATASET_RASTERIO"), option)
  expect_identical(gdalraster::get_config_option("GDAL_MAX_RAW_BLOCK_CACHE_SIZE"), "")
})

test_that("a warp prefetches a window only where it saves round trips", {
  fx <- polar_warp_fixture()
  src <- fx$info
  expect_identical(src$tile, c(128, 128))
  expect_identical(src$bytes, 2)
  expect_false(src$south_up)
  expect_identical(src$threads, "")
  expect_identical(
    garry:::.gdal_warp_prefetch_src("/vsicurl/https://example.com/a.tif", fx$node@grid, fx$node@stored, fx$node@block_dim, "NUM_THREADS=4", "near")$threads,
    "4"
  )
  # an unopened source counts eight bytes a sample and 256 x 256 tiles
  bare <- garry:::.gdal_warp_prefetch_src("/vsicurl/https://example.com/a.tif", fx$node@grid, list(), integer(0), character(0), "near")
  expect_identical(c(bare$bytes, bare$tile), c(8, 256, 256))
  # a local VRT reads remote where it names remote files, which opening it
  # does not touch
  vrt <- withr::local_tempfile(fileext = ".vrt")
  gdalraster::buildVRT(vrt, fx$path, quiet = TRUE)
  expect_null(garry:::.gdal_warp_prefetch_src(vrt, fx$node@grid, fx$node@stored, c(128L, 128L), character(0), "bilinear"))
  writeLines(sub(
    "<SourceFilename[^>]*>[^<]*</SourceFilename>",
    "<SourceFilename relativeToVRT=\"0\">/vsicurl/https://example.com/a.tif</SourceFilename>",
    paste(readLines(vrt), collapse = "\n")
  ), vrt)
  expect_true(garry:::.gdal_reads_remote(vrt))
  # judged by its files' tiles, which it records
  writeLines(sub("<SourceFilename", "<SourceProperties RasterXSize=\"1600\" RasterYSize=\"400\" DataType=\"Int16\" BlockXSize=\"512\" BlockYSize=\"256\" />\n<SourceFilename", paste(readLines(vrt), collapse = "\n")), vrt)
  garry:::.gdal_handle_drop(vrt)
  expect_identical(garry:::.gdal_warp_prefetch_src(vrt, fx$node@grid, fx$node@stored, c(128L, 128L), character(0), "bilinear")$tile, c(512, 256))

  polar <- warp_vrt_handle(fx$path, fx$target)
  expect_equal(polar$getBlockSize(1L), c(512, 128))
  win <- function(x, y, w, h) list(x_off = x, y_off = y, x_size = w, y_size = h)
  whole <- garry:::.gdal_warp_prefetch_plan(polar, src, win(0, 0, 1000, 1000))
  expect_identical(whole$strips, list(c(0, 0, 1000, 1000)))
  expect_gte(whole$raw_bytes, 10 * 2^20)
  b <- garry:::.gdal_warp_block_batches(polar, src, whole$strips, c(512, 128))
  expect_gt(b[["batches"]], 2)
  # tiles as large as the source: the blocks' first read fetches them all
  expect_null(garry:::.gdal_warp_prefetch_plan(polar, utils::modifyList(src, list(tile = c(2048, 2048))), win(0, 0, 1000, 1000)))
  # more tiles than half the block cache holds
  expect_null(garry:::.gdal_warp_prefetch_plan(polar, utils::modifyList(src, list(bytes = 1e9)), win(0, 0, 1000, 1000)))

  local_mocked_bindings(.gdal_warp_block_batches = function(...) c(batches = 100, tiles = 1, strip_tiles = 1))
  # whole blocks, clipped to the raster
  expect_identical(garry:::.gdal_warp_prefetch_plan(polar, src, win(10, 300, 900, 300))$strips, list(c(0, 256, 1000, 384)))
  # one block column or row warps by blocks anyway
  expect_null(garry:::.gdal_warp_prefetch_plan(polar, src, win(0, 0, 500, 1000)))
  expect_null(garry:::.gdal_warp_prefetch_plan(polar, src, win(0, 0, 1000, 100)))
  # a large window goes in strips of whole block rows
  wide <- warp_vrt_handle(fx$path, grid_spec("EPSG:3031", extent = c(1.5e6, -1e6, 3.5e6, 1e6), dims = c(4000L, 2000L), dtype = "f32"))
  expect_identical(
    garry:::.gdal_warp_prefetch_plan(wide, src, win(0, 0, 4000, 2000))$strips,
    list(c(0, 0, 4000, 1024), c(0, 1024, 4000, 976))
  )
  # a thread pool skips the block cache only for a request of the whole source
  pooled <- utils::modifyList(src, list(threads = "ALL_CPUS"))
  all_of <- identical(garry:::.gdal_warp_src_window(polar, src, c(0, 0, 1000, 1000)), c(0, 0, src$dims - 1))
  expect_identical(is.null(garry:::.gdal_warp_prefetch_plan(polar, pooled, win(0, 0, 1000, 1000))), all_of)
  withr::with_envvar(c(GDAL_NUM_THREADS = "1"), {
    expect_false(is.null(garry:::.gdal_warp_prefetch_plan(polar, src, win(0, 0, 1000, 1000))))
  })
  two <- withr::local_tempfile(fileext = ".tif")
  gdalraster::translate(fx$path, two, cl_arg = c("-b", "1", "-b", "1"), quiet = TRUE)
  expect_null(garry:::.gdal_warp_prefetch_plan(warp_vrt_handle(two, fx$target, 1:2), src, win(0, 0, 1000, 1000)))
  # a window off the source has nothing to fetch
  far <- grid_spec("EPSG:3031", extent = c(-3.5e6, -1e6, -1.5e6, 1e6), dims = c(1000L, 1000L), dtype = "f32")
  expect_null(garry:::.gdal_warp_prefetch_plan(warp_vrt_handle(fx$path, far), src, win(0, 0, 1000, 1000)))
  local_mocked_bindings(.gdal_warp_block_batches = function(...) c(batches = 100, tiles = 0, strip_tiles = 0))
  expect_null(garry:::.gdal_warp_prefetch_plan(polar, src, win(0, 0, 1000, 1000)))
})

test_that("a warp onto a coarse grid is judged at the overview it reads", {
  m <- withr::local_tempfile(fileext = ".tif")
  f <- withr::local_tempfile(fileext = ".tif")
  ds <- gdalraster::create("GTiff", m, 1500, 1100, 1, "Int16", return_obj = TRUE)
  ds$setGeoTransform(c(500000, 30, 0, 4600000, 0, -30))
  ds$setProjection(gdalraster::srs_to_wkt("EPSG:32632"))
  ds$close()
  gdalraster::translate(m, f, cl_arg = c("-of", "COG", "-co", "BLOCKSIZE=256"), quiet = TRUE)
  src <- lazy_source(f)
  node <- graph_get(src@graph, src@node_id)
  b <- gdalraster::transform_bounds(node@grid@extent, node@grid@crs, "EPSG:4326")
  fine <- gdal_warp_vrt(f, 1L, grid_spec("EPSG:4326", extent = b, dims = c(1500L, 1100L), dtype = "f32"), "bilinear")
  coarse <- gdal_warp_vrt(f, 1L, grid_spec("EPSG:4326", extent = b, dims = c(180L, 130L), dtype = "f32"), "bilinear")
  expect_identical(garry:::.gdal_vrt_overview_level(fine), NA_integer_)
  level <- garry:::.gdal_vrt_overview_level(coarse)
  expect_gte(level, 1L)
  desc <- garry:::.gdal_warp_prefetch_src(
    "/vsicurl/https://example.com/a.tif", node@grid, node@stored, node@block_dim, character(0), "bilinear", coarse
  )
  ov <- methods::new(gdalraster::GDALRaster, f, TRUE, paste0("OVERVIEW_LEVEL=", level))
  withr::defer(ov$close())
  expect_identical(desc$level, level)
  # as the COG driver rounds; another builder may round the other way
  expect_lte(max(abs(desc$dims - c(ov$getRasterXSize(), ov$getRasterYSize()))), 1)
  expect_equal(desc$transform, ov$getGeoTransform(), tolerance = 0.01)
  expect_equal(desc$tile, as.numeric(ov$getBlockSize(1L)))
})

test_that("a prefetched warp leaves a window across a disk's limb to its blocks", {
  f <- withr::local_tempfile(fileext = ".tif")
  r <- 6.4e6
  ds <- gdalraster::create(
    "GTiff", f, 1000, 1000, 1, "Int16",
    options = c("TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256"),
    return_obj = TRUE
  )
  ds$setGeoTransform(c(-r, 2 * r / 1000, 0, r, 0, -2 * r / 1000))
  ds$setProjection(gdalraster::srs_to_wkt("+proj=ortho +lat_0=0 +lon_0=9 +datum=WGS84 +units=m"))
  ds$write(1, 0, 0, 1000, 1000, rep(7, 1e6))
  ds$close()
  src <- lazy_source(f, nodata = -32768)
  # 0.1 degree from 120 W to 140 E: windows 1024 wide cross the limb (81 W and
  # 99 E) at either side and lie on the disk between
  target <- grid_spec("EPSG:4326", extent = c(-120, -60, 140, 60), dims = c(2600L, 1200L), dtype = "f32")
  node <- graph_get(src@graph, src@node_id)
  info <- garry:::.gdal_warp_prefetch_src("/vsicurl/https://example.com/a.tif", node@grid, node@stored, node@block_dim, character(0), "bilinear")

  # a window across the limb has a box on the source, but not every point
  h <- warp_vrt_handle(f, target)
  limb <- c(0, 0, 1024, 1024)
  expect_false(is.null(garry:::.gdal_warp_src_window(h, info, limb)))
  expect_null(garry:::.gdal_warp_src_window(h, info, limb, strict = TRUE))

  warped <- align_to(src, target, resampling = "bilinear") + 1
  withr::local_options(garry.read_target_px = 2^20, garry.chunk_target_px = 2^20, garry.read_retry = 1)
  base <- collect(warped, distributed = FALSE)
  plan <- garry:::.gdal_warp_prefetch_plan
  plans <- list()
  # every window worth a prefetch by its round trips: only the disk decides
  local_mocked_bindings(
    .gdal_warp_prefetch_src = function(...) info,
    .gdal_warp_block_batches = function(...) c(batches = 100, tiles = 1, strip_tiles = 1),
    .gdal_warp_prefetch_plan = function(ds, src, win) {
      p <- plan(ds, src, win)
      plans <<- c(plans, list(p))
      p
    }
  )
  expect_identical(c(collect(warped, distributed = FALSE)), c(base))
  # windows on the disk prefetch, windows across or off it do not
  on <- !vapply(plans, is.null, NA)
  expect_true(any(on) && !all(on))
})

test_that("a grid that cannot align declines a direct read before any open", {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid
  gone <- tempfile(fileext = ".tif") # any open would fail
  decimated <- grid_spec(g@crs, extent = c(500000, 4599800, 500600, 4600000), dims = c(30L, 10L))
  shifted <- grid_spec(g@crs, extent = c(500005, 4599605, 500605, 4600005), dims = c(60L, 40L))

  expect_true(garry:::.grid_could_align(g, g))
  expect_true(garry:::.grid_could_align(g, decimated))
  expect_false(garry:::.grid_could_align(g, shifted))
  expect_false(garry:::.grid_could_align(g, .warp_target()))

  expect_null(garry:::.rio_direct_spec(gone, shifted, "near", src_grid = g))
  expect_null(garry:::.rio_direct_spec(gone, .warp_target(), "near", src_grid = g))
  integers <- g
  integers@dtype <- "i16"
  expect_null(garry:::.rio_direct_spec(gone, decimated, "bilinear", src_grid = integers))
  # on its own pixels an interpolating read of integers may go direct, so it opens
  missing <- .gdal_missing(gone)
  expect_error(.gdal_hushed(garry:::.rio_direct_spec(gone, g, "bilinear", src_grid = integers),
                            missing))
  expect_error(.gdal_hushed(garry:::.rio_direct_spec(gone, g, "bilinear", src_grid = g), missing))
})
