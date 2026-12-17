# Warper bypass: an aligned same-CRS warp is served by a decimating
# RasterIO read instead of a warped VRT. The fast path is only ever a
# speed change, so every test here pins it to the warper's answer.

# Force the warper for `expr`, whatever the predicates say: no direct
# read of a source, and several sources warped together.
with_warper <- function(expr) {
  testthat::with_mocked_bindings(
    force(expr),
    .rio_direct_spec = function(...) NULL,
    .mosaic_read_spec = function(...) NULL,
    .package = "garry"
  )
}

# Is every part of a mosaic spec warped (TRUE), or read directly?
.warped <- function(spec) vapply(spec$parts, function(p) isTRUE(p$warp), NA)

# Target grid `fact`-times coarser than `g`, anchored on its origin.
coarser <- function(g, fact, nx, ny, ...) {
  r <- g@transform[[2L]] * fact
  x0 <- g@transform[[1L]]
  y0 <- g@transform[[4L]]
  grid_spec(g@crs,
            extent = c(x0, y0 - ny * r, x0 + nx * r, y0),
            dims = c(nx, ny), ...)
}

test_that("aligned same-CRS warps take the fast path", {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid

  expect_false(is.null(.rio_direct_spec(f, coarser(g, 2L, 20L, 15L), "average")))
  expect_false(is.null(.rio_direct_spec(f, coarser(g, 1L, 30L, 20L), "near")))

  spec <- .rio_direct_spec(f, coarser(g, 2L, 20L, 15L), "average")
  expect_identical(spec$fx, 2L)
  expect_identical(spec$fy, 2L)
  expect_identical(spec$x_off, 0L)
  expect_identical(spec$y_off, 0L)
  expect_identical(spec$resamp, "AVERAGE")
})

test_that("the fast path refuses anything the warper is needed for", {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid
  r <- g@transform[[2L]]
  x0 <- g@transform[[1L]]
  y0 <- g@transform[[4L]]
  ok <- coarser(g, 2L, 20L, 15L)

  # non-integer pixel ratio
  expect_null(.rio_direct_spec(
    f,
    grid_spec(g@crs, extent = c(x0, y0 - 15 * r * 1.5, x0 + 20 * r * 1.5, y0),
              dims = c(20L, 15L)),
    "average"
  ))
  # origin off the source pixel grid
  expect_null(.rio_direct_spec(
    f,
    grid_spec(g@crs,
              extent = c(x0 + r / 3, y0 - 15 * 2 * r, x0 + r / 3 + 20 * 2 * r, y0),
              dims = c(20L, 15L)),
    "average"
  ))
  # upsampling
  expect_null(.rio_direct_spec(
    f,
    grid_spec(g@crs, extent = c(x0, y0 - 15 * r / 2, x0 + 20 * r / 2, y0),
              dims = c(20L, 15L)),
    "average"
  ))
  # target runs past the source edge
  expect_null(.rio_direct_spec(
    f,
    grid_spec(g@crs, extent = c(x0 - 100 * r, y0 - 15 * 2 * r, x0 + 20 * 2 * r, y0),
              dims = c(120L, 15L)),
    "average"
  ))
  # a different CRS genuinely needs warping
  expect_null(.rio_direct_spec(
    f,
    grid_spec("EPSG:4326", extent = c(0, 0, 1, 1), dims = c(20L, 15L)),
    "average"
  ))
  # open options are left to the warper in v1
  expect_null(.rio_direct_spec(f, ok, "average", "OVERVIEW_LEVEL=NONE"))
  # resampling with no RasterIO analogue
  expect_null(.rio_direct_spec(f, ok, "med"))
  # a band the file does not have is an error, not a reason to warp
  expect_error(.rio_direct_spec(f, ok, "average", band = 1:2), "band")

  # integer band + interpolating resampler: RasterIO and the warper
  # round .5 ties oppositely on ARM under GDAL 3.13.1, so identity only
  # holds for NEAREST there (see .rio_direct_spec())
  fi <- fixture_i16_nodata()
  gi <- gdal_grid_spec(fi)$grid
  expect_null(.rio_direct_spec(fi, coarser(gi, 2L, 20L, 15L), "average"))
  expect_false(is.null(.rio_direct_spec(fi, coarser(gi, 1L, 20L, 15L), "near")))
})

test_that("fast-path reads equal warped-VRT reads", {
  # every combination the fast path accepts: interpolating resamplers
  # only reach it for float bands (integer + average is refused, see
  # the gate test above), so i16 is exercised at NEAREST
  cases <- list(
    list(f = fixture_gradient_f32(), fact = 1L, resampling = "near"),
    list(f = fixture_gradient_f32(), fact = 2L, resampling = "average"),
    list(f = fixture_i16_nodata(), fact = 1L, resampling = "near")
  )
  for (case in cases) {
    f <- case$f
    g <- gdal_grid_spec(f)$grid
    nd <- gdal_grid_spec(f)$nodata
    target <- coarser(g, case$fact, 20L, 15L)
    spec <- .rio_direct_spec(f, target, case$resampling)
    expect_false(is.null(spec))

    # name the iteration so a platform-specific failure identifies
    # its fixture/factor/resampling in the check log
    tag <- paste0(basename(f), " fact=", case$fact, " ", case$resampling)
    fast <- gdal_read_window(f, 1L, 0L, 0L, 20L, 15L, nodata = nd,
                             decim = spec)
    vrt <- gdal_warp_vrt(f, 1L, target, case$resampling, src_nodata = nd)
    want <- gdal_read_window(vrt, 1L, 0L, 0L, 20L, 15L, nodata = nd)
    expect_equal(fast, want,
                 label = paste0("fast [", tag, "]"),
                 expected.label = "warped-VRT read")

    # an offset window inside the same grid exercises the translation
    fast2 <- gdal_read_window(f, 1L, 3L, 2L, 10L, 8L, nodata = nd,
                              decim = spec)
    want2 <- gdal_read_window(vrt, 1L, 3L, 2L, 10L, 8L, nodata = nd)
    expect_equal(fast2, want2,
                 label = paste0("offset fast [", tag, "]"),
                 expected.label = "warped-VRT read")
  }
})

test_that("an aligned align_to() pipeline is unchanged by the fast path", {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid
  target <- coarser(g, 2L, 30L, 20L)
  # the fast path must actually be in play for this to prove anything
  expect_false(is.null(.rio_direct_spec(f, target, "average")))

  expr <- function() align_to(lazy_source(f), target, resampling = "average") * 2 + 1
  got <- collect(expr())
  want <- with_warper(collect(expr()))

  expect_identical(got, want)
  expect_identical(dim(got), c(20L, 30L))
})

# A Float32 raster in UTM 37N south of the equator (negative northings),
# as an OlmoEarth store lays out the southern hemisphere, with nodata.
.utm_n_south <- function() {
  f <- file.path(tempdir(), "garry-utm37n-south.tif")
  if (!file.exists(f)) {
    set.seed(3)
    ds <- gdalraster::create(
      "GTiff",
      f,
      60L,
      40L,
      1L,
      "Float32",
      return_obj = TRUE
    )
    ds$setGeoTransform(c(500000, 10, 0, -1000000, 0, -10))
    ds$setProjection(gdalraster::srs_to_wkt("EPSG:32637"))
    v <- stats::runif(2400L, -50, 50)
    v[sample(2400L, 100L)] <- -9999
    ds$setNoDataValue(1L, -9999)
    ds$write(1L, 0L, 0L, 60L, 40L, v)
    ds$close()
  }
  f
}

# Its cells on the zone's southern grid (northings + 10,000 km): 7 px
# in, 5 px down, at `fact` times the source pixel, moved `dx` m east.
.utm_s_grid <- function(fact = 1L, dx = 0) {
  te <- c(500070 + dx, 9e6 - 50 - 240, 500070 + dx + 400, 9e6 - 50)
  grid_spec(
    "EPSG:32737",
    extent = te,
    dims = c(x = 40L %/% fact, y = 24L %/% fact)
  )
}

test_that("CRSs that differ only by their false origin are a shift apart", {
  expect_identical(
    .crs_false_origin_shift("EPSG:32637", "EPSG:32737"),
    c(0, 1e7)
  )
  expect_identical(
    .crs_false_origin_shift("EPSG:32737", "EPSG:32637"),
    c(0, -1e7)
  )
  expect_identical(.crs_false_origin_shift("EPSG:32637", "EPSG:32637"), c(0, 0))
  tm <- "+proj=tmerc +lat_0=0 +lon_0=39 +k=0.9996 +x_0=500000 +y_0=0 +datum=WGS84 +units=m"
  expect_identical(
    .crs_false_origin_shift(tm, sub("x_0=500000", "x_0=250000", tm)),
    c(-250000, 0)
  )
  expect_null(.crs_false_origin_shift("EPSG:32637", "EPSG:32638")) # next zone
  expect_null(.crs_false_origin_shift("EPSG:32637", "EPSG:20137")) # Adindan datum
  expect_null(.crs_false_origin_shift("EPSG:4326", "EPSG:32637")) # no false origin
})

test_that("a target on the source's southern UTM grid reads directly", {
  f <- .utm_n_south()
  spec <- .rio_direct_spec(f, .utm_s_grid(), "near")
  expect_identical(
    spec[c("fx", "fy", "x_off", "y_off")],
    list(fx = 1L, fy = 1L, x_off = 7L, y_off = 5L)
  )
  expect_false(is.null(.rio_direct_spec(f, .utm_s_grid(2L), "near")))
  # interpolators keep the warper: its reads through the shift change
  # with the GDAL version (3.11 does not return the source cells)
  for (r in c("bilinear", "cubic", "average")) {
    expect_null(.rio_direct_spec(f, .utm_s_grid(), r))
  }
  # off the source's pixel grid is a genuine warp
  expect_null(.rio_direct_spec(f, .utm_s_grid(dx = 5), "near"))
  for (case in list(list("near", 1L), list("near", 2L))) {
    expr <- function() {
      align_to(lazy_source(f), .utm_s_grid(case[[2L]]), resampling = case[[1L]])
    }
    expect_identical(
      collect(expr(), distributed = FALSE),
      with_warper(collect(expr(), distributed = FALSE)),
      label = paste(case[[1L]], "x", case[[2L]])
    )
  }
})

# A year of a store in UTM 37N, on the zone's southern grid: the store's
# first 20 x 12 px, nodata corner included.
.zarr_south <- function() {
  fx <- fixture_zarr_nd(epsg = 32637L, y1 = -1000000)
  g <- grid_spec("EPSG:32737", c(500000, 9e6 - 120, 500200, 9e6), res = 10)
  list(fx = fx, yr = stack_bands(time_sel(lazy_dataset(fx$path, g), "2023")))
}

test_that("a northern-zone Zarr year reads onto its southern grid as the warper does", {
  z <- .zarr_south()
  p <- plan_lazy(z$yr)
  ws <- Filter(function(s) s@kind == "warp", p@stages)[[1L]]
  expect_false(is.null(.stage_read_args(p@graph, ws)$decim$fx))
  got <- collect(z$yr, distributed = FALSE)
  for (b in 1:4) {
    ref <- z$fx$vals[3L, b, 1:12, 1:20] * 1.0
    ref[ref == -128] <- NaN
    expect_equal(unname(got[,, b]), ref)
  }
  expect_identical(got, with_warper(collect(z$yr, distributed = FALSE)))
})

# Two south-up Int16 tiles (positive y pixel size, as AEF stores them),
# `nb` bands of distinct values, nodata -1 on the first cells of each
# tile's southern row; the second overlaps the first by two columns,
# so its nodata cells there show the first through.
.south_up_tiles <- function(nb = 2L) {
  dir <- file.path(tempdir(), paste0("garry-south-up-", nb))
  dir.create(dir, showWarnings = FALSE)
  mk <- function(name, x0, seed) {
    f <- file.path(dir, name)
    if (!file.exists(f)) {
      ds <- gdalraster::create(
        "GTiff",
        f,
        6L,
        5L,
        nb,
        "Int16",
        return_obj = TRUE
      )
      ds$setProjection(gdalraster::srs_to_wkt("EPSG:32736"))
      ds$setGeoTransform(c(x0, 10, 0, 8600000, 0, 10))
      for (b in seq_len(nb)) {
        v <- seed * 1000L + b * 100L + seq_len(30L)
        v[1:3] <- -1L # file row 1 is the southern row
        ds$setNoDataValue(b, -1)
        ds$write(b, 0L, 0L, 6L, 5L, v)
      }
      ds$close()
    }
    f
  }
  c(mk("a.tif", 500000, 1L), mk("b.tif", 500040, 2L))
}

# The tiles' 10 m grid, one pixel wider than both on every side.
.south_up_grid <- function(res = 10) {
  grid_spec("EPSG:32736", c(499990, 8599990, 500110, 8600060), res = res)
}

test_that("an integer file reads plainly on its own pixels, for the kernels that allow it", {
  f <- withr::local_tempfile(fileext = ".tif")
  ds <- gdalraster::create("GTiff", f, 40L, 30L, 1L, "Int16", return_obj = TRUE)
  ds$setGeoTransform(c(500000, 30, 0, 5000000, 0, -30))
  ds$setProjection(gdalraster::srs_to_wkt("EPSG:32633"))
  ds$setNoDataValue(1L, -9999)
  v <- ((seq_len(1200) * 37L) %% 2000L) - 500L
  v[seq(1, 1200, by = 11)] <- -9999L
  ds$write(1L, 0L, 0L, 40L, 30L, v)
  ds$close()
  x <- lazy_source(f)
  crop <- grid_spec(x@grid@crs, extent = c(500090, 4999250, 500900, 4999940), dims = c(27L, 23L), dtype = "f32")
  for (r in c("bilinear", "cubic", "lanczos", "average", "mode")) {
    expect_identical(.rio_direct_spec(f, crop, r)$resamp, "NEAREST")
    expect_identical(
      collect(align_to(x, crop, resampling = r), distributed = FALSE),
      with_warper(collect(align_to(x, crop, resampling = r), distributed = FALSE))
    )
  }
  for (r in c("cubicspline", "rms")) {
    expect_null(.rio_direct_spec(f, crop, r))
  }
})

test_that("a south-up source on its own pixels reads directly, rows flipped", {
  f <- .south_up_tiles(1L)[[1L]]
  sub <- grid_spec("EPSG:32736", c(500010, 8600010, 500050, 8600040), res = 10)
  spec <- .rio_direct_spec(f, sub, "near")
  expect_identical(
    spec[c("fx", "fy", "x_off", "y_off", "flip")],
    list(fx = 1L, fy = 1L, x_off = 1L, y_off = 1L, flip = TRUE)
  )
  # a decimating read of it keeps the warper
  sub20 <- grid_spec(
    "EPSG:32736",
    c(500000, 8600010, 500040, 8600050),
    res = 20
  )
  expect_null(.rio_direct_spec(f, sub20, "near"))
  expect_null(.rio_direct_spec(f, sub20, "bilinear"))
  # on its own pixels no kernel moves a cell
  expect_identical(.rio_direct_spec(f, sub, "bilinear")$resamp, "NEAREST")
  own <- function() lazy_dataset(f, sub, resampling = "bilinear")
  expect_identical(
    collect(stack_bands(own()), distributed = FALSE),
    with_warper(collect(stack_bands(own()), distributed = FALSE))
  )
  for (g in list(sub, sub20)) {
    expr <- function() lazy_dataset(f, g, resampling = "near")
    got <- collect(stack_bands(expr()), distributed = FALSE)
    expect_identical(
      got,
      with_warper(collect(stack_bands(expr()), distributed = FALSE))
    )
  }
  yr <- stack_bands(lazy_dataset(f, sub, resampling = "near"))
  p <- plan_lazy(yr)
  ws <- Filter(function(s) s@kind == "warp", p@stages)[[1L]]
  expect_true(.stage_read_args(p@graph, ws)$decim$flip)
  got <- collect(yr, distributed = FALSE)
  # row 1 is the target's northern row: the file's fourth from the
  # south, columns 2 to 5
  expect_identical(as.vector(got[1L, ]), c(1120, 1121, 1122, 1123))
})

test_that("south-up tiles no mosaic can hold read directly, tile by tile", {
  tiles <- .south_up_tiles(2L)
  g <- .south_up_grid()
  spec <- .mosaic_read_spec(tiles, g, band = 1:2, nodata = -1)
  expect_length(spec$parts, 2L)
  expect_false(any(.warped(spec)))
  expect_identical(vapply(spec$parts, `[[`, integer(1), "x_off"), c(-1L, -5L))
  expect_identical(vapply(spec$parts, `[[`, integer(1), "y_off"), c(-1L, -1L))
  # a source off the target's pixels, with another nodata, or in another
  # projection is warped alone
  expect_true(all(.warped(.mosaic_read_spec(tiles, .south_up_grid(20), 1L))))
  expect_true(all(.warped(.mosaic_read_spec(tiles, g, 1L, nodata = -2))))
  other <- file.path(tempdir(), "garry-south-up-other.tif")
  gdalraster::warp(
    tiles[[2L]],
    other,
    t_srs = "EPSG:32735",
    cl_arg = c("-r", "near"),
    quiet = TRUE
  )
  expect_identical(
    .warped(.mosaic_read_spec(c(tiles[[1L]], other), g, 1L)),
    c(FALSE, TRUE)
  )
  # an interpolating read warps them together
  p_bil <- plan_lazy(stack_bands(lazy_dataset(
    tiles,
    g,
    resampling = "bilinear"
  )))
  w_bil <- Filter(function(s) s@kind == "warp", p_bil@stages)[[1L]]
  expect_null(.stage_read_args(p_bil@graph, w_bil)$decim)

  ds <- function() lazy_dataset(tiles, g, resampling = "near")
  p <- plan_lazy(stack_bands(ds()))
  ws <- Filter(function(s) s@kind == "warp", p@stages)[[1L]]
  expect_length(.stage_read_args(p@graph, ws)$decim$parts, 2L)
  # windows of 3 x 3 px straddle the tiles, their overlap and the margin
  for (px in c(9, 1e6)) {
    withr::local_options(garry.chunk_target_px = px)
    got <- collect(stack_bands(ds()), distributed = FALSE)
    expect_identical(
      got,
      with_warper(collect(stack_bands(ds()), distributed = FALSE))
    )
  }
  # the margin is NaN; in the overlap (columns 6 and 7) the second tile
  # wins where valid and shows the first through its nodata
  b1 <- got[,, 1L]
  expect_true(all(is.nan(c(b1[1L, ], b1[7L, ], b1[, 1L], b1[, 12L]))))
  expect_identical(
    b1[6L, 2:11],
    c(NaN, NaN, NaN, 1104, 1105, 1106, NaN, 2104, 2105, 2106)
  )
  expect_identical(b1[2L, 6:7], c(2125, 2126))
})

test_that("rows flip and mosaic parts paste in C", {
  v <- 1:6
  expect_identical(
    .Call("garry_flip_rows", v, 3, 2, PACKAGE = "garry"),
    c(5L, 6L, 3L, 4L, 1L, 2L)
  )
  expect_identical(
    .Call("garry_flip_rows", as.numeric(v), 2, 3, PACKAGE = "garry"),
    c(4, 5, 6, 1, 2, 3)
  )
  expect_error(
    .Call("garry_flip_rows", v, 4, 2, PACKAGE = "garry"),
    "do not hold"
  )
  f32 <- function(x) writeBin(as.numeric(x), raw(), size = 4L)
  # a 2-band 3 x 2 window, NaN to start; a 2 x 1 part at column 1, row 1
  buf <- .Call(
    "garry_paste_f32",
    NULL,
    raw(0),
    c(2, 3, 2, 0, 0, 0, 0),
    PACKAGE = "garry"
  )
  expect_true(all(is.nan(readBin(buf, "numeric", 12L, size = 4L))))
  .Call(
    "garry_paste_f32",
    buf,
    f32(c(7, NaN, 8, 9)),
    c(2, 3, 2, 1, 1, 2, 1),
    PACKAGE = "garry"
  )
  expect_identical(
    readBin(buf, "numeric", 12L, size = 4L),
    c(NaN, NaN, NaN, NaN, 7, NaN, NaN, NaN, NaN, NaN, 8, 9)
  )
  expect_error(
    .Call(
      "garry_paste_f32",
      buf,
      f32(1:4),
      c(2, 3, 2, 2, 1, 2, 1),
      PACKAGE = "garry"
    ),
    "does not fit"
  )
})

# Two Float32 south-up tiles overlapping by two columns, nodata -9999;
# the second holds NaN values in the overlap.
.float_tiles <- function() {
  dir <- file.path(tempdir(), "garry-float-tiles")
  dir.create(dir, showWarnings = FALSE)
  mk <- function(name, x0, v) {
    f <- file.path(dir, name)
    if (!file.exists(f)) {
      ds <- gdalraster::create(
        "GTiff",
        f,
        6L,
        5L,
        1L,
        "Float32",
        return_obj = TRUE
      )
      ds$setProjection(gdalraster::srs_to_wkt("EPSG:32736"))
      ds$setGeoTransform(c(x0, 10, 0, 8600000, 0, 10))
      ds$setNoDataValue(1L, -9999)
      ds$write(1L, 0L, 0L, 6L, 5L, v)
      ds$close()
    }
    f
  }
  vb <- 200 + seq_len(30)
  vb[c(1, 2, 7, 8)] <- NaN # file columns 0 and 1: the overlap
  c(mk("a.tif", 500000, 100 + seq_len(30)), mk("b.tif", 500040, vb))
}

test_that("tiles in two projections read source by source as the warper reads them", {
  tiles <- .south_up_tiles(2L)
  other <- file.path(tempdir(), "garry-south-up-other.tif")
  if (!file.exists(other)) {
    gdalraster::warp(
      tiles[[2L]],
      other,
      t_srs = "EPSG:32735",
      cl_arg = c("-r", "near"),
      quiet = TRUE
    )
  }
  ds <- function() {
    lazy_dataset(c(tiles[[1L]], other), .south_up_grid(), resampling = "near")
  }
  for (px in c(9, 1e6)) {
    withr::local_options(garry.chunk_target_px = px)
    expect_identical(
      collect(stack_bands(ds()), distributed = FALSE),
      with_warper(collect(stack_bands(ds()), distributed = FALSE))
    )
  }
  # under the exact transformer a nearest warp takes the same cells
  # whatever window it is given, and the source-by-source read with it
  withr::local_options(garry.warp_exact = TRUE)
  for (px in c(9, 1e6)) {
    withr::local_options(garry.chunk_target_px = px)
    expect_identical(
      collect(stack_bands(ds()), distributed = FALSE),
      with_warper(collect(stack_bands(ds()), distributed = FALSE))
    )
  }
  g <- .south_up_grid()
  whole <- gdal_warp_window(other, 1L, g, 0L, 0L, 12L, 7L, nodata = -1)
  halves <- cbind(
    gdal_warp_window(other, 1L, g, 0L, 0L, 5L, 7L, nodata = -1),
    gdal_warp_window(other, 1L, g, 5L, 0L, 7L, 7L, nodata = -1)
  )
  expect_identical(whole, halves)
})

# An nx x 260 px Int16 file of distinct-ish values with a nodata block.
.lookup_file <- function(crs, gt, nx = 300L) {
  f <- withr::local_tempfile(fileext = ".tif", .local_envir = parent.frame())
  ds <- gdalraster::create("GTiff", f, nx, 260L, 2L, "Int16", return_obj = TRUE)
  ds$setProjection(gdalraster::srs_to_wkt(crs))
  ds$setGeoTransform(gt)
  for (b in 1:2) {
    v <- (seq_len(nx * 260L) * (b + 6L)) %% 30011L
    v[c(1:50, 20000:20400)] <- -1L
    ds$setNoDataValue(b, -1)
    ds$write(b, 0L, 0L, nx, 260L, v)
  }
  ds$close()
  f
}

# The window of `g` a lookup of `f` gives, as a (2, y, x) cube.
.looked_up <- function(f, g, win, nodata = -1) {
  src <- .lookup_spec(.gdal_probe(f), g, 1:2, nodata)
  buf <- .Call("garry_paste_f32", NULL, raw(0), as.numeric(c(2, win[3:4], 0, 0, 0, 0)), PACKAGE = "garry")
  gdal_lookup_window(buf, c(2, win[3:4]), f, 1:2, src, g, win[1:2], c(0, 0, win[3:4]), nodata)
  buf
}

test_that("a looked-up window holds the cells of GDAL's exact warp", {
  cases <- list(
    # crs, geotransform, target crs, target resolution
    south_up = list("EPSG:32721", c(815000, 10, 0, 7870080, 0, 10), "EPSG:32722", 10),
    north_up = list("EPSG:32631", c(695000, 10, 0, 5800000, 0, -10), "EPSG:32632", 10),
    finer = list("EPSG:32721", c(815000, 10, 0, 7870080, 0, 10), "EPSG:32722", 3.7),
    high_lat = list("EPSG:32633", c(500000, 10, 0, 8700000, 0, -10), "EPSG:32635", 10),
    to_degrees = list("EPSG:32721", c(815000, 10, 0, 7870080, 0, -10), "EPSG:4326", 1e-4),
    from_degrees = list("EPSG:4326", c(-54.1, 1e-4, 0, -19, 0, -1e-4), "EPSG:32722", 10),
    # cell centres on the source's pixel edges, where every cell is a tie
    on_edges = list("EPSG:4326", c(10, 0.01, 0, 20, 0, -0.01), "EPSG:4326", 0.02 / 3)
  )
  for (nm in names(cases)) {
    z <- cases[[nm]]
    gt <- z[[2L]]
    f <- .lookup_file(z[[1L]], gt)
    ys <- gt[[4L]] + c(0, 260) * gt[[6L]]
    b <- gdalraster::transform_bounds(
      c(gt[[1L]], min(ys), gt[[1L]] + 300 * gt[[2L]], max(ys)), z[[1L]], z[[3L]]
    )
    # a window past the source on every side
    r <- z[[4L]]
    nx <- as.integer(ceiling((b[[3L]] - b[[1L]]) / r)) + 20L
    ny <- as.integer(ceiling((b[[4L]] - b[[2L]]) / r)) + 20L
    x0 <- b[[1L]] - 10 * r
    y1 <- b[[4L]] + 10 * r
    g <- grid_spec(z[[3L]], extent = c(x0, y1 - ny * r, x0 + nx * r, y1), dims = c(nx, ny), dtype = "f32")
    for (win in list(c(0L, 0L, nx, ny), c(37L, 41L, 1L, 1L), c(5L, 90L, nx - 9L, 2L), c(33L, 8L, 65L, 97L))) {
      want <- gdal_warp_window(
        f, 1:2, g, win[[1L]], win[[2L]], win[[3L]], win[[4L]],
        nodata = -1, out = "raw_f32", exact = TRUE, overviews = FALSE
      )
      expect_identical(.looked_up(f, g, win), as.vector(want), info = paste(nm, toString(win)))
    }
    expect_gt(mean(!is.nan(readBin(want, "numeric", 2 * 65 * 97, 4L))), 0.5)
  }
})

test_that("a wide shallow share reads its source in pieces", {
  f <- .lookup_file("EPSG:32721", c(815000, 10, 0, 7870080, 0, 10), nx = 2400L)
  p <- gdalraster::transform_xy(cbind(815000, 7871000), "EPSG:32721", "EPSG:32722")
  g <- grid_spec(
    "EPSG:32722",
    extent = c(p[[1L]], p[[2L]] - 200, p[[1L]] + 24000, p[[2L]]),
    dims = c(2400L, 20L), dtype = "f32"
  )
  seen <- NULL
  read <- gdal_read_window
  testthat::local_mocked_bindings(gdal_read_window = function(path, band, x_off, y_off, x_size, y_size, ...) {
    seen <<- c(seen, x_size * y_size)
    read(path, band, x_off, y_off, x_size, y_size, ...)
  })
  win <- c(0L, 0L, 2400L, 20L)
  got <- .looked_up(f, g, win)
  expect_gt(length(seen), 1L)
  want <- gdal_warp_window(f, 1:2, g, 0L, 0L, 2400L, 20L, nodata = -1, out = "raw_f32", exact = TRUE, overviews = FALSE)
  expect_identical(got, as.vector(want))
  # a share off the source reads nothing
  seen <- NULL
  far <- grid_spec("EPSG:32722", extent = c(5e5, 7e6, 501000, 7001000), res = 10, dtype = "f32")
  src <- .lookup_spec(.gdal_probe(f), g, 1:2, -1)
  buf <- .Call("garry_paste_f32", NULL, raw(0), as.numeric(c(2, 50, 50, 0, 0, 0, 0)), PACKAGE = "garry")
  gdal_lookup_window(buf, c(2, 50, 50), f, 1:2, src, far, c(0, 0), c(0, 0, 50, 50), -1)
  expect_null(seen)
  expect_true(all(is.nan(readBin(buf, "numeric", 5000L, 4L))))
})

test_that("a point with no image leaves its cell empty", {
  xy <- cbind(c(500000, 1e12), c(7e6, 1e12))
  got <- expect_no_warning(.transform_cells(xy, "EPSG:32722", "EPSG:4326"))
  expect_true(all(is.finite(got[1L, ])))
  expect_false(any(is.finite(got[2L, ])))
  expect_false(any(is.finite(.transform_cells(xy[2L, , drop = FALSE], "EPSG:32722", "EPSG:4326"))))
  expect_error(.transform_cells(xy, "EPSG:32722", "not a crs"))
})

test_that("only a source a plain read serves on one datum is looked up", {
  f <- .lookup_file("EPSG:32721", c(815000, 10, 0, 7870080, 0, 10))
  spec <- function(crs, res, nodata = -1) {
    p <- gdalraster::transform_xy(cbind(816000, 7871000), "EPSG:32721", crs)
    g <- grid_spec(crs, extent = c(p[[1L]], p[[2L]] - 100 * res, p[[1L]] + 100 * res, p[[2L]]), res = res)
    .lookup_spec(.gdal_probe(f), g, 1:2, nodata)
  }
  expect_false(is.null(spec("EPSG:32722", 10)))
  expect_null(spec("EPSG:32722", 30)) # coarser than the source
  expect_null(spec("EPSG:32722", 10, nodata = -2)) # the file masks its own
  expect_null(spec("EPSG:29192", 10)) # SAD69
  # complex cells have no plain read
  cx <- withr::local_tempfile(fileext = ".tif")
  gdalraster::translate(f, cx, cl_arg = c("-ot", "CInt16"), quiet = TRUE)
  expect_null(.lookup_spec(.gdal_probe(cx), grid_spec(
    "EPSG:32722", extent = c(184000, 7870000, 185000, 7871000), res = 10
  ), 1L, -1))
  expect_true(.lookup_projection("EPSG:3035"))
  expect_false(.lookup_projection("EPSG:5514")) # Krovak
  expect_false(.lookup_projection("+proj=igh +datum=WGS84"))
  expect_true(.crs_same_datum("EPSG:32722", "EPSG:4326"))
  expect_false(.crs_same_datum("EPSG:32632", "EPSG:3035")) # ETRS89
})

test_that("a source with overviews is looked up only at about its own resolution", {
  f <- .lookup_file("EPSG:32631", c(500000, 10, 0, 8440000, 0, -10))
  looked <- function(res) {
    p <- gdalraster::transform_xy(cbind(501500, 8438700), "EPSG:32631", "EPSG:3413")
    g <- grid_spec("EPSG:3413", extent = c(p[[1L]], p[[2L]] - 50 * res, p[[1L]] + 50 * res, p[[2L]]), res = res)
    !is.null(.lookup_spec(.gdal_probe(f), g, 1:2, -1))
  }
  # the tile lies at 45 degrees on the target: its size there says nothing
  # of its resolution
  expect_identical(vapply(c(10, 14.5, 25), looked, NA), c(TRUE, TRUE, FALSE))
  ds <- new(gdalraster::GDALRaster, f, read_only = FALSE)
  ds$buildOverviews("NEAREST", 2L, 0L)
  ds$close()
  .gdal_handle_cap(.gdal_handle_cap(0L))
  expect_identical(vapply(c(10, 14.5, 25), looked, NA), c(TRUE, FALSE, FALSE))
})

test_that("tiles at the 180 degree meridian keep the warper and lose no cell", {
  spec <- function(f, g) .lookup_spec(.gdal_probe(f), g, 1:2, -1)
  d <- 0.01
  read <- function(paths, g) {
    readBin(
      gdal_read_window_multi(
        paths, 1L, 0L, 0L, g@dims[["x"]], g@dims[["y"]],
        decim = .mosaic_read_spec(paths, g, 1L, -1), nodata = -1, out = "raw_f32"
      ),
      "numeric", prod(g@dims), 4L
    )
  }
  warped <- function(paths, g) {
    readBin(
      gdal_warp_window(
        paths, 1L, g, 0L, 0L, g@dims[["x"]], g@dims[["y"]],
        nodata = -1, out = "raw_f32", exact = TRUE, overviews = FALSE
      ),
      "numeric", prod(g@dims), 4L
    )
  }
  withr::local_options(garry.warp_exact = TRUE)
  # one tile a side, onto the UTM zone they share an edge of
  sides <- c(.lookup_file("EPSG:4326", c(177, d, 0, -16, 0, -d)), .lookup_file("EPSG:4326", c(-180, d, 0, -16, 0, -d)))
  mid <- gdalraster::transform_xy(cbind(180, -17), "EPSG:4326", "EPSG:32760")
  x0 <- round(mid[[1L]], -3)
  y0 <- round(mid[[2L]], -3)
  utm <- grid_spec("EPSG:32760", extent = c(x0 - 1e5, y0 - 5e4, x0 + 1e5, y0 + 5e4), res = 1000, dtype = "f32")
  for (f in sides) {
    expect_null(spec(f, utm))
  }
  expect_identical(read(sides, utm), warped(sides, utm))
  # longitudes past 180: GDAL wraps them into the file's own range
  wide <- .lookup_file("EPSG:4326", c(178.5, d, 0, -16, 0, -d))
  expect_null(spec(wide, utm))
  expect_identical(read(c(wide, wide), utm), warped(c(wide, wide), utm))
  # a projected tile across it, and one that holds a pole
  west <- gdalraster::transform_xy(cbind(179.9, -17), "EPSG:4326", "EPSG:32760")
  expect_null(spec(.lookup_file("EPSG:32760", c(west[[1L]], 100, 0, west[[2L]], 0, -100)), utm))
  polar <- grid_spec("EPSG:3995", extent = c(-1e5, -1e5, 1e5, 1e5), res = 1000, dtype = "f32")
  expect_null(spec(.lookup_file("EPSG:3413", c(-15000, 100, 0, 13000, 0, -100)), polar))
  # a tile well clear of it is looked up
  expect_false(is.null(spec(.lookup_file("EPSG:4326", c(174, d, 0, -16, 0, -d)), utm)))
})

test_that("a coordinate that jumps between two nodes goes to the exact transform", {
  # a target across the meridian, from a tile on one side of it: between two
  # nodes the source column falls by a whole turn
  gt <- c(174, 0.01, 0, -16, 0, -0.01)
  src <- list(gt = gt, nx = 300, ny = 260, crs = gdalraster::srs_to_wkt("EPSG:4326"))
  g <- grid_spec("EPSG:3832", extent = c(2.5e6, -2.1e6, 3.7e6, -1.7e6), res = 2000, dtype = "f32")
  map <- .lookup_map(src, g, 0, 0, 600, 200)
  q <- .transform_cells(
    cbind(2.5e6 + (rep(0:599, 200) + 0.5) * 2000, -1.7e6 - (rep(0:199, each = 600) + 0.5) * 2000),
    g@crs, src$crs
  )
  col <- floor((q[, 1L] - gt[[1L]]) / gt[[2L]])
  row <- floor((q[, 2L] - gt[[4L]]) / gt[[6L]])
  on <- col >= 0 & col < 300 & row >= 0 & row < 260
  expect_gt(max(abs(diff(q[1:600, 1L]))), 300)
  expect_identical(map$col, as.integer(ifelse(on, col, -1)))
  expect_identical(map$row, as.integer(ifelse(on, row, -1)))
})

test_that("a centre on the source's far edge is off it", {
  # an odd number of pixels, half a pixel off the target: the last centres
  # fall on the far edges
  f <- .lookup_file("EPSG:32631", c(695000, 10, 0, 5800000, 0, -10), nx = 301L)
  g <- grid_spec("EPSG:32631", extent = c(694985, 5797385, 698035, 5800015), res = 10, dtype = "f32")
  win <- c(0L, 0L, g@dims[["x"]], g@dims[["y"]])
  want <- gdal_warp_window(
    f, 1:2, g, 0L, 0L, win[[3L]], win[[4L]],
    nodata = -1, out = "raw_f32", exact = TRUE, overviews = FALSE
  )
  expect_identical(.looked_up(f, g, win), as.vector(want))
})

test_that("a masked source keeps the warper, and a mosaic warps it alone", {
  tiles <- .south_up_tiles(1L)
  g <- .south_up_grid()
  masked <- file.path(tempdir(), "garry-south-up-masked.tif")
  if (!file.exists(masked)) {
    # its nodata becomes an internal mask the warper honours
    gdalraster::translate(
      tiles[[2L]],
      masked,
      cl_arg = c("-a_nodata", "none", "-mask", "1"),
      quiet = TRUE
    )
  }
  expect_null(.rio_direct_spec(masked, g, "near", partial = TRUE))
  expect_identical(
    .warped(.mosaic_read_spec(c(tiles[[1L]], masked), g, 1L)),
    c(FALSE, TRUE)
  )
  ds <- function() lazy_dataset(c(tiles[[1L]], masked), g, resampling = "near")
  expect_identical(
    collect(stack_bands(ds()), distributed = FALSE),
    with_warper(collect(stack_bands(ds()), distributed = FALSE))
  )
})

test_that("overlapping float tiles keep the warper unless their nodata is NaN", {
  tiles <- .float_tiles()
  g <- .south_up_grid()
  # the warper lets the second tile's NaN cover the first's values
  expect_null(.mosaic_read_spec(tiles, g, 1L, nodata = -9999))
  expect_false(is.null(.mosaic_read_spec(tiles, g, 1L, nodata = NaN)))
  ds <- function() lazy_dataset(tiles, g, resampling = "near")
  expect_identical(
    collect(stack_bands(ds()), distributed = FALSE),
    with_warper(collect(stack_bands(ds()), distributed = FALSE))
  )
})

test_that("a node nodata over a south-up file's own keeps the warper", {
  f <- .south_up_tiles(1L)[[1L]]
  sub <- grid_spec("EPSG:32736", c(500010, 8600010, 500050, 8600040), res = 10)
  expect_null(.rio_direct_spec(f, sub, "near", nodata = -2))
  expect_false(is.null(.rio_direct_spec(f, sub, "near", nodata = -1)))
})

test_that("a mosaic read gives f32 values whatever the window", {
  dir <- file.path(tempdir(), "garry-f64-tiles")
  dir.create(dir, showWarnings = FALSE)
  mk <- function(name, x0) {
    f <- file.path(dir, name)
    if (!file.exists(f)) {
      ds <- gdalraster::create(
        "GTiff",
        f,
        6L,
        5L,
        1L,
        "Float64",
        return_obj = TRUE
      )
      ds$setProjection(gdalraster::srs_to_wkt("EPSG:32736"))
      ds$setGeoTransform(c(x0, 10, 0, 8600000, 0, 10))
      ds$write(1L, 0L, 0L, 6L, 5L, 20.1 + seq_len(30))
      ds$close()
    }
    f
  }
  tiles <- c(mk("a.tif", 500000), mk("b.tif", 500060))
  ds <- function() lazy_dataset(tiles, .south_up_grid(), resampling = "near")
  withr::local_options(garry.chunk_target_px = 4)
  small <- collect(stack_bands(ds()), distributed = FALSE)
  withr::local_options(garry.chunk_target_px = 1e6)
  expect_identical(small, collect(stack_bands(ds()), distributed = FALSE))
})

test_that("several sources on their own grid read source by source", {
  tiles <- .south_up_tiles(2L)
  ds <- function() lazy_dataset(tiles, resampling = "near")
  p <- plan_lazy(stack_bands(ds()))
  rs <- Filter(function(s) s@kind == "source_read", p@stages)[[1L]]
  expect_length(.stage_read_args(p@graph, rs)$decim$parts, 2L)
  expect_identical(
    collect(stack_bands(ds()), distributed = FALSE),
    with_warper(collect(stack_bands(ds()), distributed = FALSE))
  )
})

test_that("a multi-band warp masks each band's nodata alone", {
  f <- file.path(tempdir(), "garry-band-nodata.tif")
  if (!file.exists(f)) {
    ds <- gdalraster::create(
      "GTiff",
      f,
      4L,
      3L,
      2L,
      "Int16",
      options = "INTERLEAVE=PIXEL",
      return_obj = TRUE
    )
    ds$setProjection(gdalraster::srs_to_wkt("EPSG:32736"))
    ds$setGeoTransform(c(500000, 10, 0, 8600030, 0, -10))
    v1 <- seq_len(12)
    v1[2] <- -1L
    v2 <- seq_len(12) + 100L
    v2[7] <- -1L
    ds$setNoDataValue(1L, -1)
    ds$setNoDataValue(2L, -1)
    ds$write(1L, 0L, 0L, 4L, 3L, v1)
    ds$write(2L, 0L, 0L, 4L, 3L, v2)
    ds$close()
  }
  g <- grid_spec(
    "EPSG:32735",
    gdalraster::transform_bounds(
      c(500000, 8600000, 500040, 8600030),
      "EPSG:32736",
      "EPSG:32735"
    ),
    res = 10
  )
  both <- gdal_warp_window(
    f,
    1:2,
    g,
    0L,
    0L,
    g@dims[["x"]],
    g@dims[["y"]],
    nodata = -1
  )
  one <- gdal_warp_window(
    f,
    2L,
    g,
    0L,
    0L,
    g@dims[["x"]],
    g@dims[["y"]],
    nodata = -1
  )
  expect_identical(both[2L, , ], one)
  expect_false(any(both == -1, na.rm = TRUE))
})

test_that("a source that will not open fails the plan, it does not change the route", {
  f <- fixture_gradient_f32()
  g <- gdal_grid_spec(f)$grid
  real <- garry:::.gdal_handle
  broken <- TRUE
  testthat::local_mocked_bindings(.gdal_handle = function(path, ...) {
    if (broken) stop("the network blinked")
    real(path, ...)
  })
  for (probe in list(
    function() garry:::.rio_direct_spec(f, g, "near"),
    function() garry:::.mosaic_read_spec(c(f, f), g, nodata = NaN),
    function() garry:::.bands_share_blocks(f)
  )) {
    err <- expect_error(probe(), class = "garry_read_error")
    expect_match(conditionMessage(err), "the network blinked", fixed = TRUE)
    expect_match(conditionMessage(err), basename(f), fixed = TRUE)
  }
  broken <- FALSE
  # the failed attempt left no memo behind
  expect_false(is.null(garry:::.mosaic_read_spec(c(f, f), g, nodata = NaN)))
})

test_that("a dtype that cannot be read is no reason to guess its size", {
  ds <- list(
    getBlockSize = function(b) c(16L, 16L),
    getDataTypeName = function(b) stop("band gone")
  )
  expect_error(garry:::.gdal_band_slab(ds, 1L, 16L, 16L), "band gone")
})

test_that("a local .vrt that cannot be read fails, and a /vsi one is not local", {
  d <- tempfile(fileext = ".vrt")
  dir.create(d) # exists, cannot be read
  on.exit(unlink(d, recursive = TRUE))
  expect_error(suppressWarnings(garry:::.raw_vrt_info(d)))
  expect_null(garry:::.raw_vrt_info("/vsicurl/https://x.test/a.vrt"))
})

# Every band of a file as GDAL reads it: row by row, NA at nodata.
.file_bands <- function(f) {
  d <- methods::new(gdalraster::GDALRaster, f)
  on.exit(d$close())
  nx <- d$getRasterXSize()
  ny <- d$getRasterYSize()
  lapply(seq_len(d$getRasterCount()), function(b) d$read(b, 0L, 0L, nx, ny, nx, ny))
}

# Band `b` of the two south-up tiles on .south_up_grid(), in plain R: the
# second tile wins where it holds data, shows the first through its nodata.
.south_up_mosaic <- function(b) {
  out <- matrix(NA_integer_, 7L, 12L)
  for (seed in 1:2) {
    v <- seed * 1000L + b * 100L + seq_len(30L)
    v[1:3] <- NA
    tile <- matrix(v, 5L, 6L, byrow = TRUE)[5:1, ] # north first
    ok <- !is.na(tile)
    out[2:6, 4L * seed - 2L + 0:5][ok] <- tile[ok]
  }
  as.vector(t(out))
}

# A skip here ends the file, so this block stays last.
local({
  skip_on_cran()
  local_pools(2, 1)

  test_that("pooled integer writes of direct reads match the warper", {
    z <- .zarr_south()
    flip <- grid_spec("EPSG:32736", c(500010, 8600010, 500050, 8600040), res = 10)
    cases <- list(
      # straight into integer planes
      "Zarr year" = list(
        x = function() z$yr,
        dtype = "i8",
        nodata = -128L,
        want = lapply(1:4, function(b) {
          v <- as.vector(t(z$fx$vals[3L, b, 1:12, 1:20]))
          v[v == -128L] <- NA
          v
        })
      ),
      # straight into flipped integer planes: the file's rows 4 to 2 from
      # the south, columns 2 to 5
      "flipped source" = list(
        x = function() stack_bands(lazy_dataset(.south_up_tiles(1L)[[1L]], flip, resampling = "near")),
        dtype = "i16",
        nodata = -1L,
        want = list(as.vector(t(outer(4:2, 2:5, function(r, q) 1100L + (r - 1L) * 6L + q))))
      ),
      # windows of 3 x 3 px straddle the tiles, their overlap and the margin
      "mosaic parts" = list(
        x = function() lazy_dataset(.south_up_tiles(2L), .south_up_grid(), resampling = "near"),
        dtype = "i16",
        nodata = -1L,
        want = lapply(1:2, .south_up_mosaic),
        px = 9
      )
    )
    for (nm in names(cases)) {
      case <- cases[[nm]]
      pooled <- tempfile(fileext = ".tif")
      warped <- tempfile(fileext = ".tif")
      .with_chunk_px(case$px, {
        write_tif(case$x(), pooled, dtype = case$dtype, nodata = case$nodata, distributed = TRUE)
        with_warper(
          write_tif(case$x(), warped, dtype = case$dtype, nodata = case$nodata, distributed = FALSE)
        )
      })
      expect_identical(gdal_grid_spec(pooled)$grid@dtype, case$dtype, info = nm)
      expect_identical(.file_bands(pooled), case$want, info = nm)
      expect_identical(.file_bands(warped), case$want, info = nm)
    }
  })
})

test_that("a tile across the antimeridian leaves a mosaic to the warper", {
  tile <- function(crs, x0, value) {
    fixture_tile(value, gt = c(x0, 100, 0, 8120000, 0, -100), nx = 200L, ny = 200L, crs = crs)
  }
  # both straddle 180 degrees, near Fiji
  west <- tile("EPSG:32760", 810000, 1)
  east <- tile("EPSG:32701", 170000, 2)
  b <- gdal_grid_spec(west)$grid
  edges <- gdalraster::transform_bounds(b@extent, b@crs, "EPSG:4326", densify_pts = 1001L)
  expect_gt(edges[[1L]], edges[[3L]]) # transform_bounds' sign of the crossing
  g <- grid_spec("EPSG:4326", extent = c(179.7, edges[[2L]], 180, edges[[4L]]), dims = c(120L, 80L), dtype = "f32")
  expect_null(gdal_footprint_px(west, g))
  expect_null(.mosaic_read_spec(c(west, east), g, 1L, numeric(0)))
  got <- collect(lazy_dataset(c(west, east), grid = g), distributed = FALSE)
  expect_gt(sum(!is.nan(got)), 0L)
  testthat::local_mocked_bindings(.reads_tile_by_tile = function(...) FALSE)
  expect_identical(collect(lazy_dataset(c(west, east), grid = g), distributed = FALSE), got)
})
