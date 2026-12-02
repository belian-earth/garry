# Range fetch of remote COGs (fetch_ranges.R). Gates: ranges merge, split
# into tasks and map a sparse mirror that reads as the file; a stage's plan
# covers every byte its reads take (a mirror whose gaps hold 0xFF reads
# identically); a fetched collect matches a direct one and its reads request
# nothing beyond the fetch; local, non-COG, declared and "direct" sources are
# not fetched.

skip_if_not(
  "read_ranges" %in% names(gdalraster::VSIFile@methods),
  "gdalraster has no VSIFile$read_ranges()"
)

# A COG of `size` px a side, 256 px tiles, DEFLATE, with overviews, in `dir`:
# .http_tiffs()' pixels, 10 m in EPSG:3857 from (0, 20480) down and right.
.fr_cog <- function(dir, name = "cog.tif", size = 1024L) {
  .http_tiffs(dir, "plain.tif", size = size)
  f <- file.path(dir, name)
  gdalraster::translate(
    file.path(dir, "plain.tif"),
    f,
    cl_arg = c("-of", "COG", "-co", "BLOCKSIZE=256", "-co", "COMPRESS=DEFLATE"),
    quiet = TRUE
  )
  unlink(file.path(dir, "plain.tif"))
  f
}

.fr_env <- function(env = parent.frame()) {
  withr::local_envvar(
    CPL_VSIL_CURL_USE_HEAD = "NO",
    GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR",
    .local_envir = env
  )
}

# The first stage of plan `p` of `kind`.
.fr_stage <- function(p, kind) {
  Filter(function(s) s@kind == kind, p@stages)[[1L]]
}

# A mirror of plan `fr`'s file in `dir`: its ranges fetched into blobs, its
# gaps from the remote file, or with `poison` filled with 0xFF.
.fr_mirror <- function(
  fr,
  dir,
  poison = FALSE,
  task_bytes = .fetch_ranges_task_bytes
) {
  pieces <- .fetch_ranges_pieces(fr$start, fr$end, task_bytes)
  blobs <- file.path(dir, paste0("b", seq_len(max(pieces$task)), ".bytes"))
  for (k in unique(pieces$task)) {
    sel <- pieces$task == k
    gdal_fetch_ranges(
      fr$file,
      blobs[[k]],
      pieces$start[sel],
      pieces$end[sel] - pieces$start[sel]
    )
  }
  xml <- .fetch_ranges_xml(fr$file, fr$size, pieces, blobs)
  if (poison) {
    hole <- grepl(.xml_escape(.gdal_href(fr$file)), xml, fixed = TRUE)
    xml[hole] <- sub(
      "^<SubfileRegion><Filename[^>]*>[^<]*</Filename>(<DestinationOffset>[0-9]+</DestinationOffset>)<SourceOffset>[0-9]+</SourceOffset>(<RegionLength>[0-9]+</RegionLength>)</SubfileRegion>$",
      "<ConstantRegion>\\1\\2<Value>255</Value></ConstantRegion>",
      xml[hole]
    )
    stopifnot(!any(grepl(.gdal_href(fr$file), xml, fixed = TRUE)))
  }
  path <- file.path(dir, if (poison) "poison.tif" else "mirror.tif")
  writeLines(xml, path)
  paste0("/vsisparse/", path)
}

test_that("ranges merge, split into tasks and map a mirror that reads as the file", {
  m <- .fetch_ranges_merge(
    c(10, 0, 100, 5000, 7000),
    c(20, 15, 200, 6000, 7000),
    5500,
    gap = 50
  )
  expect_identical(m, list(start = c(0, 100, 5000), end = c(20, 200, 5500)))
  # too many ranges: the gap widens until half the regions hold them
  m <- .fetch_ranges_merge(
    seq(0, 9900, by = 100),
    seq(10, 9910, by = 100),
    1e4,
    gap = 10,
    max_regions = 8L
  )
  expect_lte(length(m$start), 4L)
  expect_identical(c(m$start[[1L]], m$end[[length(m$end)]]), c(0, 9910))

  p <- .fetch_ranges_pieces(c(0, 100), c(50, 400), task_bytes = 128)
  expect_identical(p$start, c(0, 100, 228, 356))
  expect_identical(p$end, c(50, 228, 356, 400))
  expect_identical(p$task, 1:4)
  expect_identical(p$at, c(0, 0, 0, 0))
  p <- .fetch_ranges_pieces(c(0, 100, 300), c(20, 150, 310), task_bytes = 128)
  expect_identical(p$task, c(1L, 1L, 1L))
  expect_identical(p$at, c(0, 20, 70))

  # a local file stands in for the remote one: the mirror reads as the file,
  # and with its gaps filled reads 0xFF exactly in them
  dir <- withr::local_tempdir("fr")
  f <- file.path(dir, "bytes.bin")
  set.seed(1)
  bytes <- as.raw(sample(0:254, 20000, replace = TRUE))
  writeBin(bytes, f)
  fr <- list(
    file = f,
    size = 20000,
    start = c(0, 5000, 12000),
    end = c(100, 9000, 12500)
  )
  read_all <- function(path) {
    vf <- methods::new(gdalraster::VSIFile, path)
    on.exit(vf$close())
    vf$ingest(-1)
  }
  for (tb in c(.fetch_ranges_task_bytes, 1000)) {
    expect_identical(read_all(.fr_mirror(fr, dir, task_bytes = tb)), bytes)
  }
  got <- read_all(.fr_mirror(fr, dir, poison = TRUE))
  fetched <- c(1:100, 5001:9000, 12001:12500)
  expect_identical(got[fetched], bytes[fetched])
  expect_true(all(got[-fetched] == as.raw(255)))
})

test_that("a stage's plan covers every byte its reads take", {
  .fr_env()
  dir <- withr::local_tempdir("frc")
  .fr_cog(dir)
  S <- .http_log_server(dir)
  u <- S$url("cog.tif")
  r <- lazy_source(u)
  grids <- list(
    # a bilinear warp onto another CRS
    warp = list(
      to = grid_spec(
        "EPSG:4326",
        extent = c(0.01, 0.1, 0.07, 0.16),
        dims = c(300L, 300L),
        dtype = "f32"
      ),
      resampling = "bilinear"
    ),
    # an aligned grid at a quarter of the resolution: a decimating read
    direct = list(
      to = grid_spec(
        "EPSG:3857",
        extent = c(0, 10240, 10240, 20480),
        dims = c(256L, 256L),
        dtype = "f32"
      ),
      resampling = "average"
    )
  )
  mk <- withr::local_tempdir("frm")
  for (route in names(grids)) {
    g <- grids[[route]]
    p <- plan_lazy(align_to(r, g$to, resampling = g$resampling) + 1)
    s <- .fr_stage(p, "warp")
    ra <- .stage_read_args(p@graph, s)
    fr <- .fetch_ranges_plan(p@graph, s, ra)
    expect_identical(fr$route, route)
    d <- file.path(mk, route)
    dir.create(d)
    ra2 <- .fetch_ranges_rewrite(
      ra,
      fr$route,
      fr$file,
      .fr_mirror(fr, d, poison = TRUE),
      file.path(d, "w.vrt")
    )
    ck <- chunk_iter(s@chunks)
    for (j in seq_len(nrow(ck))) {
      expect_identical(
        .exec_read_padded(ra2, s@chunks, ck[j, ]),
        .exec_read_padded(ra, s@chunks, ck[j, ]),
        info = paste(route, "chunk", j)
      )
    }
  }
  # a plain read of the file's own pixels
  p <- plan_lazy(r + 1)
  s <- .fr_stage(p, "source_read")
  ra <- .stage_read_args(p@graph, s)
  fr <- .fetch_ranges_plan(p@graph, s, ra)
  expect_identical(fr$route, "read")
  ra2 <- .fetch_ranges_rewrite(
    ra,
    fr$route,
    fr$file,
    .fr_mirror(fr, mk, poison = TRUE),
    NULL
  )
  core <- chunk_iter(s@chunks)[1L, ]
  expect_identical(
    .exec_read_padded(ra2, s@chunks, core),
    .exec_read_padded(ra, s@chunks, core)
  )
})

test_that("a fetched collect matches a direct one, and its reads request nothing more", {
  .fr_env()
  dir <- withr::local_tempdir("fre")
  .fr_cog(dir)
  S <- .http_log_server(dir)
  u <- S$url("cog.tif")
  to <- grid_spec(
    "EPSG:4326",
    extent = c(0.01, 0.1, 0.07, 0.16),
    dims = c(300L, 300L),
    dtype = "f32"
  )
  x <- align_to(lazy_source(u), to, resampling = "bilinear") + 1
  p <- plan_lazy(x)
  s <- .fr_stage(p, "warp")
  withr::local_options(garry.fetch = "auto")
  fr <- .fetch_ranges_plan(p@graph, s, .stage_read_args(p@graph, s))
  num <- function(x) formatC(x, format = "f", digits = 0)
  planned <- paste0("bytes=", num(fr$start), "-", num(fr$end - 1))

  local_pools(2, 1)
  withr::local_options(garry.fetch = "direct")
  direct <- collect(x)
  withr::local_options(garry.fetch = "auto")
  S$clear()
  fetched <- collect(x)
  expect_identical(fetched, direct)
  # every ranged request is a planned range: the reads took the mirror alone
  ranged <- S$log()$range[S$log()$range != "-"]
  expect_setequal(ranged, planned)
  # the run's fetch directory is gone
  expect_length(
    Sys.glob(file.path(
      c("/dev/shm", tempdir()),
      paste0("garry-fetch-", Sys.getpid(), "x*")
    )),
    0L
  )
})

test_that("local, non-COG, declared and direct sources are not fetched", {
  .fr_env()
  dir <- withr::local_tempdir("frn")
  cog <- .fr_cog(dir)
  # overviews added to a tiled file go after its data: not a COG. (GDAL
  # checks overviews only past 512 px a side, so the file is larger.)
  .http_tiffs(dir, "tiled.tif", size = 1024L)
  ds <- methods::new(
    gdalraster::GDALRaster,
    file.path(dir, "tiled.tif"),
    read_only = FALSE
  )
  ds$quiet <- TRUE
  ds$buildOverviews("NEAREST", 2L, 0L)
  ds$close()
  S <- .http_log_server(dir)
  plan_of <- function(path, ...) {
    p <- plan_lazy(lazy_source(path, ...) + 1)
    s <- .fr_stage(p, "source_read")
    .fetch_ranges_plan(p@graph, s, .stage_read_args(p@graph, s))
  }
  withr::local_options(garry.fetch = "auto")
  expect_null(plan_of(cog))
  expect_null(plan_of(S$url("tiled.tif")))
  expect_false(is.null(plan_of(S$url("cog.tif"))))
  # a source given its grid is not opened to plan its reads
  declared <- grid_spec(
    "EPSG:3857",
    extent = c(0, 10240, 10240, 20480),
    dims = c(1024L, 1024L),
    dtype = "f32"
  )
  S$clear()
  expect_null(plan_of(
    S$url("cog.tif"),
    grid = declared,
    block_dim = c(256L, 256L)
  ))
  expect_identical(nrow(S$log()), 0L)
  withr::local_options(garry.fetch = "direct")
  expect_null(plan_of(S$url("cog.tif")))
})
