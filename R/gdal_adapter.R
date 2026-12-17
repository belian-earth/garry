#' @include grid.R
#' @keywords internal
NULL

# ---------------------------------------------------------------------------
# The GDAL adapter: the ONLY file that speaks GDAL conventions (decision
# D13, grep-enforced by test-gdal-quarantine.R; the srs_*/transform_*
# helpers in grid.R/chunk_grid.R are the sanctioned exceptions).
#
# Conventions translated here and nowhere else:
# - GDAL row-major reads -> garry [row = y, col = x] matrices, north-up,
#   row 1 = northernmost (D13);
# - GDT_* names -> garry dtype strings;
# - file/user nodata -> NaN at read time (D8): downstream code never
#   sees a sentinel.
# ---------------------------------------------------------------------------

# A number as text for a GDAL argument, a VRT or a key: 17 significant
# digits, which every double survives.
.gdal_num <- function(v) formatC(v, format = "g", digits = 17, width = 1)

# GDAL data type name -> garry dtype.
.gdal_dtype_map <- c(
  Byte = "u8",
  Int8 = "i8",
  UInt16 = "u16",
  Int16 = "i16",
  UInt32 = "u32",
  Int32 = "i32",
  UInt64 = "u64",
  Int64 = "i64",
  Float32 = "f32",
  Float64 = "f64"
)

# A band's garry dtype.
.gdal_band_dtype <- function(ds, band) {
  name <- ds$getDataTypeName(band)
  dtype <- unname(.gdal_dtype_map[name])
  if (is.na(dtype)) {
    where <- .url_scrub(ds$getFilename())
    cli::cli_abort("unsupported GDAL data type {.val {name}} in {.path {where}}.")
  }
  dtype
}

# What a file stores that a GridSpec does not show: the band's type, which a
# sentinel or scale widens on the grid, and its row order, which
# gdal_grid_spec() normalises to north-up. A warped VRT holds both.
.gdal_stored <- function(ds, band) {
  list(dtype = .gdal_band_dtype(ds, band), south_up = ds$getGeoTransform()[[6L]] > 0)
}

# Dataset handle cache: open once per (path, open options) per process,
# LRU-capped. An open dataset is not free: a GTI/warped mosaic pins
# warper buffers, VSICURL caches and block-cache pages, so a daemon
# that reads many distinct slices grows without bound if handles are
# never closed (measured: multi-GB per daemon, machine OOM). Eviction
# closes the least-recently-used handle; reopening is milliseconds.
.gdal_cache <- new.env(parent = emptyenv())
.gdal_cache$handles <- list() # named, insertion-ordered = LRU order
.gdal_cache$stamps <- list() # key -> .gdal_local_stamp() at open
.gdal_cache$zarr_bytes <- list() # key -> bytes read through a Zarr handle
.gdal_cache$header_bytes <- 0 # see .gdal_note_header()
.gdal_cache$cap <- 4L # LRU depth: see .gdal_handle_cap()
.gdal_cache$gti_meta <- new.env(parent = emptyenv()) # see .gti_meta()
.gdal_cache$warp_vrt <- new.env(parent = emptyenv()) # see gdal_warp_vrt()

# Set this process's handle-cache depth, returning the old one. A read
# daemon holds garry_daemons()'s `read_handles`; a read that needs every
# one of several sources open raises it for that read.
.gdal_handle_cap <- function(n) {
  old <- .gdal_cache$cap
  .gdal_cache$cap <- as.integer(n)
  invisible(old)
}

# http(s) URLs need the /vsicurl prefix so GDAL reads via HTTP range requests --
# metadata (header/IFD) and windowed pixel reads only -- instead of downloading
# the whole file. A Zarr connection string (ZARR:"<store>":/array) gets the
# same treatment on its store. Idempotent: already-/vsicurl, /vsi*, GTI: and
# local paths pass through unchanged.
.gdal_href <- function(href) {
  if (grepl("^https?://", href)) {
    return(paste0("/vsicurl/", href))
  }
  sub('^ZARR:"(https?://)', 'ZARR:"/vsicurl/\\1', href)
}

# Is a path a remote (network-backed) GDAL source? The handler can sit inside
# another name: ZARR:"/vsicurl/...", vrt:///vsis3/..., /vsizip//vsicurl/...
.gdal_is_remote <- function(path) {
  grepl(
    '/vsi(curl|s3|gs|az|adls|oss|swift|hdfs|webhdfs)(_streaming)?[/?]|^https?://|^[A-Za-z0-9_]+:"https?://',
    path
  )
}

# Does reading `path` reach the network? A VRT is a local file whatever its
# sources are, and GDAL lists only the first level of them. `seen` ends the walk
# at VRTs that reference each other.
.gdal_reads_remote <- function(path, seen = character(0)) {
  ds <- .gdal_probe(path)
  files <- ds$getFileList()
  seen <- c(seen, ds$getFilename())
  inner <- setdiff(files[grepl("\\.vrt$", files, ignore.case = TRUE)], seen)
  any(.gdal_is_remote(files)) || any(vapply(inner, .gdal_reads_remote, NA, seen = seen))
}

# The extra (non-spatial) dimensions of a multidimensional array read
# through its classic view. GDAL exposes an N-D array (Zarr, and other
# multidim drivers) as one band per combination of its extra dims and
# tags each band DIM_<dim>_INDEX (0-based) plus DIM_<dim>_VALUE when the
# dim has a coordinate array. A data.frame with one row per file band
# (`band`) and `<dim>_index` / `<dim>_value` columns, its dim names in
# attr "dims"; NULL for an ordinary multi-band file.
.gdal_band_dims <- function(ds) {
  nb <- ds$getRasterCount()
  kv <- lapply(seq_len(nb), function(b) {
    m <- ds$getMetadata(b, "")
    m <- m[grepl("^DIM_.+_(INDEX|VALUE)=", m)]
    stats::setNames(sub("^[^=]*=", "", m), sub("=.*$", "", m))
  })
  keys <- unique(unlist(lapply(kv, names)))
  dims <- sub("^DIM_(.+)_INDEX$", "\\1", grep("_INDEX$", keys, value = TRUE))
  if (!length(dims)) {
    return(NULL)
  }
  out <- data.frame(band = seq_len(nb))
  for (d in dims) {
    ik <- paste0("DIM_", d, "_INDEX")
    vk <- paste0("DIM_", d, "_VALUE")
    out[[paste0(d, "_index")]] <- vapply(kv, function(x) as.integer(x[ik]), integer(1))
    out[[paste0(d, "_value")]] <- vapply(kv, function(x) unname(x[vk]), character(1))
  }
  if (anyNA(out[paste0(dims, "_index")])) {
    return(NULL)
  }
  attr(out, "dims") <- dims
  out
}

# Evaluate `code` with GDAL's error messages silenced (gdalraster's quiet
# handler); errors still reach R as conditions.
.gdal_quiet_errors <- function(code) {
  gdalraster::push_error_handler("quiet")
  on.exit(gdalraster::pop_error_handler(), add = TRUE)
  force(code)
}

# vsicurl allowlist entries (matched as filename suffixes) a Zarr store
# needs: v3 zarr.json and its extensionless chunk keys ({noext}), v2
# metadata keys, and v2 chunk keys such as 0.0.0 (ending in a digit). No
# GDAL sidecar probe (.aux.xml, .ovr, .msk, ...) ends in any of them.
.zarr_allowed_ext <- c(
  ".json", ".zarray", ".zgroup", ".zattrs", ".zmetadata", 0:9, "{noext}"
)

# Is a path a Zarr array (by connection string or store suffix)?
.gdal_is_zarr <- function(path) {
  grepl('^ZARR:|\\.zarr/?$', path, ignore.case = TRUE)
}

# The root of a Zarr store as GDAL opens it, when `path` names a store
# rather than an array in one: ZARR:"<root>" with no array path, or a path
# or URL ending in .zarr. GDAL recognises a store over HTTP only by the
# ZARR: prefix (without it the open fails with a 404), and reads a URL
# through /vsicurl/, so both are added. NULL for anything else, an
# explicit array (ZARR:"<store>":/<array>) included.
.zarr_store_root <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    return(NULL)
  }
  if (grepl('^ZARR:"[^"]+"$', path, ignore.case = TRUE)) {
    inner <- sub('^ZARR:"(.*)"$', "\\1", path, ignore.case = TRUE)
  } else if (
    grepl("\\.zarr/*$", path, ignore.case = TRUE) &&
      # no other driver's prefix (GTI:, NETCDF:"...") or URL scheme
      (!grepl("^[A-Za-z0-9_]{2,}:", path) || grepl("^https?://", path))
  ) {
    inner <- path
  } else {
    return(NULL)
  }
  paste0('ZARR:"', .gdal_href(sub("(.)/+$", "\\1", inner)), '"')
}

.gdal_cache$zarr_stores <- new.env(parent = emptyenv()) # see gdal_zarr_arrays()

# The arrays of the Zarr store at `root` (.zarr_store_root()) that GDAL
# reads as rasters (two or more dimensions), in the order of their paths,
# one row each: `path`, its connection string from its group; `array`, its
# path in the store; `name`, the last part of that; `crs` ("" for none)
# and `xmin`, `ymin`, `xmax`, `ymax`; `declared`, TRUE when the store
# declares the CRS and extent (.zarr_listing()), FALSE when GDAL gives
# them on opening the array, as it does for those named `array` (all
# without it) and leaves the rest NA; and `via_group`, TRUE when the
# array's group declares part of them (.zarr_placed_paths()). NULL for a
# store without consolidated metadata, which garry does not list. A
# remote store's listing, with what GDAL gave, is kept for the session.
gdal_zarr_arrays <- function(root, array = NULL, call = rlang::caller_env()) {
  out <- .gdal_cache$zarr_stores[[root]] %||% .zarr_listing(root, call)
  if (is.null(out)) {
    return(NULL)
  }
  for (i in which(is.na(out$crs) & (is.null(array) | out$name %in% array))) {
    g <- .gdal_georef(out$path[[i]])
    out$crs[[i]] <- g$crs
    out[i, c("xmin", "ymin", "xmax", "ymax")] <- as.list(g$extent)
  }
  if (.gdal_is_remote(root)) {
    .gdal_cache$zarr_stores[[root]] <- out
  }
  out
}

# The zarr-conventions GDAL 3.13 places arrays by, registered in
# zarr_conventions by uuid (it ignores the name).
.zarr_proj <- "f17cb550-5864-4468-aeb7-f3180cfb622f"
.zarr_spatial <- "689b58e2-cf7b-45e0-9fff-9cfc0883d6b4"

# The arrays of a Zarr store, as gdal_zarr_arrays() rows, from its
# consolidated metadata: a v3 store's in its root's zarr.json, one
# document, or a v2 store's .zmetadata, which GDAL lists
# (.zarr_gdal_listing()); NULL for a store without it. A v3 store's
# declarations are read as GDAL 3.13 reads them: from the array's
# attributes, else its parent group's, registered by uuid in the
# zarr_conventions of the first of those that has any; a CRS from
# proj:code, proj:wkt2 or proj:projjson, and an affine, north-up
# spatial:transform over the array's own shape along spatial:dimensions
# (GDAL ignores spatial:shape). GDAL places the arrays they do not. A CRS
# PROJ cannot resolve aborts, as do spatial:dimensions an array of two or
# more dimensions lacks once spatial is registered, declared or not:
# GDAL 3.13 crashes on opening any array of such a store.
.zarr_listing <- function(root, call) {
  store <- sub('^ZARR:"(.*)"$', "\\1", root)
  doc <- .gdal_read_json(.glue("{store}/zarr.json"))
  md <- doc$consolidated_metadata$metadata
  if (is.null(md)) {
    v2 <- is.null(doc) &&
      isTRUE(.gdal_quiet_remote(
        gdalraster::vsi_stat(.glue("{store}/.zmetadata")),
        zarr = TRUE
      ))
    return(if (v2) .zarr_gdal_listing(root, call))
  }
  is_arr <- vapply(
    md,
    function(m) identical(m$node_type, "array") && length(m$shape) >= 2L,
    NA
  )
  keys <- sort(names(md)[is_arr], method = "radix")
  out <- .zarr_rows(store, paste0("/", keys))
  for (i in seq_along(keys)) {
    m <- md[[keys[[i]]]]
    up <- if (grepl("/", keys[[i]])) md[[dirname(keys[[i]])]] else doc
    nodes <- list(m$attributes, up$attributes)
    # 1 for the array, 2 for its group: the first that has any of `keys`
    at <- function(keys) {
      match(TRUE, vapply(nodes, function(n) any(keys %in% names(n)), NA))
    }
    w <- c(
      at("zarr_conventions"),
      at(c("proj:code", "proj:wkt2", "proj:projjson")),
      at("spatial:dimensions")
    )
    reg <- nodes[[w[[1L]]]]$zarr_conventions
    ids <- unlist(lapply(reg, function(r) if (is.list(r)) r$uuid))
    pj <- nodes[[w[[2L]]]]
    sp <- nodes[[w[[3L]]]]
    json <- pj[["proj:projjson"]]
    crs <- pj[["proj:code"]] %||%
      pj[["proj:wkt2"]] %||%
      if (is.list(json)) yyjsonr::write_json_str(json, auto_unbox = TRUE)
    tr <- sp[["spatial:transform"]]
    dims <- utils::tail(sp[["spatial:dimensions"]], 2L)
    a <- out$array[[i]]
    where <- .url_scrub(store)
    abort <- function(bad) {
      cli::cli_abort(
        paste0("{.val {a}} of {.path {where}} declares ", bad, "."),
        class = c("garry_source_error", "garry_error"),
        call = call
      )
    }
    if (.zarr_spatial %in% ids && !all(dims %in% m$dimension_names)) {
      abort(
        "{.code spatial:dimensions} it lacks ({.val {dims}}), on which GDAL 3.13 crashes"
      )
    }
    if (
      !all(c(.zarr_proj, .zarr_spatial) %in% ids) ||
        !rlang::is_string(crs) ||
        !(is.numeric(tr) && length(tr) == 6L && all(is.finite(tr))) ||
        tr[[2L]] != 0 ||
        tr[[4L]] != 0 ||
        !(sp[["spatial:transform_type"]] %||% "affine") %in% "affine" ||
        length(dims) != 2L
    ) {
      next
    }
    wkt <- tryCatch(
      .gdal_quiet_errors(gdalraster::srs_to_wkt(crs)),
      error = function(e) ""
    )
    if (!nzchar(wkt)) {
      abort("a CRS that PROJ cannot resolve: {.val {crs}}")
    }
    hw <- m$shape[match(dims, m$dimension_names)]
    xs <- tr[[3L]] + c(0, hw[[2L]]) * tr[[1L]]
    ys <- tr[[6L]] + c(0, hw[[1L]]) * tr[[5L]]
    via <- grepl("/", keys[[i]]) && 2L %in% w
    out[i, c("crs", "xmin", "ymin", "xmax", "ymax", "declared", "via_group")] <-
      list(crs, min(xs), min(ys), max(xs), max(ys), TRUE, via)
  }
  out
}

# The connection strings that read the arrays `rows` (gdal_zarr_arrays()
# rows) of the store at `root` where GDAL 3.13 places them. From an
# array's group, GDAL takes up the group's part in its declarations only
# when the group's own zarr.json consolidates the array; otherwise only
# from the store's root, where it looks for the coordinate arrays of every
# array in the store. The root's entry for a group is the same either way
# (empty, for OlmoEarth as for zarr-python), so the group's zarr.json is
# read, into the /vsicurl/ cache that GDAL's open of the group then reads.
.zarr_placed_paths <- function(rows, root) {
  store <- sub('^ZARR:"(.*)"$', "\\1", root)
  for (i in which(rows$via_group)) {
    a <- rows$array[[i]]
    doc <- .gdal_read_json(.glue("{store}{dirname(a)}/zarr.json"))
    if (!basename(a) %in% names(doc$consolidated_metadata$metadata)) {
      rows$path[[i]] <- .glue('ZARR:"{store}":{a}')
    }
  }
  rows$path
}

# gdal_zarr_arrays() rows for the arrays at paths `a` of `store`, read
# from their groups (ZARR:"<store>/<group>":/<name>) and not yet placed.
.zarr_rows <- function(store, a) {
  grp <- sub("/[^/]*$", "", a)
  na <- rep(NA_real_, length(a))
  no <- logical(length(a))
  data.frame(
    path = .glue('ZARR:"{store}{grp}":{substring(a, nchar(grp) + 1L)}'),
    array = a,
    name = basename(a),
    crs = as.character(na),
    xmin = na,
    ymin = na,
    xmax = na,
    ymax = na,
    declared = no,
    via_group = no
  )
}

# The arrays of a Zarr v2 store, as GDAL lists them (gdalmdiminfo) from its
# .zmetadata.
.zarr_gdal_listing <- function(root, call) {
  info <- tryCatch(
    .gdal_with_retry(
      function() {
        .gdal_quiet_remote(
          gdalraster::mdim_info(root, pretty = FALSE, cout = FALSE),
          zarr = TRUE
        )
      },
      what = "listing a Zarr store's arrays",
      src = root
    ),
    garry_read_error = function(e) {
      where <- .url_scrub(root)
      cli::cli_abort(
        c(
          "GDAL could not list the arrays of {.path {where}} from its {.file .zmetadata}.",
          "i" = "Give the arrays as connection strings, such as {.code ZARR:\"<store>\":/<group>/<array>}."
        ),
        class = c("garry_read_error", "garry_error"),
        call = call,
        parent = e
      )
    }
  )
  # paths from the names groups and arrays are keyed by: GDAL before 3.13
  # gives no full_name
  walk <- function(g, at = "") {
    a <- Filter(function(m) length(m$dimensions) >= 2L, g$arrays)
    c(
      paste0(at, "/", names(a), recycle0 = TRUE),
      unlist(
        lapply(names(g$groups), function(k) {
          walk(g$groups[[k]], paste0(at, "/", k))
        }),
        use.names = FALSE
      )
    )
  }
  a <- sort(walk(.json_parse(info, root)), method = "radix")
  .zarr_rows(sub('^ZARR:"(.*)"$', "\\1", root), a)
}

# Nested lists from the JSON text `txt` of `path`. yyjsonr: gdalraster
# imports it, so it adds no install.
.json_parse <- function(txt, path) {
  opts <- yyjsonr::opts_read_json(
    obj_of_arrs_to_df = FALSE,
    arr_of_objs_to_df = FALSE,
    int64 = "double"
  )
  tryCatch(
    yyjsonr::read_json_str(txt, opts = opts),
    error = function(e) {
      where <- .url_scrub(path)
      cli::cli_abort(
        "{.path {where}} is not valid JSON.",
        class = c("garry_read_error", "garry_error"),
        parent = e
      )
    }
  )
}

# A JSON document at `path`, read through GDAL's virtual file system so
# that GDAL's HTTP config, credentials and /vsicurl/ cache apply to it as
# to a read, as nested lists; NULL when there is no such file. Over HTTP
# that is a HEAD and one GET: read by its size, as ingesting it would, in
# ranges that double from 32 KB (five for OlmoEarth's 490 KB).
.gdal_read_json <- function(path) {
  txt <- .gdal_quiet_remote(
    {
      size <- as.numeric(gdalraster::vsi_stat(path, "size"))
      if (size >= 0) {
        .gdal_with_retry(
          function() {
            f <- methods::new(gdalraster::VSIFile, path)
            on.exit(f$close())
            rawToChar(f$read(size))
          },
          what = "reading a Zarr store's metadata",
          src = path
        )
      }
    },
    zarr = TRUE
  )
  if (!is.null(txt)) .json_parse(txt, path)
}

# Where GDAL places the dataset at `path`: `crs`, "" when it has none, and
# `extent` (xmin, ymin, xmax, ymax in `crs`), NA without a CRS and a
# north-up geotransform.
.gdal_georef <- function(path) {
  ds <- .gdal_probe(path)
  gt <- .gdal_unplaced_quiet(ds$getGeoTransform())
  crs <- .gdal_unplaced_quiet(ds$getProjection())
  if (
    !nzchar(crs) ||
      identical(as.numeric(gt), c(0, 1, 0, 0, 0, 1)) ||
      gt[[3L]] != 0 ||
      gt[[5L]] != 0
  ) {
    return(list(crs = "", extent = rep(NA_real_, 4L)))
  }
  list(
    crs = crs,
    extent = .gdal_extent(gt, ds$getRasterXSize(), ds$getRasterYSize())
  )
}

# xmin, ymin, xmax, ymax of an `nx` x `ny` raster on geotransform `gt`.
.gdal_extent <- function(gt, nx, ny) {
  xs <- gt[[1L]] + c(0, nx) * gt[[2L]]
  ys <- gt[[4L]] + c(0, ny) * gt[[6L]]
  c(min(xs), min(ys), max(xs), max(ys))
}

# Evaluate `code` without gdalraster's notes of a missing CRS or
# geotransform (a message and a warning): asked of a Zarr array, they
# mean GDAL does not place it, which the caller reports.
.gdal_unplaced_quiet <- function(code) {
  quiet <- function(cnd) {
    absent <- "failed to get (projection ref|geotransform, default returned)"
    if (grepl(absent, cli::ansi_strip(conditionMessage(cnd)))) {
      tryInvokeRestart("muffleWarning")
      tryInvokeRestart("muffleMessage")
    }
  }
  withCallingHandlers(code, warning = quiet, message = quiet)
}

# Check that GDAL places each array a store declares (`arrays`, the
# gdal_zarr_arrays() rows being read) where the store says: `probes`, their
# .source_probes() in the same order, must give the same CRS and an extent
# within a thousandth of a pixel of the declared one. An error names the
# connection string only where GDAL gave a CRS through it.
.zarr_check_placed <- function(arrays, probes, call = rlang::caller_env()) {
  for (i in which(arrays$declared)) {
    p <- probes[[i]]
    a <- arrays[i, ]
    want <- unlist(a[c("xmin", "ymin", "xmax", "ymax")], use.names = FALSE)
    got <- .gdal_extent(p$gt, p$nx, p$ny)
    tol <- 1e-3 * abs(p$gt[c(2L, 6L, 2L, 6L)])
    if (
      nzchar(p$srs) && crs_equal(p$srs, a$crs) && all(abs(got - want) <= tol)
    ) {
      next
    }
    said <- .glue("{.crs_label(a$crs)} over {.extent_txt(want)}")
    path <- .url_scrub(a$path)
    gdal <- if (!nzchar(p$srs)) {
      "no CRS"
    } else if (identical(as.numeric(p$gt), c(0, 1, 0, 0, 0, 1))) {
      .glue("{.crs_label(p$srs)} and no geotransform, opening {path}")
    } else {
      .glue("{.crs_label(p$srs)} over {.extent_txt(got)}, opening {path}")
    }
    cli::cli_abort(
      c(
        "GDAL does not place {.val {a$array}} where its store declares it.",
        "*" = "The store declares {said} (xmin, ymin, xmax, ymax).",
        "*" = "GDAL gives {gdal}.",
        "i" = if (gdal_version_num() < 3130000L) {
          "GDAL places Zarr arrays by these declarations from 3.13 on; garry runs {gdal_version_str()}."
        },
        "i" = "garry reads a store's arrays only where GDAL and the store agree they lie."
      ),
      class = c("garry_source_error", "garry_error"),
      call = call
    )
  }
  invisible(NULL)
}

.extent_txt <- function(e) {
  paste(format(e, scientific = FALSE, trim = TRUE), collapse = ", ")
}

# Does `grid` overlap the extent `e` (xmin, ymin, xmax, ymax in `crs`)? The
# grid's bounds go into `crs`, not the other way: the arrays of a UTM-zone
# store span pole to pole, and the bounds of such an extent in the grid's
# CRS cover nearly all of it (a grid at Jasper met 30 of OlmoEarth's 60
# zones that way, against the 3 whose extents hold it). In a geographic
# `crs` longitudes wrap: bounds across the antimeridian (xmax < xmin) run
# on past 180, and an extent meets them shifted by a turn either way too
# (one given from 0 to 360, say). A grid with no finite image in `crs`,
# such as the far side of a projection's globe, meets nothing there.
.gdal_grid_meets <- function(grid, e, crs) {
  b <- tryCatch(
    gdalraster::transform_bounds(grid@extent, grid@crs, crs, densify_pts = 21L),
    error = function(err) NULL
  )
  if (!length(b) || !all(is.finite(b))) {
    return(FALSE)
  }
  turn <- 0
  if (gdalraster::srs_is_geographic(crs)) {
    turn <- c(-360, 0, 360)
    if (b[[3L]] < b[[1L]]) b[[3L]] <- b[[3L]] + 360
  }
  b[[2L]] < e[[4L]] &&
    e[[2L]] < b[[4L]] &&
    any(b[[1L]] < e[[3L]] + turn & e[[1L]] + turn < b[[3L]])
}

# Does opening `path` reach the network? A GTI index is a local file, but
# opening it opens its first tile to infer band count, type and nodata,
# so it is remote when its tiles are (read from the index sidecar; an
# index without one counts as local).
.gdal_opens_remote <- function(path) {
  if (.gdal_is_remote(path)) {
    return(TRUE)
  }
  if (!startsWith(path, "GTI:")) {
    return(FALSE)
  }
  any(.gdal_is_remote(.gti_meta(path)$entries$location))
}

# The sidecar gti_index_create() wrote beside a GTI index, NULL for an
# index with none. Remembered until the file changes, as a read daemon
# opens one index per slice and a route choice asks once per source. A
# few are kept: a plan reads a few indexes, and a table holds every item.
.gti_meta_max <- 16L
.gti_meta <- function(path) {
  f <- paste0(sub("^GTI:", "", path), ".meta.rds")
  if (!file.exists(f)) {
    return(NULL)
  }
  stamp <- .gdal_local_stamp(f)
  memo <- .gdal_cache$gti_meta
  hit <- memo[[f]]
  if (!is.null(hit) && identical(hit$stamp, stamp)) {
    return(hit$meta)
  }
  if (length(memo) >= .gti_meta_max) {
    rm(list = ls(memo, all.names = TRUE), envir = memo)
  }
  meta <- readRDS(f)
  memo[[f]] <- list(stamp = stamp, meta = meta)
  meta
}

# Scope the remote-open hygiene config around a block, for garry's OWN
# host-side opens of REMOTE sources. Two savings, both measured on a
# 64-band AEF COG (2026-08-12): EMPTY_DIR suppresses the sidecar-probe
# storm (~25-30 sequential 404 round-trips: .IMD/.RPB/.PVL/_rpc.txt/
# .msk/.vat.dbf and case variants -- ~8 s at typical RTT, paid at the
# warp seam and the metadata probe), and the 4 MB ingest collapses the
# serial 16 KB IFD walk of a many-band header into one request
# (probe 7.5 s -> 1.0 s; first warp 8.5 s -> 0.01 s). Scoped, not
# global: the host's OWN config stays untouched outside garry calls,
# so user-level local reads keep sidecar semantics (the reason
# garry_daemons() never configures the host). Daemons already run
# EMPTY_DIR globally (garry_gdal_config); re-scoping there is a no-op.
#
# A Zarr store also scopes the vsicurl allowlist: the Zarr driver probes
# PAM sidecars (.aux.xml, .aux, .ovr) by name whatever EMPTY_DIR says,
# seven serial 404s (~5 s) per open measured on OlmoEarth 2026-10-22.
# Admitting only Zarr's own keys (.zarr_allowed_ext) refuses them.
#
# A read daemon opens every file it reads, and 4 MB can outweigh the
# window it came for, so a daemon ingests what the run's files need
# (`.garry_open_bytes`, shipped by .daemon_policy()). The host ingests 4 MB
# until it has opened a remote TIFF, then what the headers it has seen need
# (.gdal_host_open_bytes()): a daily series opens one file a day, and ten
# MUR SST days took 19 s at 4 MB each against 8 s at their 53 KB headers. A
# Zarr open keeps 4 MB: its metadata is no TIFF header, and a daemon opens a
# store once.
.gdal_quiet_remote <- function(code, zarr = FALSE) {
  prev_rd <- .gdal_config_prev("GDAL_DISABLE_READDIR_ON_OPEN")
  prev_ib <- .gdal_config_prev("GDAL_INGESTED_BYTES_AT_OPEN")
  prev_ext <- .gdal_config_prev("CPL_VSIL_CURL_ALLOWED_EXTENSIONS")
  allowlist <- gdalraster::get_config_option("CPL_VSIL_CURL_ALLOWED_EXTENSIONS")
  gdalraster::set_config_option("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")
  gdalraster::set_config_option(
    "GDAL_INGESTED_BYTES_AT_OPEN",
    if (zarr) .gdal_open_bytes_most else getOption(".garry_open_bytes", .gdal_host_open_bytes())
  )
  if (zarr && !nzchar(allowlist)) {
    gdalraster::set_config_option(
      "CPL_VSIL_CURL_ALLOWED_EXTENSIONS",
      paste(.zarr_allowed_ext, collapse = ",")
    )
  }
  on.exit(
    {
      gdalraster::set_config_option("GDAL_DISABLE_READDIR_ON_OPEN", prev_rd)
      gdalraster::set_config_option("GDAL_INGESTED_BYTES_AT_OPEN", prev_ib)
      gdalraster::set_config_option("CPL_VSIL_CURL_ALLOWED_EXTENSIONS", prev_ext)
    },
    add = TRUE
  )
  force(code)
}

.gdal_open_bytes_most <- "4194304"
.gdal_open_bytes_least <- "32768" # one range grabs a COG's header

# Read a warped VRT (`ra$warped`) by its blocks. Past a block GDAL warps the
# request instead, so at its default tolerance the chunks would choose which
# source pixels a cell takes: 93 % of a Landsat band's cells moved between
# two read layouts, p99 246 DN from exact against 17 by blocks, at the same
# speed. Blocks hold the rows of the warp to 512 px whatever is read.
#
# Over the network each block's warp is a RasterIO of its own: one round trip
# for the source tiles it is first to touch, in ranges fetched together. One
# day of MUR SST onto a 1000 x 1000 polar grid took 36 requests in 7 such
# batches by blocks, against 5 in one for a RasterIO of the window. So where
# .gdal_warp_prefetch_plan() finds it pays, the window's blocks are first warped
# whole, in strips, and the values dropped: the source tiles arrive in a batch
# a strip and stay in the block cache, where the block reads that give the cells
# find them. The cells are the blocks' as before.
.gdal_read_warped <- function(ra, code, win = NULL) {
  if (!isTRUE(ra$warped)) {
    return(code)
  }
  key <- "GDAL_VRT_WARP_USE_DATASET_RASTERIO"
  prev <- .gdal_config_prev(key)
  on.exit(gdalraster::set_config_option(key, prev), add = TRUE)
  if (!is.null(ra$prefetch) && !is.null(win)) {
    ds <- .gdal_handle(ra$path, ra$open_options)
    plan <- .gdal_warp_prefetch_plan(ds, ra$prefetch, win)
    if (!is.null(plan)) {
      # GTiff fetches a read's tiles as ranges together up to this many
      # compressed bytes, then one tile at a time: 10 MB by default, under a
      # strip of large tiles (nine 2.5 MB DEM tiles went in eight requests)
      raw <- "GDAL_MAX_RAW_BLOCK_CACHE_SIZE"
      prev_raw <- .gdal_config_prev(raw)
      on.exit(gdalraster::set_config_option(raw, prev_raw), add = TRUE)
      gdalraster::set_config_option(raw, format(plan$raw_bytes, scientific = FALSE))
      gdalraster::set_config_option(key, "YES")
      for (st in plan$strips) {
        ds$read(1L, st[[1L]], st[[2L]], st[[3L]], st[[4L]], st[[3L]], st[[4L]])
      }
    }
  }
  gdalraster::set_config_option(key, "NO")
  force(code)
}

# Pixels of one prefetch strip: its dropped values (8 bytes each) and its
# warp's buffers stay well inside the warper's 64 MB, which would otherwise
# split the strip into reads of its own.
.warp_prefetch_strip_px <- 2^22
# The round trip a prefetch saves is priced at 20 ms, about an object store's
# first byte in region, and the extra warp at 30 ns a pixel, as measured for a
# bilinear warp on one core (0.08 s for a 2.6 Mpx DEM window).
.warp_prefetch_rtt_s <- 0.02
.warp_prefetch_px_s <- 3e-8

# How to prefetch window `win` of warped VRT `ds` (.gdal_read_warped()):
# list(strips, raw_bytes), strips as c(x_off, y_off, x_size, y_size), or NULL
# for none. The window grows to whole VRT blocks, the ones its read warps, and
# splits into strips of whole block rows. GDAL warps a request whole only for a
# one-band VRT and only past one block column and one block row, so nothing
# else gains. A strip any of whose sampled points PROJ cannot transform, or that
# misses the source, is left to its blocks: a whole warp of it may find no
# source window and fail where its blocks read nodata. Under a GTiff thread
# pool a request for the whole source skips the block cache, so such a strip
# declines the window.
#
# Then it must pay. By blocks the window takes a round trip for each block
# that first touches some tile (.gdal_warp_block_batches()); prefetched, one a
# strip. The round trips saved must outweigh a second warp of the strips'
# pixels, and the window's tiles must fit half the block cache, or the prefetch
# evicts its own first tiles before the blocks reach them. MUR SST onto a polar
# grid saves about 6 round trips a megapixel; a Copernicus DEM tile onto UTM 5 over
# 2.6 Mpx in nine tiles of 1024 x 1024, which a strip fetches in one batch only
# above GTiff's default range cap (`raw_bytes`).
.gdal_warp_prefetch_plan <- function(ds, src, win) {
  if (ds$getRasterCount() != 1L) {
    return(NULL)
  }
  bs <- ds$getBlockSize(1L)
  nx <- ds$getRasterXSize()
  ny <- ds$getRasterYSize()
  x0 <- floor(win$x_off / bs[[1L]]) * bs[[1L]]
  y0 <- floor(win$y_off / bs[[2L]]) * bs[[2L]]
  x1 <- min(nx, ceiling((win$x_off + win$x_size) / bs[[1L]]) * bs[[1L]])
  y1 <- min(ny, ceiling((win$y_off + win$y_size) / bs[[2L]]) * bs[[2L]])
  if (x1 - x0 <= bs[[1L]] || y1 - y0 <= bs[[2L]]) {
    return(NULL)
  }
  rows <- bs[[2L]] * max(1, floor(.warp_prefetch_strip_px / ((x1 - x0) * bs[[2L]])))
  tops <- seq(y0, y1 - 1, by = rows)
  strips <- lapply(tops, function(y) c(x0, y, x1 - x0, min(rows, y1 - y)))
  threaded <- !src$threads %in% c("", "1") ||
    !gdalraster::get_config_option("GDAL_NUM_THREADS") %in% c("", "1")
  keep <- logical(length(strips))
  for (k in seq_along(strips)) {
    w <- .gdal_warp_src_window(ds, src, strips[[k]], strict = TRUE)
    if (!is.null(w) && threaded && all(w == c(0, 0, src$dims - 1))) {
      return(NULL)
    }
    keep[[k]] <- !is.null(w)
  }
  strips <- strips[keep]
  if (!length(strips)) {
    return(NULL)
  }
  b <- .gdal_warp_block_batches(ds, src, strips, bs)
  px <- sum(vapply(strips, function(st) st[[3L]] * st[[4L]], numeric(1)))
  tile_bytes <- prod(src$tile) * src$bytes
  half <- as.numeric(gdalraster::get_cache_max("bytes")) / 2
  saved <- b[["batches"]] - length(strips)
  if (
    b[["tiles"]] == 0 ||
      b[["tiles"]] * tile_bytes > half ||
      saved * .warp_prefetch_rtt_s <= px * .warp_prefetch_px_s
  ) {
    return(NULL)
  }
  list(strips = strips, raw_bytes = max(10 * 2^20, b[["strip_tiles"]] * tile_bytes))
}

# The source pixels c(c0, r0, c1, r1) (inclusive, clipped to the source, rows
# north first) under window `env` c(x_off, y_off, x_size, y_size) of warped VRT
# `ds`, padded as the warper pads for its kernel: the kernel's radius in source
# pixels, wider where the warp shrinks the source. NULL where the box misses the
# source or PROJ cannot bound it; `strict` also where any of the window's edge
# and interior sample points fails to transform, as for a window that crosses
# the limb of an orthographic or geostationary disk.
.gdal_warp_src_window <- function(ds, src, env, strict = FALSE) {
  gt <- ds$getGeoTransform()
  xs <- gt[[1L]] + (env[[1L]] + c(0, env[[3L]])) * gt[[2L]]
  ys <- gt[[4L]] + (env[[2L]] + c(0, env[[4L]])) * gt[[6L]]
  if (strict) {
    gx <- seq(xs[[1L]], xs[[2L]], length.out = 21L)
    gy <- seq(ys[[1L]], ys[[2L]], length.out = 21L)
    inner <- expand.grid(x = gx[c(1, 6, 11, 16, 21)], y = gy[c(1, 6, 11, 16, 21)])
    pts <- rbind(
      cbind(gx, ys[[1L]]), cbind(gx, ys[[2L]]),
      cbind(xs[[1L]], gy), cbind(xs[[2L]], gy),
      as.matrix(inner)
    )
    # failed points come back NA, with an R warning and a GDAL error each
    out <- suppressWarnings(.gdal_quiet_errors(gdalraster::transform_xy(pts, ds$getProjection(), src$crs)))
    if (anyNA(out)) {
      return(NULL)
    }
  }
  ext <- c(min(xs), min(ys), max(xs), max(ys))
  # PROJ warns and gives NA for edges it cannot transform
  b <- suppressWarnings(
    gdalraster::transform_bounds(ext, ds$getProjection(), src$crs, densify_pts = 21L)
  )
  if (!all(is.finite(b)) || b[[3L]] < b[[1L]]) {
    return(NULL)
  }
  sg <- src$transform
  cols <- sort(c((b[[1L]] - sg[[1L]]) / sg[[2L]], (b[[3L]] - sg[[1L]]) / sg[[2L]]))
  rows <- sort(c((b[[4L]] - sg[[4L]]) / sg[[6L]], (b[[2L]] - sg[[4L]]) / sg[[6L]]))
  pad <- ceiling(src$radius * pmax(1, c(diff(cols) / env[[3L]], diff(rows) / env[[4L]]))) + 1
  w <- c(
    max(0, floor(cols[[1L]]) - pad[[1L]]),
    max(0, floor(rows[[1L]]) - pad[[2L]]),
    min(src$dims[[1L]] - 1, ceiling(cols[[2L]]) + pad[[1L]]),
    min(src$dims[[2L]] - 1, ceiling(rows[[2L]]) + pad[[2L]])
  )
  if (w[[3L]] < w[[1L]] || w[[4L]] < w[[2L]]) {
    return(NULL)
  }
  w
}

# What the block reads of `strips` fetch, block by block in GDAL's order: a
# block that is first to touch some source tile costs a round trip, its new
# tiles going together in that read's ranges. Gives c(batches, tiles,
# strip_tiles): those blocks, the tiles under the strips, and the most under
# one strip. Tile rows count from the file's first row, the south edge of a
# south-up file. Footprints are boxes, so a rotated block grazes tiles it does
# not read: one day of MUR SST onto a 1000 x 1000 polar grid models as 14
# batches over 60 tiles, where 7 were measured.
.gdal_warp_block_batches <- function(ds, src, strips, bs) {
  tile <- src$tile
  seen <- new.env(parent = emptyenv())
  batches <- 0
  most <- 0
  for (st in strips) {
    before <- length(seen)
    for (yb in seq(st[[2L]], st[[2L]] + st[[4L]] - 1, by = bs[[2L]])) {
      for (xb in seq(st[[1L]], st[[1L]] + st[[3L]] - 1, by = bs[[1L]])) {
        blk <- c(xb, yb, min(bs[[1L]], st[[1L]] + st[[3L]] - xb), min(bs[[2L]], st[[2L]] + st[[4L]] - yb))
        w <- .gdal_warp_src_window(ds, src, blk)
        if (is.null(w)) {
          next
        }
        r <- c(w[[2L]], w[[4L]])
        if (src$south_up) {
          r <- rev(src$dims[[2L]] - 1 - r)
        }
        key <- as.vector(outer(
          seq(w[[1L]] %/% tile[[1L]], w[[3L]] %/% tile[[1L]]),
          seq(r[[1L]] %/% tile[[2L]], r[[2L]] %/% tile[[2L]]),
          paste
        ))
        new <- key[!vapply(key, exists, NA, envir = seen, inherits = FALSE)]
        if (length(new)) {
          batches <- batches + 1
          for (k in new) {
            assign(k, TRUE, envir = seen)
          }
        }
      }
    }
    most <- max(most, length(seen) - before)
  }
  c(batches = batches, tiles = length(seen), strip_tiles = most)
}

# What a warped VRT of `path` needs to judge its prefetches
# (.gdal_warp_prefetch_plan()), or NULL where reads stay on the machine, which
# has no round trips to save. A remote file prefetches, and a local VRT of
# remote files (classic VRTs of remote COGs). A GTI mosaic does not: its
# sources warp one by one inside it. `vrt` is the warped VRT, whose source may
# be an overview of the file (.gdal_vrt_overview_level()).
.gdal_warp_prefetch_src <- function(path, src_grid, stored, block, open_options, resampling, vrt = NULL) {
  remote <- .gdal_is_remote(path) ||
    (grepl("\\.vrt$", path, ignore.case = TRUE) && .gdal_reads_remote(path))
  if (!remote) {
    return(NULL)
  }
  .gdal_source_desc(
    path, src_grid, stored, block, open_options, resampling,
    level = .gdal_vrt_overview_level(vrt)
  )
}

# A source file as its reads see it: its garry grid (CRS, north-up
# geotransform and size, onto which windows map), its tiles, sample bytes, row
# order and GTiff thread pool, and the reach of `resampling`'s kernel. Nothing
# is opened but a local VRT: the source's opener recorded its type and row
# order (`stored`) and its tiles (`block`), and reopening ten remote files on
# the host to ask again cost a header fetch each. A VRT's reads pass to its
# files, whose tiles its first SourceProperties gives, else its own blocks
# stand in. At overview `level` (0 the first) the grid is that overview's as
# GDAL's COG driver lays it out: each level halves the last, rounding down, in
# the base tiles. Other builders round up, a pixel off at most: this judges a
# prefetch, and plan_reads() opens the overview for its exact size.
# Shared by the warp prefetch and plan_reads().
.gdal_source_desc <- function(path, src_grid, stored, block, open_options, resampling, level = NA) {
  if (grepl("\\.vrt$", path, ignore.case = TRUE) && !.gdal_is_remote(path)) {
    xml <- readLines(path, warn = FALSE)
    props <- regmatches(xml, regexpr('<SourceProperties[^>]*BlockXSize="[0-9]+"[^>]*BlockYSize="[0-9]+"', xml))
    if (length(props)) {
      block <- as.numeric(c(
        sub('.*BlockXSize="([0-9]+)".*', "\\1", props[[1L]]),
        sub('.*BlockYSize="([0-9]+)".*', "\\1", props[[1L]])
      ))
    }
  }
  pool <- grep("^NUM_THREADS=", open_options, ignore.case = TRUE, value = TRUE)
  dims <- as.numeric(src_grid@dims[c("x", "y")])
  gt <- src_grid@transform
  if (!is.na(level)) {
    ov <- dims
    for (k in seq_len(level + 1L)) {
      ov <- pmax(1, floor(ov / 2))
    }
    gt[c(2L, 6L)] <- gt[c(2L, 6L)] * dims / ov
    dims <- ov
  }
  list(
    crs = src_grid@crs,
    transform = gt,
    dims = dims,
    level = level,
    tile = if (length(block) == 2L) as.numeric(block) else c(256, 256),
    bytes = if (length(stored$dtype)) .dtype_width(stored$dtype) / 8 else 8,
    south_up = isTRUE(stored$south_up),
    threads = if (length(pool)) sub("^NUM_THREADS=", "", pool[[1L]], ignore.case = TRUE) else "",
    radius = .warp_kernel_radius[[resampling]] %||% 3
  )
}

# The overview level (0 the first) that warped VRT `vrt` reads its source at,
# or NA for full resolution. gdalwarp picks one for a coarse target (its
# `-ovr AUTO`) and records it as the source's OVERVIEW_LEVEL open option: a
# 4096 px COG warped onto 512 px reads level 2, an eighth of its pixels a side.
.gdal_vrt_overview_level <- function(vrt) {
  if (is.null(vrt) || !file.exists(vrt)) {
    return(NA_integer_)
  }
  xml <- readLines(vrt, warn = FALSE)
  m <- regmatches(xml, regexpr('key="OVERVIEW_LEVEL">[0-9]+', xml))
  if (length(m)) as.integer(sub(".*>", "", m[[1L]])) else NA_integer_
}

# The file under pixel (px, py) of band `band` of a VRT, by GDAL's
# LocationInfo, or NA where none lies there. No source is opened.
gdal_vrt_file_at <- function(path, band, px, py) {
  ds <- .gdal_handle(path)
  info <- ds$getMetadataItem(band, paste0("Pixel_", px, "_", py), "LocationInfo")
  file <- regmatches(info, regexpr("(?<=<File>)[^<]+(?=</File>)", info, perl = TRUE))
  if (length(file)) file[[1L]] else NA_character_
}

# Byte offset and length of tiles (tx, ty) of band `band` of a GTiff, from its
# TIFF metadata; 0 and 0 for a tile the file leaves empty (sparse), NA for a
# file that is no TIFF. Opens the file, a remote one included, with
# `open_options` (an OVERVIEW_LEVEL gives that overview's tiles).
gdal_tile_bytes <- function(path, band, tx, ty, open_options = character(0)) {
  ds <- .gdal_probe(path, open_options)
  item <- function(what) {
    as.numeric(vapply(
      paste0(what, "_", tx, "_", ty),
      function(k) {
        v <- ds$getMetadataItem(band, k, "TIFF")
        if (nzchar(v)) v else NA_character_
      },
      character(1),
      USE.NAMES = FALSE
    ))
  }
  if (!identical(ds$getDriverShortName(), "GTiff")) {
    return(list(offset = rep(NA_real_, length(tx)), length = rep(NA_real_, length(tx))))
  }
  list(offset = item("BLOCK_OFFSET"), length = item("BLOCK_SIZE"))
}

# The overview (0 the first) a RasterIO decimating `factor` times reads, as
# GDAL picks it: the coarsest whose factor is at most the read's, with a fifth
# more leeway for nearest neighbour (GDAL_OVERVIEW_OVERSAMPLING_THRESHOLD
# overrides it). NA for full resolution. A 4096 px COG read by 2, 4, 6, 8 and
# 16 took levels 0, 1, 1, 2 and 2. Opens each overview of the file.
.gdal_rasterio_overview <- function(path, open_options, factor, resampling) {
  if (factor < 2) {
    return(NA_integer_)
  }
  n <- .gdal_probe(path, open_options)$getOverviewCount(1L)
  set <- gdalraster::get_config_option("GDAL_OVERVIEW_OVERSAMPLING_THRESHOLD")
  thr <- if (nzchar(set)) as.numeric(set) else if (resampling %in% c("near", "nearest")) 1.2 else 1
  base <- .gdal_probe(path, open_options)$getRasterXSize()
  best <- NA_integer_
  for (k in seq_len(n) - 1L) {
    f <- base / .gdal_probe(path, c(open_options, paste0("OVERVIEW_LEVEL=", k, " only")))$getRasterXSize()
    if (f <= factor * thr) {
      best <- k
    }
  }
  best
}

# `desc` (.gdal_source_desc()) at overview `level` of `path`, as the file holds
# it: its size, north-up geotransform and tiles. A local VRT keeps the COG
# layout .gdal_source_desc() assumes.
.gdal_overview_desc <- function(desc, path, open_options, level) {
  if (grepl("\\.vrt$", path, ignore.case = TRUE) && !.gdal_is_remote(path)) {
    return(desc)
  }
  ov <- .gdal_probe(path, c(open_options, paste0("OVERVIEW_LEVEL=", level, " only")))
  gt <- ov$getGeoTransform()
  ny <- ov$getRasterYSize()
  if (gt[[6L]] > 0) {
    gt <- c(gt[[1L]], gt[[2L]], 0, gt[[4L]] + ny * gt[[6L]], 0, -gt[[6L]])
  }
  desc$transform <- gt
  desc$dims <- c(ov$getRasterXSize(), ny)
  desc$tile <- as.numeric(ov$getBlockSize(1L))
  desc$level <- level
  desc
}

# Source pixels a resampling's kernel reaches either side at scale 1, as the
# warper pads its source windows (GWKGetFilterRadius()).
.warp_kernel_radius <- list(
  near = 1, nearest = 1, bilinear = 1, cubic = 2, cubicspline = 2,
  lanczos = 3, average = 1, rms = 1, mode = 1, min = 1, max = 1, med = 1,
  q1 = 1, q3 = 1, sum = 1
)

# A TIFF's tile offsets and sizes in bytes: 16 a tile a band in a BigTIFF,
# a third more for its overviews. They sit in the header, and a remote
# open that stops short of them walks them 16 KB at a time.
.gtiff_header_bytes <- function(ds) {
  block <- ds$getBlockSize(1L)
  tiles <- ceiling(ds$getRasterXSize() / block[[1L]]) *
    ceiling(ds$getRasterYSize() / block[[2L]])
  tiles * ds$getRasterCount() * 16 * 4 / 3
}

# Remember the largest TIFF header this process has opened remotely, which
# the run's read daemons will ingest. Only the host's memory is shipped,
# and it outlives a run: a later plan over small headers overfetches.
.gdal_note_header <- function(ds, path) {
  if (.gdal_is_remote(path) && identical(ds$getDriverShortName(), "GTiff")) {
    .gdal_cache$header_bytes <- max(.gdal_cache$header_bytes, .gtiff_header_bytes(ds))
  }
  invisible(NULL)
}

# What the host's remote open ingests: the most until a remote TIFF header
# is noted, then what the largest noted needs, as a daemon would. A later file
# with a larger header fetches the rest as GDAL needs it, and is noted.
.gdal_host_open_bytes <- function() {
  if (.gdal_cache$header_bytes > 0) .gdal_daemon_open_bytes() else .gdal_open_bytes_most
}

# What a read daemon's remote open ingests, for .daemon_policy().
.gdal_daemon_open_bytes <- function() {
  bytes <- min(
    as.numeric(.gdal_open_bytes_most),
    max(as.numeric(.gdal_open_bytes_least), ceiling(.gdal_cache$header_bytes))
  )
  format(bytes, scientific = FALSE, trim = TRUE)
}

# What to restore a config option to after a scoped change. GDAL reports a
# value from the environment as well as a config option, and writing that
# back would pin it as a config option that outlives the variable, so it
# restores to unset.
.gdal_config_prev <- function(key) {
  prev <- gdalraster::get_config_option(key)
  if (identical(prev, Sys.getenv(key))) "" else prev
}

# Modification stamp of a local file (mtime and size), or NULL for a
# remote or virtual path. A cached handle whose file changed since it was
# opened would serve the old pixels from its block cache.
.gdal_local_stamp <- function(path) {
  p <- sub("^GTI:", "", path)
  if (.gdal_is_remote(p) || !file.exists(p)) {
    return(NULL)
  }
  info <- file.info(p, extra_cols = FALSE)
  c(as.numeric(info$mtime), as.numeric(info$size))
}

# Decode blocks on every core until the returned closure runs, which the
# caller hands to on.exit(): GDAL_NUM_THREADS is read when a GTiff is
# opened, so `paths`' cached handles are dropped here (they reopen
# threaded) and by the closure (later reads reopen as configured). Only
# the calling host process is affected.
#
# Not for a read that touches a Zarr store. The threaded warper and Zarr
# shard reader report from GDAL worker threads (a missing shard comes back
# as "shard file too small"), and gdalraster's message handler then calls
# into R off the main thread, which aborts the session (seen 2026-10-22).
# Remote Zarr reads are bandwidth-bound, so the threads buy nothing.
.gdal_threads_all <- function(paths) {
  if (any(vapply(paths, .gdal_is_zarr, logical(1)))) {
    return(function() invisible(NULL))
  }
  prev <- .gdal_config_prev("GDAL_NUM_THREADS")
  gdalraster::set_config_option("GDAL_NUM_THREADS", "ALL_CPUS")
  for (p in paths) .gdal_handle_drop(p)
  function() {
    gdalraster::set_config_option("GDAL_NUM_THREADS", prev)
    for (p in paths) .gdal_handle_drop(p)
    invisible(NULL)
  }
}

# Close and forget every cached handle on `path`, whatever its open
# options (writers call this before replacing a file).
.gdal_handle_drop <- function(path) {
  path <- .gdal_href(path)
  keys <- names(.gdal_cache$handles) %||% character(0)
  hit <- keys[keys == path | startsWith(keys, paste0(path, "\x1f"))]
  for (k in hit) {
    .gdal_handle_forget(k)
  }
  invisible(NULL)
}

# Close the cached handles that could serve a replaced file's old pixels: any
# on `paths`, and any on a local file, as a VRT or tile index keeps its own stamp
# while the file beneath it changes. A remote handle stays: no local file sits
# behind it, and it is slow to reopen.
.gdal_handles_release <- function(paths) {
  for (p in paths) {
    .gdal_handle_drop(p)
  }
  for (k in names(.gdal_cache$stamps)) {
    .gdal_handle_forget(k)
  }
  invisible(NULL)
}

# Close a cached handle and forget all that is kept under its key.
.gdal_handle_forget <- function(key) {
  try(.gdal_cache$handles[[key]]$close(), silent = TRUE)
  .gdal_cache$handles[[key]] <- NULL
  .gdal_cache$stamps[[key]] <- NULL
  .gdal_cache$zarr_bytes[[key]] <- NULL
}

# GDAL's Zarr driver keeps every chunk a sharded array decodes for the
# life of the dataset handle (GDAL 3.13: the batched shard read fills a
# per-array cache nothing evicts), so a cached handle that reads window
# after window grows by the decoded bytes: ~100 MB per 1024^2 x 64-band
# Int8 window, measured on OlmoEarth 2026-10-22. Count what each Zarr
# handle reads and close it once the count passes this many MB; the
# next read reopens it (under a second, the store's metadata is cached
# by then).
.gdal_zarr_handle_mb <- 256

.gdal_zarr_budget <- function(path, open_options, band, src_px) {
  key <- paste(c(.gdal_href(path), open_options), collapse = "\x1f")
  h <- .gdal_cache$handles[[key]]
  el <- if (is.null(h)) 1L else .gdal_dtype_bytes(h$getDataTypeName(band[[1L]]))
  used <- (.gdal_cache$zarr_bytes[[key]] %||% 0) + src_px * length(band) * el
  if (used > .gdal_zarr_handle_mb * 2^20 && !is.null(h)) {
    .gdal_handle_drop(path)
    used <- src_px * length(band) * el
  }
  .gdal_cache$zarr_bytes[[key]] <- used
  invisible(NULL)
}

# A handle for a question the plan asks of a source. It retries as a read
# does and fails as one, naming the source and the cause: a probe that
# took a failed open for "not eligible" would turn one network blip into
# a slower route, and pin it where the answer is memoised.
.gdal_probe <- function(path, open_options = character(0)) {
  .gdal_with_retry(
    function() .gdal_handle(path, open_options),
    what = "opening a source",
    src = path
  )
}

# gdalraster notes each open of an Int64 or UInt64 band, in a cli alert and
# then a warning, as it reads the band as doubles. A warp widens a 32-bit
# integer band to Int64 so its empty cells have a value (.warp_dst_nodata()),
# and a double holds every value that band can, so on the VRT garry widened
# itself (.warp_vrt_file()) the note is untrue. Every other open keeps it.
.warp_int64_prefix <- "garry-warp-int64-"
.gdal_int64_note <- c(
  "Int64/UInt64 raster data types are not fully supported. Loss of precision will occur for values > 2^53.",
  "Int64/UInt64 raster data are currently handled as 'double'"
)
.gdal_int64_noted <- function(path, cnd) {
  if (!startsWith(basename(path), .warp_int64_prefix)) {
    return(FALSE)
  }
  said <- trimws(cli::ansi_strip(conditionMessage(cnd)))
  # the alert leads with its bullet
  said %in% .gdal_int64_note || sub("^\\S+\\s+", "", said) %in% .gdal_int64_note
}

.gdal_handle <- function(path, open_options = character(0)) {
  path <- .gdal_href(path) # range-read remote COGs, never pull whole
  key <- paste(c(path, open_options), collapse = "\x1f")
  stamp <- .gdal_local_stamp(path)
  h <- .gdal_cache$handles[[key]]
  if (!is.null(h) && !identical(.gdal_cache$stamps[[key]], stamp)) {
    .gdal_handle_forget(key) # the file changed under the handle
    h <- NULL
  }
  if (!is.null(h)) {
    .gdal_cache$handles[[key]] <- NULL # move to MRU position
    .gdal_cache$handles[[key]] <- h
    return(h)
  }
  # Not shared: GDAL would hand back any dataset already open on the path, a
  # user's included, which still reads a file replaced since it opened.
  open_raw <- function() {
    methods::new(gdalraster::GDALRaster, path, TRUE, open_options, FALSE)
  }
  # Remote opens run under the scoped hygiene config (sidecar-probe
  # storm + serial IFD walk otherwise cost ~8 s each at typical RTT).
  open_ds <- function() {
    if (!.gdal_opens_remote(path)) {
      return(open_raw())
    }
    zarr <- .gdal_is_zarr(path)
    if (zarr) {
      # The Zarr driver's coordinate-array lookup walks above the store
      # (malformed /vsicurl URLs such as https://band/zarr.json) and
      # reports each miss as a GDAL warning or failure on an open that
      # succeeds. Open quietly; on failure open again so GDAL's own
      # messages say why.
      h <- tryCatch(
        .gdal_quiet_remote(.gdal_quiet_errors(open_raw()), zarr = TRUE),
        error = function(e) NULL
      )
      if (!is.null(h)) {
        return(h)
      }
    }
    .gdal_quiet_remote(open_raw(), zarr = zarr)
  }
  # A GTI mosaic pinned to the analysis grid reprojects mixed-UTM-zone tiles
  # (HLS spans several zones), so PROJ reports "several coordinate operations
  # ... artifacts may appear". The ambiguity is inherent to warping multi-zone
  # sources onto one grid and the divergence is sub-pixel; muffle just that
  # benign notice so it does not spam once per asset. Nor does gdalraster's
  # Int64 note on a VRT garry widened (.gdal_int64_noted()). Every other
  # warning surfaces.
  h <- withCallingHandlers(
    open_ds(),
    warning = function(w) {
      if (
        grepl(
          "Several coordinate operations",
          conditionMessage(w),
          fixed = TRUE
        ) ||
          .gdal_int64_noted(path, w)
      ) {
        invokeRestart("muffleWarning")
      }
    },
    message = function(m) {
      if (.gdal_int64_noted(path, m)) {
        invokeRestart("muffleMessage")
      }
    }
  )
  .gdal_note_header(h, path)
  while (length(.gdal_cache$handles) >= .gdal_cache$cap) {
    .gdal_handle_forget(names(.gdal_cache$handles)[[1L]])
  }
  .gdal_cache$handles[[key]] <- h
  .gdal_cache$stamps[[key]] <- stamp
  h
}

# Path-specific GDAL config (VSISetPathSpecificOption): options that
# apply only to files under `prefix`, e.g. credentials scoped to one
# provider (garry_http_auth()).
gdal_set_path_option <- function(prefix, key, value) {
  gdalraster::vsi_set_path_option(prefix, key, value)
  invisible(NULL)
}

gdal_clear_path_options <- function(prefix) {
  gdalraster::vsi_clear_path_options(prefix)
  invisible(NULL)
}

# A sourceless VRT on `grid`: GDAL reads every pixel inside it as 0, and
# garry's halo reads beyond it stay NaN, so it marks which cells of a
# padded chunk lie inside the grid at no read cost. Float32 so the halo
# can hold NaN. One file per grid per session.
.gdal_cache$blank <- list()
gdal_blank_vrt <- function(grid) {
  key <- paste(c(grid@crs, .gdal_num(grid@transform), grid@dims), collapse = "\x1f")
  hit <- .gdal_cache$blank[[key]]
  if (!is.null(hit) && file.exists(hit)) {
    return(hit)
  }
  path <- tempfile("garry-grid-", fileext = ".vrt")
  ds <- gdalraster::create(
    "VRT",
    path,
    grid@dims[["x"]],
    grid@dims[["y"]],
    1L,
    "Float32",
    return_obj = TRUE
  )
  ds$setGeoTransform(grid@transform)
  ds$setProjection(grid@crs)
  ds$close()
  .gdal_cache$blank[[key]] <- path
  path
}

# Close every cached Zarr handle, freeing the decoded chunks GDAL holds
# for it. Daemons run this between runs: the chunks sit in GDAL's heap,
# which neither gc() nor malloc_trim returns, and garry's memory model
# does not count them.
.gdal_zarr_release <- function() {
  keys <- names(.gdal_cache$handles) %||% character(0)
  for (k in keys[.gdal_is_zarr(sub("\x1f.*$", "", keys))]) {
    .gdal_handle_forget(k)
  }
  invisible(NULL)
}

.gdal_handle_reset <- function() {
  for (h in .gdal_cache$handles) {
    try(h$close(), silent = TRUE)
  }
  .gdal_cache$handles <- list()
  .gdal_cache$stamps <- list()
  .gdal_cache$zarr_bytes <- list()
}

#' Inspect a GDAL source and build its GridSpec (plus read metadata).
#'
#' @param path Path or VSI URL readable by GDAL.
#' @param band 1-based band index.
#' @param open_options GDAL open options ("KEY=VALUE").
#' @return A list: `grid` (`GridSpec`), `nodata` (length 0 or 1),
#'   `block_dim` (integer length 2, x then y), `scale`/`offset`
#'   (each length 0 when the band carries no scaling metadata), and
#'   `stored`: the band's own `dtype` and whether the file is `south_up`,
#'   which `grid`, a north-up view of it, does not show.
#' @export
gdal_grid_spec <- function(path, band = 1L, open_options = character(0)) {
  ds <- .gdal_probe(path, open_options)
  gt <- ds$getGeoTransform()
  nx <- ds$getRasterXSize()
  ny <- ds$getRasterYSize()

  dtype <- .gdal_band_dtype(ds, band)

  nodata <- ds$getNoDataValue(band)
  nodata <- if (is.na(nodata)) numeric(0) else as.numeric(nodata)

  # Band scale/offset (TIFF/GDAL metadata; DN -> physical is v*scale+offset).
  # Unset reads back as NA or as the identity (1, 0); both mean absent.
  sc <- ds$getScale(band)
  of <- ds$getOffset(band)
  sc <- if (is.na(sc)) 1 else as.numeric(sc)
  of <- if (is.na(of)) 0 else as.numeric(of)
  if (sc == 1 && of == 0) {
    sc <- numeric(0)
    of <- numeric(0)
  }

  block <- as.integer(ds$getBlockSize(band)) # (x, y)

  # Normalise to garry's north-up convention (D13). Most rasters are north-up
  # (gt[6] < 0), but some COGs (e.g. AEF embeddings) carry a positive y pixel
  # size (south-up); the footprint is identical, so take the corner min/max for
  # the extent and rebuild a north-up transform. Axis-aligned only: a rotated
  # geotransform cannot be an analysis grid.
  if (gt[3L] != 0 || gt[5L] != 0) {
    where <- .url_scrub(path)
    cli::cli_abort(c(
      "{.path {where}} has a rotated geotransform, which cannot be an analysis grid.",
      "i" = "Warp it to a north-up raster first, with {.code gdalwarp}."
    ))
  }
  x1 <- gt[1L] + nx * gt[2L]
  y1 <- gt[4L] + ny * gt[6L]
  xmin <- min(gt[1L], x1)
  xmax <- max(gt[1L], x1)
  ymin <- min(gt[4L], y1)
  ymax <- max(gt[4L], y1)

  grid <- GridSpec(
    crs = ds$getProjection(),
    transform = c(xmin, abs(gt[2L]), 0, ymax, 0, -abs(gt[6L])),
    extent = c(xmin, ymin, xmax, ymax),
    dims = c(x = nx, y = ny),
    dtype = dtype
  )
  list(
    grid = grid,
    nodata = nodata,
    block_dim = block,
    scale = sc,
    offset = of,
    stored = .gdal_stored(ds, band)
  )
}

# -- Warper bypass: aligned decimating reads -----------------------------------

# garry resampling name -> GDAL RasterIO algorithm. Anything absent here
# has no RasterIO equivalent and keeps the warper.
.rio_resamp_names <- c(
  near = "NEAREST",
  nearest = "NEAREST",
  bilinear = "BILINEAR",
  cubic = "CUBIC",
  cubicspline = "CUBICSPLINE",
  lanczos = "LANCZOS",
  average = "AVERAGE",
  mode = "MODE",
  rms = "RMS"
)

# The kernels that return a source's cell on its own pixels. cubicspline
# smooths there and rms takes the absolute value, unless the warper happens
# to swap them for nearest: it does only on an exact north-up translation.
.rio_cell_kernels <- c("BILINEAR", "CUBIC", "LANCZOS", "AVERAGE", "MODE")

# Round-trip tolerance in PIXEL units when testing grid alignment. At a
# 30 m pixel this is 3e-5 m: tight enough that only genuinely aligned
# grids pass, and a false negative merely keeps the warper.
.rio_align_tol <- 1e-6

.rio_near_int <- function(v) abs(v - round(v)) < .rio_align_tol

#' Can this warp be served by a plain decimating RasterIO read?
#'
#' A `WarpNode` whose target grid shares the source CRS, is axis-aligned,
#' starts on a source pixel boundary and has a whole-number pixel size
#' needs no warping at all: GDAL's RasterIO reads the window and
#' resamples it in one pass, which is measurably cheaper than building a
#' warped VRT and reading through the warper (2.6x on a 4-band Landsat
#' crop+3x-average, 0.98s -> 0.375s). Results are identical, including
#' overview selection and nodata handling at fill boundaries, because
#' both paths hand the same request to the same GDAL resampler.
#'
#' A target CRS that differs from the source's only by its false origin
#' (UTM north and south of one zone: a store in 326NN read onto a
#' southern 327NN grid) is the source CRS shifted by a constant, so the
#' target maps onto a window of the source just the same. The warper
#' reprojects every pixel there to reach the same cells; a nearest-
#' neighbour read of a 128-band OlmoEarth Zarr window took 8x longer
#' through it. Such a target takes the fast path for nearest-neighbour
#' reads only, the one read that matches the warper on every GDAL version.
#'
#' Integer bands are the one exception to that identity: an
#' interpolating resampler produces fractional values that each engine
#' rounds back to the band type itself, and under GDAL 3.13.1 on ARM
#' (new NEON float->int conversion paths) RasterIO and the warper round
#' .5 ties in opposite directions -- every tie came back +1 DN through
#' the fast path on the macOS CI runners. Identity is the contract, so
#' integer bands take the fast path only where no rounding happens: for
#' NEAREST, and for a kernel that returns the source cell on the source's
#' own pixels (`.rio_cell_kernels`).
#'
#' A south-up source (positive y pixel size: every AEF tile) stores its
#' rows from the south. A target on its own pixels is still a window of
#' it, read with its rows reversed (`flip`), the read
#' [gdal_read_window()] gives any south-up file; a decimating target
#' keeps the warper.
#'
#' Returns `NULL` (keep the warper) unless every condition holds, so the
#' warper stays the default and this is a pure opt-in fast path.
#'
#' @param src_path Source path or VSI URL.
#' @param target_grid The `WarpNode` target [GridSpec()].
#' @param resampling Requested resampling name.
#' @param open_options Source open options; any at all keep the warper
#'   (GTI and other option-driven sources are left alone in v1).
#' @param band 1-based band index (or indices) the read will use. Their
#'   data types drive the integer gate above.
#' @param nodata The source node's sentinel (length 0 or 1). A resampling
#'   read declines unless the file declares the same value; on the
#'   source's own pixels, unless the file declares none.
#' @param decode `TRUE` for the codes behind a decoded source
#'   (`.gdal_read_decoded()`): integer bands qualify for `"near"` and
#'   `"average"`, the two reads that decode applies itself, and no others.
#' @param partial `TRUE` for one source of several
#'   ([.mosaic_read_spec()]): the target may reach beyond the source,
#'   and only a nearest-neighbour read on the source's own pixels, with
#'   the file's nodata (if any) the node's, qualifies.
#' @param src_grid The source node's [GridSpec()], which can decline
#'   without opening the file.
#' @return `NULL`, or a list with `fx`, `fy`, `x_off`, `y_off` (the
#'   target origin in source pixels, rows counted from the north),
#'   `resamp`, `flip`, and the source's `nx` and `ny`.
#' @keywords internal
.rio_direct_spec <- function(
  src_path,
  target_grid,
  resampling,
  open_options = character(0),
  band = 1L,
  nodata = numeric(0),
  partial = FALSE,
  decode = FALSE,
  src_grid = NULL
) {
  if (length(src_path) != 1L || length(open_options) > 0L || !length(band)) {
    return(NULL)
  }
  resamp <- unname(.rio_resamp_names[resampling])
  if (length(resamp) != 1L || is.na(resamp)) {
    return(NULL)
  }

  if (
    (partial && resamp != "NEAREST") ||
      (decode && !resamp %in% c("NEAREST", "AVERAGE"))
  ) {
    return(NULL)
  }
  # What the source node's grid already says needs no open of the file.
  # An interpolating read of integer bands stays with the warper below,
  # unless its kernel returns the source's cells.
  interp <- resamp != "NEAREST" && !decode
  if (
    !is.null(src_grid) &&
      (!.grid_could_align(src_grid, target_grid) ||
        (interp &&
          .dtype_family(src_grid@dtype) != "float" &&
          !(resamp %in% .rio_cell_kernels && .grid_same_pixels(src_grid, target_grid))))
  ) {
    return(NULL)
  }
  ds <- .gdal_probe(src_path)
  gt <- .plain_read_transform(ds, band)
  if (is.null(gt)) {
    return(NULL)
  }
  flip <- gt[[6L]] > 0
  res_y <- abs(gt[[6L]])
  north <- if (flip) gt[[4L]] + ds$getRasterYSize() * res_y else gt[[4L]]
  # A CRS that differs only by its false origin is the source's shifted:
  # the target's origin moves into source coordinates and the rest holds
  src_crs <- ds$getProjectionRef()
  shift <- if (nzchar(src_crs)) .crs_false_origin_shift(src_crs, target_grid@crs)
  if (is.null(shift)) {
    return(NULL)
  }

  tt <- target_grid@transform
  if (tt[[3L]] != 0 || tt[[5L]] != 0 || tt[[6L]] >= 0) {
    return(NULL)
  }
  fx <- tt[[2L]] / gt[[2L]]
  fy <- -tt[[6L]] / res_y
  x_off <- (tt[[1L]] - shift[[1L]] - gt[[1L]]) / gt[[2L]]
  y_off <- (north - (tt[[4L]] - shift[[2L]])) / res_y
  if (!all(vapply(list(fx, fy, x_off, y_off), .rio_near_int, TRUE))) {
    return(NULL)
  }
  fx <- round(fx)
  fy <- round(fy)
  x_off <- round(x_off)
  y_off <- round(y_off)
  if (fx < 1 || fy < 1) {
    return(NULL)
  }
  # On the source's own pixels most kernels return the source cell, so such
  # a read is a plain one, whatever the band's type. The rest are the warper's.
  on_pixels <- fx == 1 && fy == 1 && all(shift == 0)
  if (interp && on_pixels && !resamp %in% .rio_cell_kernels) {
    return(NULL)
  }
  if (interp && !on_pixels) {
    for (b in band) {
      if (!startsWith(ds$getDataTypeName(b), "Float")) {
        return(NULL)
      }
      # RasterIO averaging skips only the file's own nodata; a sentinel the
      # node declares otherwise would be blended in, so leave it to the warper.
      if (length(nodata) == 1L) {
        if (!identical(as.numeric(ds$getNoDataValue(b)), as.numeric(nodata))) {
          return(NULL)
        }
      }
    }
  }
  if ((partial || flip || (interp && on_pixels)) && !.plain_read_nodata(ds, band, nodata)) {
    return(NULL)
  }
  # A flipped read, and one source's share of a mosaic, take the target
  # on the source's own pixels only; a decoded read reads full rows and
  # flips them itself, so it decimates either way.
  if ((partial || (flip && !decode)) && (fx != 1 || fy != 1)) {
    return(NULL)
  }
  # Through a shifted CRS, take only nearest-neighbour reads: the warper's
  # interpolating reads there depend on the GDAL version (3.13 returns the
  # source cells at a whole-pixel shift, 3.11 does not), so nearest
  # neighbour is the one read that matches it everywhere.
  if (any(shift != 0) && resamp != "NEAREST") {
    return(NULL)
  }
  # The target must lie wholly inside the source: the warper pads beyond
  # the edge with nodata, a windowed read cannot. One source of several
  # covers only its share (gdal_read_window_multi()).
  if (
    !partial &&
      (x_off < 0 ||
        y_off < 0 ||
        x_off + target_grid@dims[["x"]] * fx > ds$getRasterXSize() ||
        y_off + target_grid@dims[["y"]] * fy > ds$getRasterYSize())
  ) {
    return(NULL)
  }

  list(
    fx = as.integer(fx),
    fy = as.integer(fy),
    x_off = as.integer(x_off),
    y_off = as.integer(y_off),
    resamp = if (on_pixels) "NEAREST" else resamp,
    flip = flip,
    nx = as.integer(ds$getRasterXSize()),
    ny = as.integer(ds$getRasterYSize())
  )
}

# The geotransform of a source whose bands a plain window read returns as the
# warper sees them, or NULL. A mask or alpha band hides cells a plain read
# returns, so such a source keeps the warper. Axis-aligned only: a rotated
# source cannot be expressed as a window. A south-up one is read from its
# northern edge with its rows reversed.
.plain_read_transform <- function(ds, band) {
  for (b in band) {
    mf <- ds$getMaskFlags(b)
    if (isTRUE(mf$PER_DATASET) || isTRUE(mf$ALPHA)) {
      return(NULL)
    }
  }
  gt <- ds$getGeoTransform()
  if (length(gt) != 6L || anyNA(gt)) {
    return(NULL)
  }
  if (gt[[3L]] != 0 || gt[[5L]] != 0 || gt[[2L]] <= 0 || gt[[6L]] == 0) {
    return(NULL)
  }
  gt
}

# Does a plain read mask what the warper would under the node's `nodata`?
# The warper takes the node's sentinel alone; a plain read also masks the
# file's own, so a file whose own differs keeps the warper.
.plain_read_nodata <- function(ds, band, nodata) {
  length(nodata) != 1L || all(vapply(band, function(b) {
    own <- ds$getNoDataValue(b)
    is.na(own) || identical(as.numeric(own), as.numeric(nodata))
  }, logical(1)))
}

# Could `target` be a window of `src`, or its decimation? The grid says so
# before the file is opened, and a warp of a remote file would otherwise
# pay an open, serially on the host, to learn that it stays a warp.
.grid_could_align <- function(src, target) {
  shift <- .crs_false_origin_shift(src@crs, target@crs)
  if (is.null(shift)) {
    return(FALSE)
  }
  st <- src@transform
  tt <- target@transform
  all(.rio_near_int(c(
    tt[[2L]] / st[[2L]],
    tt[[6L]] / st[[6L]],
    (tt[[1L]] - shift[[1L]] - st[[1L]]) / st[[2L]],
    (tt[[4L]] - shift[[2L]] - st[[4L]]) / st[[6L]]
  )))
}

# Does `target` take `src`'s own pixels, at its resolution with no CRS shift?
# Only asked of grids that could align.
.grid_same_pixels <- function(src, target) {
  shift <- .crs_false_origin_shift(src@crs, target@crs)
  st <- src@transform
  tt <- target@transform
  !is.null(shift) &&
    all(shift == 0) &&
    all(.rio_near_int(c(tt[[2L]] / st[[2L]], tt[[6L]] / st[[6L]]))) &&
    round(tt[[2L]] / st[[2L]]) == 1 &&
    round(tt[[6L]] / st[[6L]]) == 1
}

#' How a nearest-neighbour read of several sources is served.
#'
#' Tiles no mosaic VRT can hold (south-up tiles, tiles in a neighbouring
#' projection, one Zarr array per UTM zone) stay a multi-path source. A
#' nearest-neighbour read of it takes each target cell from one source
#' pixel, a later source winning where it holds data, so the sources can
#' be read one at a time and laid over each window in order
#' (`gdal_read_window_multi()`): a direct window read where a source lies
#' on the target's pixels ([.rio_direct_spec()], `partial = TRUE`), and
#' elsewhere a lookup of each cell's pixel in that source
#' (`gdal_lookup_window()`), or a nearest-neighbour warp of it alone where
#' a lookup cannot serve. Only the sources off the target's pixels pay for
#' a transform, and the cells are those the exact warper gives all the
#' sources together.
#'
#' Float sources whose nodata is not NaN keep the warper when any two
#' overlap: it lets a later source's NaN value cover an earlier source's
#' data, which a paste that skips NaN cannot tell from nodata. Memoised
#' per sources (and their local file stamps), target, bands and nodata.
#'
#' @inheritParams .rio_direct_spec
#' @param paths The source paths, in mosaic order.
#' @return `NULL` (the warper reads them together), or a list with
#'   `fx = fy = 1`, `resamp`, the target `grid` and `parts`, one a source:
#'   its [.rio_direct_spec()] result, or `list(warp = TRUE)` with what a
#'   `lookup` of it needs (`NULL` where the warper serves), each with
#'   `box`, its footprint in target pixels `c(c0, r0, c1, r1)`.
#' @keywords internal
.mosaic_read_spec <- function(
  paths,
  target_grid,
  band = 1L,
  nodata = numeric(0)
) {
  key <- paste(
    c(
      paths,
      unlist(lapply(paths, .gdal_local_stamp)),
      target_grid@crs,
      .gdal_num(c(target_grid@transform, target_grid@dims[c("x", "y")])),
      band,
      .gdal_num(nodata)
    ),
    collapse = "\x1f"
  )
  hit <- .mosaic_memo[[key]]
  if (!is.null(hit)) {
    return(if (isFALSE(hit)) NULL else hit)
  }
  spec <- .mosaic_read_spec_build(paths, target_grid, band, nodata)
  .mosaic_memo[[key]] <- spec %||% FALSE
  spec
}

.mosaic_memo <- new.env(parent = emptyenv())

.mosaic_read_spec_build <- function(paths, target_grid, band, nodata) {
  parts <- vector("list", length(paths))
  for (i in seq_along(paths)) {
    ds <- .gdal_probe(paths[[i]])
    float <- any(vapply(
      band,
      function(b) startsWith(ds$getDataTypeName(b), "Float"),
      logical(1)
    ))
    p <- .rio_direct_spec(
      paths[[i]],
      target_grid,
      "near",
      band = band,
      nodata = nodata,
      partial = TRUE
    )
    if (is.null(p)) {
      box <- gdal_footprint_px(paths[[i]], target_grid)
      if (is.null(box)) {
        return(NULL)
      }
      p <- list(warp = TRUE, box = box, lookup = .lookup_spec(ds, target_grid, band, nodata))
    } else {
      p$box <- c(-p$x_off, -p$y_off, p$nx - p$x_off, p$ny - p$y_off)
    }
    p$float <- float
    parts[[i]] <- p
  }
  if (
    !(length(nodata) == 1L && is.nan(nodata)) &&
      any(vapply(parts, `[[`, NA, "float"))
  ) {
    b <- do.call(rbind, lapply(parts, `[[`, "box"))
    for (i in seq_len(nrow(b) - 1L)) {
      for (j in (i + 1L):nrow(b)) {
        if (
          b[i, 1L] < b[j, 3L] &&
            b[j, 1L] < b[i, 3L] &&
            b[i, 2L] < b[j, 4L] &&
            b[j, 2L] < b[i, 4L]
        ) {
          return(NULL)
        }
      }
    }
  }
  list(fx = 1L, fy = 1L, resamp = "NEAREST", grid = target_grid, parts = parts)
}

# What a nearest read of a source in another projection needs to look its
# pixels up (gdal_lookup_window()), or NULL where the warper must serve it:
# - a source a plain read does not return as the warper sees it, or whose
#   cells are complex;
# - another datum, where PROJ picks among several operations by area;
# - a projection outside .lookup_projections, or a source that reaches the
#   180 degree meridian or a pole, where a coordinate can jump between two
#   cells and GDAL re-wraps longitudes its own way;
# - a target coarser than the source: past a tenth when the source has
#   overviews, which the warper may read, and past twice otherwise.
.lookup_spec <- function(ds, target_grid, band, nodata) {
  gt <- .plain_read_transform(ds, band)
  tt <- target_grid@transform
  if (is.null(gt) || tt[[3L]] != 0 || tt[[5L]] != 0 || !.plain_read_nodata(ds, band, nodata)) {
    return(NULL)
  }
  if (any(vapply(band, function(b) startsWith(ds$getDataTypeName(b), "C"), logical(1)))) {
    return(NULL)
  }
  crs <- ds$getProjectionRef()
  if (
    !nzchar(crs) || !.crs_same_datum(crs, target_grid@crs) ||
      !.lookup_projection(crs) || !.lookup_projection(target_grid@crs)
  ) {
    return(NULL)
  }
  src <- list(gt = gt, nx = ds$getRasterXSize(), ny = ds$getRasterYSize(), crs = crs)
  coarser <- .lookup_coarser(src, target_grid)
  if (
    .lookup_wraps(src) || is.na(coarser) || coarser > 2 ||
      (coarser > 1.1 && ds$getOverviewCount(band[[1L]]) > 0L)
  ) {
    return(NULL)
  }
  src
}

# Projections that are smooth away from the 180 degree meridian and the
# poles, as GDAL names them. An interrupted one (Goode's homolosine) jumps
# at its lobes, and Krovak's bends the lattice's error estimate does not
# bound.
.lookup_projections <- c(
  "Transverse_Mercator", "Mercator_1SP", "Mercator_2SP",
  "Lambert_Azimuthal_Equal_Area", "Lambert_Conformal_Conic_1SP",
  "Lambert_Conformal_Conic_2SP", "Albers_Conic_Equal_Area",
  "Polar_Stereographic", "Cylindrical_Equal_Area"
)

.lookup_projection <- function(crs) {
  wkt <- gdalraster::srs_to_wkt(crs)
  if (startsWith(wkt, "GEOGCS[")) {
    return(TRUE)
  }
  nm <- regmatches(wkt, regexec('PROJECTION\\["([^"]*)"', wkt))[[1L]]
  length(nm) == 2L && nm[[2L]] %in% .lookup_projections
}

# Does a source touch or cross the 180 degree meridian, or hold a pole? Its
# outline's longitudes then reach 180, or jump by more than half a turn. An
# outline with a point off the globe counts as one that does.
.lookup_wraps <- function(src) {
  t <- seq(0, 1, length.out = 65L)
  col <- c(t, rep(1, 65L), rev(t), rep(0, 65L)) * src$nx
  row <- c(rep(0, 65L), t, rep(1, 65L), rev(t)) * src$ny
  gt <- src$gt
  lon <- .transform_cells(
    cbind(gt[[1L]] + col * gt[[2L]], gt[[4L]] + row * gt[[6L]]),
    src$crs,
    "EPSG:4326"
  )[, 1L]
  !all(is.finite(lon)) || max(abs(lon)) > 179.99 || max(abs(diff(lon))) > 180
}

# The most source pixels one target cell spans, along either of its sides,
# at the source's centre; NA where that has no image on the target.
.lookup_coarser <- function(src, grid) {
  gt <- src$gt
  tt <- grid@transform
  mid <- .transform_cells(
    cbind(gt[[1L]] + gt[[2L]] * src$nx / 2, gt[[4L]] + gt[[6L]] * src$ny / 2),
    src$crs,
    grid@crs
  )
  if (!all(is.finite(mid))) {
    return(NA_real_)
  }
  at <- .transform_cells(
    cbind(
      mid[[1L]] + c(-0.5, 0.5, 0, 0) * tt[[2L]],
      mid[[2L]] + c(0, 0, -0.5, 0.5) * tt[[6L]]
    ),
    grid@crs,
    src$crs
  )
  d <- cbind(
    c(at[2L, 1L] - at[1L, 1L], at[4L, 1L] - at[3L, 1L]) / gt[[2L]],
    c(at[2L, 2L] - at[1L, 2L], at[4L, 2L] - at[3L, 2L]) / gt[[6L]]
  )
  max(sqrt(rowSums(d^2)))
}

# Shared tail of a window read: nodata sentinel -> NaN, band affine, and
# the requested output form. Single-band and decimating reads both end
# here so the two cannot drift apart.
.gdal_finish_vec <- function(v, y_size, x_size, nodata, scale, offset, out) {
  # GDAL's buffer is already row-major: the raw f32 store payload (D19)
  # packs it in one C pass (sentinel, NA, affine, f32 cast), skipping
  # the numeric copy, the mask passes and the byrow transpose below.
  if (out == "raw_f32") {
    return(structure(
      .Call(
        "garry_finish_f32",
        v,
        as.numeric(nodata),
        as.numeric(scale),
        as.numeric(offset),
        PACKAGE = "garry"
      ),
      gdim = c(y_size, x_size),
      gdt = "f32"
    ))
  }
  # The same steps in doubles (sentinel and GDAL-masked NA -> NaN,
  # affine), transposed into the [y, x] matrix in one C pass.
  .Call(
    "garry_finish_matrix",
    v,
    as.numeric(y_size),
    as.numeric(x_size),
    as.numeric(nodata),
    as.numeric(scale),
    as.numeric(offset),
    PACKAGE = "garry"
  )
}

# A whole band read at a reduced size in one RasterIO call (GDAL picks
# overviews where the file has them), in garry's row order, nodata as NaN.
# The preview path: nothing beyond the requested size is read.
.gdal_read_resampled <- function(path, band, out_nx, out_ny, nodata = numeric(0)) {
  ds <- .gdal_handle(path)
  nx <- ds$getRasterXSize()
  ny <- ds$getRasterYSize()
  v <- ds$read(band, 0L, 0L, nx, ny, out_nx, out_ny)
  if (ds$getGeoTransform()[[6L]] > 0) {
    # south-up: rows to north-first
    v <- .Call(
      "garry_flip_rows",
      v,
      as.numeric(out_ny),
      as.numeric(out_nx),
      PACKAGE = "garry"
    )
  }
  .gdal_finish_vec(v, out_ny, out_nx, nodata, numeric(0), numeric(0), "matrix")
}

# Read a window of `rows` rows in garry's row order (row 1 = north,
# decision D13). gdal_grid_spec() presents a south-up file (positive y
# pixel size, e.g. AEF embedding COGs) as a north-up grid with the same
# footprint, so its rows are read from the mirrored offset and reversed.
.gdal_read_rows <- function(ds, band, x_off, y_off, x_size, rows) {
  gt <- ds$getGeoTransform()
  if (!(gt[[6L]] > 0)) {
    return(ds$read(band, x_off, y_off, x_size, rows, x_size, rows))
  }
  y_file <- ds$getRasterYSize() - y_off - rows
  v <- ds$read(band, x_off, y_file, x_size, rows, x_size, rows)
  .Call(
    "garry_flip_rows",
    v,
    as.numeric(rows),
    as.numeric(x_size),
    PACKAGE = "garry"
  )
}


#' Read a window from a GDAL source as a garry-oriented matrix.
#'
#' Returns the window with row 1 = northernmost. Offsets are 0-based
#' pixel coordinates. If `nodata` is supplied, matching cells (and any
#' file-level NA) are rewritten to NaN and the result is numeric.
#'
#' @param path Path or VSI URL readable by GDAL.
#' @param band 1-based band index, or a vector of them for a multi-band
#'   read in one pass.
#' @param x_off,y_off,x_size,y_size 0-based pixel window.
#' @param nodata Length-0 or length-1 sentinel to promote to NaN.
#' @param open_options GDAL open options ("KEY=VALUE").
#' @param out Output form: `"matrix"` (default) returns an R numeric
#'   result; `"raw_f32"` returns the pixels packed as a raw row-major
#'   f32 payload, avoiding a numeric copy when the result feeds a
#'   binary store or another process.
#' @param scale,offset Length-0 (absent) or length-1 band affine: values
#'   become `v * scale + offset` after the nodata sentinel is promoted
#'   to NaN, so sentinels never scale.
#' @param decim Optional decimating-read spec from [.rio_direct_spec()]
#'   (`fx`/`fy` integer decimation factors, `x_off`/`y_off` the source
#'   pixel origin of the target grid, `resamp` the RasterIO algorithm).
#'   When supplied the window arguments are read as TARGET-grid pixels
#'   and translated to the source window internally, so a caller chunked
#'   on the target grid needs no coordinate maths of its own.
#' @return With `out = "matrix"`: a numeric `y_size x x_size` matrix for
#'   a single band, or a `(band, y, x)` numeric array when `band` is a
#'   vector. With `out = "raw_f32"`: a raw row-major f32 payload (band
#'   planes contiguous when `band` is a vector).
#' @keywords internal
gdal_read_window <- function(
  path,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  nodata = numeric(0),
  open_options = character(0),
  out = c("matrix", "raw_f32"),
  scale = numeric(0),
  offset = numeric(0),
  decim = NULL
) {
  out <- rlang::arg_match(out)
  # a scale alone means no offset (v * scale + numeric(0) is numeric(0))
  if (length(scale) == 1L && length(offset) == 0L) {
    offset <- 0
  }
  if (.gdal_is_zarr(path)) {
    .gdal_zarr_budget(
      path,
      open_options,
      band,
      as.numeric(x_size) * y_size * (decim$fx %||% 1L) * (decim$fy %||% 1L)
    )
  }
  if (length(decim$decode)) {
    return(.gdal_read_decoded(
      .gdal_handle(path, open_options),
      band,
      x_off,
      y_off,
      x_size,
      y_size,
      decim,
      out
    ))
  }
  # A flipped direct read (a south-up source, see .rio_direct_spec()) is
  # the plain window read at the target's offset, which reverses its rows.
  if (isTRUE(decim$flip)) {
    x_off <- x_off + decim$x_off
    y_off <- y_off + decim$y_off
    decim <- NULL
  }
  # Warper bypass (see .rio_direct_spec()): the window arrives in TARGET
  # pixels; translate it to the source window and let RasterIO resample
  # in the same pass as the read. Takes precedence over the raw-BSQ path
  # below, which cannot decimate.
  if (!is.null(decim)) {
    ds <- .gdal_handle(path, open_options)
    sx <- decim$x_off + x_off * decim$fx
    sy <- decim$y_off + y_off * decim$fy
    sw <- x_size * decim$fx
    sh <- y_size * decim$fy
    if (decim$fx > 1L || decim$fy > 1L) {
      prev <- .gdal_config_prev("GDAL_RASTERIO_RESAMPLING")
      gdalraster::set_config_option("GDAL_RASTERIO_RESAMPLING", decim$resamp)
      on.exit(
        gdalraster::set_config_option("GDAL_RASTERIO_RESAMPLING", prev),
        add = TRUE
      )
    }
    if (length(band) > 1L) {
      return(.gdal_read_window_bands(
        ds,
        band,
        x_off,
        y_off,
        x_size,
        y_size,
        nodata,
        out,
        scale,
        offset,
        decim = decim
      ))
    }
    return(.gdal_finish_vec(
      ds$read(band, sx, sy, sw, sh, x_size, y_size),
      y_size,
      x_size,
      nodata,
      scale,
      offset,
      out
    ))
  }
  # Raw-BSQ cube fast path: a garry raw cube (.bin + sibling
  # VRTRawRasterBand .vrt) reads via seek+readBin, skipping GDAL's
  # tile machinery AND this function's band-walk: measured 2026-08-02:
  # a 482 MB 73-band cube costs ~2.2 s through the GDAL path REGARDLESS
  # of compression (ZSTD == uncompressed == VRT-raw; the tile walk is
  # the cost, not the codec) vs 0.24 s raw. Anything non-conforming
  # (foreign VRTs, open options, out-of-range bands) falls through.
  if (length(open_options) == 0L) {
    info <- .raw_vrt_info(path)
    if (!is.null(info) && all(band >= 1L) && all(band <= info$nb)) {
      return(.raw_vrt_read(
        info,
        band,
        x_off,
        y_off,
        x_size,
        y_size,
        nodata,
        out,
        scale,
        offset
      ))
    }
  }
  ds <- .gdal_handle(path, open_options)
  if (length(band) > 1L) {
    return(.gdal_read_window_bands(
      ds,
      band,
      x_off,
      y_off,
      x_size,
      y_size,
      nodata,
      out,
      scale,
      offset
    ))
  }
  .gdal_finish_vec(
    .gdal_read_rows(ds, band, x_off, y_off, x_size, y_size),
    y_size,
    x_size,
    nodata,
    scale,
    offset,
    out
  )
}

# A decoded source's direct read (.rio_direct_spec(decode = TRUE)): the
# window's codes read from the codes file at full resolution, rows north
# first (an overview never stands in for codes: its resampled codes
# would decode to values no code has), and each target cell decoded
# through the table in C: the mean of the valid decoded codes of its
# block for "average" (sum in double, as GDAL averages a Float32 band),
# the code GDAL's nearest-neighbour decimation picks for "near". Rows go
# in slabs of about 16 M codes, every band of a slab before the next, so
# an interleaved file's blocks serve all its bands; the f32 payload is
# written directly.
.gdal_read_decoded <- function(
  ds,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  decim,
  out
) {
  d <- decim$decode
  fx <- decim$fx
  fy <- decim$fy
  pick <- identical(decim$resamp, "NEAREST")
  sx <- decim$x_off + x_off * fx
  sy <- decim$y_off + y_off * fy
  nb <- length(band)
  n_px <- as.numeric(x_size) * y_size
  dst <- if (out == "raw_f32") {
    .Call(
      "garry_paste_f32",
      NULL,
      raw(0),
      as.numeric(c(nb, x_size, y_size, 0, 0, 0, 0)),
      PACKAGE = "garry"
    )
  } else {
    .Call("garry_alloc_double", nb * n_px, PACKAGE = "garry")
  }
  # target rows a slab: at most ~16 M codes a band, and for several
  # bands no more source rows than keep the slab's blocks of every band
  # in the GDAL cache (.gdal_band_slab()), so an interleaved file
  # decompresses each block once
  slab <- max(1L, as.integer(2^24 %/% (as.numeric(x_size) * fx * fy)))
  if (nb > 1L) {
    src_rows <- .gdal_band_slab(ds, band, x_size * fx, y_size * fy)
    slab <- min(slab, max(1L, src_rows %/% fy))
  }
  r0 <- 0L
  while (r0 < y_size) {
    rows <- min(slab, y_size - r0)
    for (k in seq_len(nb)) {
      codes <- .gdal_read_rows(
        ds,
        band[[k]],
        sx,
        sy + r0 * fy,
        x_size * fx,
        rows * fy
      )
      if (!is.integer(codes)) {
        storage.mode(codes) <- "integer"
      }
      .Call(
        "garry_decode_into",
        dst,
        (k - 1) * n_px + as.numeric(r0) * x_size,
        codes,
        as.numeric(c(d$lo, fx, fy, x_size, rows, pick, isTRUE(decim$flip))),
        d$table,
        PACKAGE = "garry"
      )
    }
    r0 <- r0 + rows
  }
  if (out == "raw_f32") {
    gdim <- if (nb > 1L) c(nb, y_size, x_size) else c(y_size, x_size)
    return(structure(dst, gdim = as.integer(gdim), gdt = "f32"))
  }
  .gdal_finish_planes(dst, nb, y_size, x_size, numeric(0), numeric(0), out)
}

# Rows a multi-band read takes per slab: as many as keep half the GDAL
# block cache holding one image row of every band (strips span the full
# raster width whatever the window; tiles at least the window's
# columns), in whole block rows. A decimating read (see
# .rio_direct_spec()) maps target rows to source rows by a factor, so
# each band reads its whole window in one call.
.gdal_band_slab <- function(ds, band, x_size, y_size, decim = NULL) {
  if (!is.null(decim)) {
    return(y_size)
  }
  bs <- as.integer(ds$getBlockSize(band[[1L]])) # (x, y)
  el_b <- .gdal_dtype_bytes(ds$getDataTypeName(band[[1L]]))
  row_b <- max(bs[[1L]], x_size) * length(band) * el_b
  cache_b <- garry_opt("gdal_cachemax_mb") * 2^20
  by <- max(1L, bs[[2L]])
  slab <- max(by, as.integer(floor(cache_b * 0.5 / row_b) %/% by) * by)
  min(slab, y_size)
}

# Source band types f32 holds exactly: their values reach an integer
# output unchanged whether read as integers or through the f32 payload.
.gdal_exact_int_types <- c("Byte", "Int8", "UInt16", "Int16")

# Read a window's bands as the integer planes an integer output writes
# (row-major, one per band, as gdal_write_window() hands them to GDAL),
# with no f32 payload between: an Int8 embedding store copied to an i8
# file spent more time building and unpacking the f32 cube than
# reading. Cells GDAL masks as nodata, or equal to the source node's
# `nodata`, become `out_nodata`, as the f32 route makes them NaN and
# its write folds NaN to the sentinel. Row slabs as
# .gdal_read_window_bands(). NULL, for the f32 route to take over, when
# a band is not an exact integer type, the source is a raw-BSQ cube, or
# a nodata cell meets no `out_nodata` (the f32 route raises that).
gdal_read_int_planes <- function(
  path,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  nodata = numeric(0),
  out_nodata = numeric(0),
  open_options = character(0),
  decim = NULL
) {
  if (length(open_options) == 0L && !is.null(.raw_vrt_info(path))) {
    return(NULL)
  }
  if (isTRUE(decim$flip)) {
    # as gdal_read_window(): a plain window read, rows reversed
    x_off <- x_off + decim$x_off
    y_off <- y_off + decim$y_off
    decim <- NULL
  }
  fx <- decim$fx %||% 1L
  fy <- decim$fy %||% 1L
  if ((fx > 1L || fy > 1L) && !identical(decim$resamp, "NEAREST")) {
    return(NULL)
  }
  if (.gdal_is_zarr(path)) {
    .gdal_zarr_budget(
      path,
      open_options,
      band,
      as.numeric(x_size) * y_size * fx * fy
    )
  }
  ds <- .gdal_handle(path, open_options)
  types <- vapply(band, function(b) ds$getDataTypeName(b), character(1))
  if (!all(types %in% .gdal_exact_int_types)) {
    return(NULL)
  }
  slab <- .gdal_band_slab(ds, band, x_size, y_size, decim)
  n_px <- as.numeric(y_size) * x_size
  planes <- lapply(band, function(b) integer(n_px))
  bare <- FALSE
  r0 <- 0L
  while (r0 < y_size) {
    rows <- min(slab, y_size - r0)
    for (k in seq_along(band)) {
      v <- if (is.null(decim)) {
        .gdal_read_rows(ds, band[[k]], x_off, y_off + r0, x_size, rows)
      } else {
        ds$read(
          band[[k]],
          decim$x_off + x_off * fx,
          decim$y_off + y_off * fy,
          x_size * fx,
          y_size * fy,
          x_size,
          y_size
        )
      }
      if (!is.integer(v)) {
        return(NULL)
      }
      hit <- .Call(
        "garry_fold_int_into",
        planes[[k]],
        as.numeric(r0) * x_size,
        v,
        as.numeric(nodata),
        as.numeric(out_nodata),
        PACKAGE = "garry"
      )
      bare <- bare || hit
    }
    r0 <- r0 + rows
  }
  if (bare) NULL else planes
}

# Multi-band window read: every band of the window in ONE pass, as a
# (band, y, x) cube (matrix out) or a rank-3 row-major raw f32 payload
# (band planes contiguous). Bands are read together inside row SLABS
# sized to the GDAL block cache: on interleaved files every native
# strip/tile holds all bands, so reading band-by-band over a window
# larger than the cache re-decompresses each block once per band as
# the cache evicts (measured 31x on a 72-band 1-row-strip DEFLATE
# file); slab-sized reads keep a slab's blocks resident across the
# band loop, so each block decompresses once regardless of cache size.
.gdal_read_window_bands <- function(
  ds,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  nodata,
  out,
  scale = numeric(0),
  offset = numeric(0),
  decim = NULL
) {
  nb <- length(band)
  slab <- .gdal_band_slab(ds, band, x_size, y_size, decim)
  n_px <- as.numeric(y_size) * x_size
  res <- if (out == "raw_f32") {
    raw(4 * nb * n_px)
  } else {
    array(NA_real_, c(nb, y_size, x_size))
  }
  r0 <- 0L
  while (r0 < y_size) {
    rows <- min(slab, y_size - r0)
    for (k in seq_len(nb)) {
      v <- if (is.null(decim)) {
        .gdal_read_rows(ds, band[[k]], x_off, y_off + r0, x_size, rows)
      } else {
        ds$read(
          band[[k]],
          decim$x_off + x_off * decim$fx,
          decim$y_off + y_off * decim$fy,
          x_size * decim$fx,
          y_size * decim$fy,
          x_size,
          y_size
        )
      }
      if (out == "raw_f32") {
        # Finish straight into the plane's slot of the private buffer
        # (one C pass; no numeric copy, no raw index assignment).
        .Call(
          "garry_finish_f32_into",
          res,
          4 * ((k - 1) * n_px + as.numeric(r0) * x_size),
          v,
          as.numeric(nodata),
          as.numeric(scale),
          as.numeric(offset),
          PACKAGE = "garry"
        )
        next
      }
      res[k, (r0 + 1L):(r0 + rows), ] <-
        .gdal_finish_vec(v, rows, x_size, nodata, scale, offset, "matrix")
    }
    r0 <- r0 + rows
  }
  if (out == "raw_f32") {
    return(structure(
      res,
      gdim = as.integer(c(nb, y_size, x_size)),
      gdt = "f32"
    ))
  }
  res
}

# Open an existing output for update (the writer daemon re-opens
# host-created files; GTiff is single-writer, so exactly one process
# holds this handle at a time).
gdal_open_update <- function(path) {
  .gdal_handle_drop(path)
  # NUM_THREADS is a per-handle setting: the creation option on the
  # host's handle dies with it, so a GTiff re-opened here compressed
  # its tiles on one thread (14.9 ms a 768x768 plane against 3.5 ms
  # threaded, the writer-daemon tail of issue #25). The raw-cube VRT
  # has no compression and does not take the option.
  if (grepl("\\.vrt$", path, ignore.case = TRUE)) {
    return(methods::new(gdalraster::GDALRaster, path, read_only = FALSE))
  }
  methods::new(
    gdalraster::GDALRaster,
    path,
    read_only = FALSE,
    open_options = "NUM_THREADS=ALL_CPUS"
  )
}

# Create a raw-BSQ cube destination: a sparse zeroed .bin sized for the
# full cube plus the sibling VRT (georeference, dtype, nodata, band
# descriptions), returned open for update like any other output.
.raw_cube_create <- function(
  path,
  grid,
  n_bands,
  nodata = numeric(0),
  band_names = NULL,
  scale = numeric(0),
  offset = numeric(0)
) {
  if (!grid@dtype %in% c("f32", "f64")) {
    cli::cli_abort(paste0(
      "raw cubes hold f32/f64 only (got {.val {grid@dtype}}); ",
      "write a .tif for integer outputs"
    ))
  }
  bytes <- if (identical(grid@dtype, "f32")) 4L else 8L
  nx <- grid@dims[["x"]]
  ny <- grid@dims[["y"]]
  bin <- sub("\\.vrt$", ".bin", path, ignore.case = TRUE)
  total <- as.numeric(nx) * ny * n_bands * bytes
  con <- file(bin, "wb")
  seek(con, total - 1) # sparse allocation
  writeBin(raw(1L), con)
  close(con)
  gt_csv <- paste(.gdal_num(grid@transform), collapse = ", ")
  xml <- .raw_bsq_vrt_xml(
    basename(bin),
    nx,
    ny,
    gt_csv,
    grid@crs,
    if (bytes == 4L) "Float32" else "Float64",
    n_bands,
    nodata = if (length(nodata) == 1L) nodata else NULL,
    descriptions = band_names,
    scale = if (length(scale) == 1L) scale else NULL,
    offset = if (length(offset) == 1L) offset else NULL
  )
  writeLines(xml, path)
  gdal_open_update(path)
}

#' Stage a GDAL raster as a raw-BSQ cube (`.bin` + sibling `.vrt`).
#'
#' Reads every band of `src` and writes garry's raw cube format:
#' band-sequential f32/f64 planes in a `.bin`, described by a
#' `VRTRawRasterBand` VRT that carries the georeference. Any GDAL
#' consumer reads the VRT normally; garry's reader recognises the shape
#' and reads the bin directly, which is many times faster than walking
#' the tiled GeoTIFF. Use it once on pipeline intermediates that are
#' read many times (per-year context cubes, prediction stacks).
#'
#' As for every write (see [write_tif()]), the cube builds beside its target
#' and replaces it only when complete, so `src` may be the cube itself, and a
#' failure leaves the target as it was.
#'
#' @param src Source path readable by GDAL.
#' @param dst_vrt Destination `.vrt` path (the `.bin` lands beside it).
#' @return `dst_vrt`, invisibly.
#' @seealso [gdal_create_output()]
#' @export
stage_raw_cube <- function(src, dst_vrt) {
  if (!grepl("\\.vrt$", dst_vrt, ignore.case = TRUE)) {
    cli::cli_abort("{.arg dst_vrt} must end in .vrt")
  }
  .write_through(dst_vrt, function(work) .raw_cube_from(src, work))
  invisible(dst_vrt)
}

# Write every band of `src` to the raw cube at `dst_vrt`.
.raw_cube_from <- function(src, dst_vrt) {
  meta <- gdal_grid_spec(src)
  ds <- methods::new(gdalraster::GDALRaster, src)
  nb <- ds$getRasterCount()
  bands <- seq_len(nb)
  dtn <- vapply(bands, function(b) ds$getDataTypeName(b), character(1))
  descs <- vapply(bands, function(b) ds$getDescription(b), character(1))
  # each band's own nodata and affine travel into the cube's VRT, so a
  # reader recovers them as from the source
  nodata <- vapply(bands, function(b) as.numeric(ds$getNoDataValue(b)), numeric(1))
  scale <- vapply(bands, function(b) as.numeric(ds$getScale(b)), numeric(1))
  offset <- vapply(bands, function(b) as.numeric(ds$getOffset(b)), numeric(1))
  ds$close()
  grid <- meta$grid
  nx <- grid@dims[["x"]]
  ny <- grid@dims[["y"]]
  # f32 unless a band needs more (Float64, or 32 bits of integer and up)
  bytes <- if (all(.gdal_dtype_map[dtn] %in% .f32_exact_dtypes)) 4L else 8L
  bin <- sub("\\.vrt$", ".bin", dst_vrt, ignore.case = TRUE)
  con <- file(bin, "wb")
  on.exit(close(con), add = TRUE)
  # band-major planes: per band, stream row slabs (raw values; the VRT
  # carries each band's nodata and affine)
  for (b in seq_len(nb)) {
    y0 <- 0L
    while (y0 < ny) {
      rows <- min(512L, ny - y0)
      v <- as.numeric(gdal_read_window(src, b, 0L, y0, nx, rows))
      # gdal_read_window returns [y, x]; raw planes are row-major
      writeBin(as.numeric(t(matrix(v, nrow = rows))), con, size = bytes)
      y0 <- y0 + rows
    }
  }
  gt_csv <- paste(.gdal_num(grid@transform), collapse = ", ")
  xml <- .raw_bsq_vrt_xml(
    basename(bin),
    nx,
    ny,
    gt_csv,
    grid@crs,
    if (bytes == 4L) "Float32" else "Float64",
    nb,
    nodata = nodata,
    descriptions = descs, # QA bands are found BY DESCRIPTION downstream
    scale = ifelse(scale == 1 & (is.na(offset) | offset == 0), NA, scale),
    offset = offset
  )
  writeLines(xml, dst_vrt)
}

# ---------------------------------------------------------------------------
# Raw-BSQ cube format: a band-sequential .bin (exactly the raw store
# payload layout: row-major planes, band-major) beside a
# VRTRawRasterBand .vrt carrying georeference, dtype, nodata and band
# descriptions. Full GDAL interop through the VRT (reads AND update
# writes: the streamed writer daemon works unchanged), while garry's
# reader recognises the shape and bypasses the tile machinery.
# ---------------------------------------------------------------------------

# Parse cache: "path\x1fmtime" -> descriptor list, or FALSE for
# checked-and-not-a-raw-cube.
.raw_vrt_cache <- new.env(parent = emptyenv())

.raw_vrt_info <- function(path) {
  # a /vsi VRT is not a file here: GDAL reads it
  if (!grepl("\\.vrt$", path, ignore.case = TRUE) || !file.exists(path)) {
    return(NULL)
  }
  key <- paste0(path, "\x1f", as.numeric(file.mtime(path)))
  hit <- .raw_vrt_cache[[key]]
  if (!is.null(hit)) {
    return(if (isFALSE(hit)) NULL else hit)
  }
  info <- .raw_vrt_parse(path)
  .raw_vrt_cache[[key]] <- info %||% FALSE
  info
}

# Bytes per sample for a GDAL data-type name.
.gdal_dtype_bytes <- function(dt) {
  b <- c(
    Byte = 1L,
    Int8 = 1L,
    UInt16 = 2L,
    Int16 = 2L,
    UInt32 = 4L,
    Int32 = 4L,
    UInt64 = 8L,
    Int64 = 8L,
    Float32 = 4L,
    Float64 = 8L
  )[dt]
  if (is.na(b)) {
    cli::cli_abort(
      "Unsupported buffer dtype {.val {dt}}.",
      class = c("garry_source_error", "garry_error")
    )
  }
  unname(b)
}

# Build a VRTRawRasterBand dataset XML over a raw band-sequential (BSQ) buffer, so
# GDAL reads it with zero decode. Band b's plane starts at (b-1) * nx * ny * bytes;
# pixels are row-major within it. `src` is the .bin basename, referenced as a
# relativeToVRT sibling (the VRT must be written beside it): GDAL refuses a raw
# band pointing at an arbitrary absolute path unless the source is a sibling/child
# of the VRT (or GDAL_VRT_RAWRASTERBAND_ALLOWED_SOURCE is set), which this
# satisfies rather than loosening the global config.
.raw_bsq_vrt_xml <- function(
  src,
  nx,
  ny,
  gt_csv,
  wkt,
  dtype,
  nbands,
  nodata = NULL,
  descriptions = NULL,
  scale = NULL,
  offset = NULL
) {
  bytes <- .gdal_dtype_bytes(dtype)
  plane <- as.numeric(nx) * as.numeric(ny) * bytes
  # per-band value (a scalar applies to every band); NA = unset
  per_band <- function(v, b) {
    if (!length(v)) NA else if (length(v) == 1L) v[[1L]] else v[[b]]
  }
  bands_xml <- vapply(
    seq_len(nbands),
    function(b) {
      d <- if (b <= length(descriptions)) descriptions[[b]] else ""
      desc <- if (!is.na(d) && nzchar(d)) {
        .glue("\n    <Description>{.xml_escape(d)}</Description>")
      } else {
        ""
      }
      nd <- per_band(nodata, b)
      ndxml <- if (!is.na(nd) || is.nan(nd)) {
        .glue("\n    <NoDataValue>{.gdal_num(nd)}</NoDataValue>")
      } else {
        ""
      }
      sc <- per_band(scale, b)
      of <- per_band(offset, b)
      afxml <- if (!is.na(sc)) {
        .glue(
          "\n    <Offset>{.gdal_num(if (is.na(of)) 0 else of)}</Offset>",
          "\n    <Scale>{.gdal_num(sc)}</Scale>"
        )
      } else {
        ""
      }
      .glue(
        '  <VRTRasterBand dataType="{dtype}" band="{b}" ',
        'subClass="VRTRawRasterBand">{desc}',
        '\n    <SourceFilename relativeToVRT="1">{.xml_escape(src)}</SourceFilename>',
        "\n    <ImageOffset>",
        "{formatC((b - 1) * plane, format = 'f', digits = 0)}</ImageOffset>",
        "\n    <PixelOffset>{bytes}</PixelOffset>",
        "\n    <LineOffset>{as.integer(nx * bytes)}</LineOffset>{ndxml}{afxml}",
        "\n  </VRTRasterBand>"
      )
    },
    ""
  )
  .glue(
    '<VRTDataset rasterXSize="{nx}" rasterYSize="{ny}">',
    "\n  <SRS>{.xml_escape(wkt)}</SRS>\n  <GeoTransform>{gt_csv}</GeoTransform>",
    "\n{paste(bands_xml, collapse = '\n')}\n</VRTDataset>"
  )
}

# Escape text for an XML element body.
.xml_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

# Strict recognition of the .raw_bsq_vrt_xml shape: every band a
# VRTRawRasterBand over ONE relativeToVRT sibling, uniform Float32 or
# Float64, exact BSQ strides, bin present at the implied size. Any
# deviation returns NULL (the GDAL path handles it).
.raw_vrt_parse <- function(path) {
  xml <- paste(readLines(path, warn = FALSE), collapse = "\n")
  if (!grepl('subClass="VRTRawRasterBand"', xml, fixed = TRUE)) {
    return(NULL)
  }
  hdr <- regmatches(
    xml,
    regexec(
      'rasterXSize="(\\d+)"[^>]*rasterYSize="(\\d+)"',
      xml
    )
  )[[1L]]
  if (length(hdr) < 3L) {
    return(NULL)
  }
  nx <- as.integer(hdr[[2L]])
  ny <- as.integer(hdr[[3L]])
  bands <- regmatches(
    xml,
    gregexpr(
      '(?s)<VRTRasterBand.*?</VRTRasterBand>',
      xml,
      perl = TRUE
    )
  )[[1L]]
  if (!length(bands)) {
    return(NULL)
  }
  g1 <- function(b, re) {
    m <- regmatches(b, regexec(re, b, perl = TRUE))[[1L]]
    if (length(m) < 2L) NA_character_ else m[[2L]]
  }
  dt <- vapply(bands, g1, "", 'dataType="([^"]+)"', USE.NAMES = FALSE)
  if (length(unique(dt)) != 1L || !dt[[1L]] %in% c("Float32", "Float64")) {
    return(NULL)
  }
  if (!all(grepl('subClass="VRTRawRasterBand"', bands, fixed = TRUE))) {
    return(NULL)
  }
  src <- vapply(
    bands,
    g1,
    "",
    '<SourceFilename relativeToVRT="1">([^<]+)</SourceFilename>',
    USE.NAMES = FALSE
  )
  if (anyNA(src) || length(unique(src)) != 1L) {
    return(NULL)
  }
  bno <- as.integer(vapply(bands, g1, "", ' band="(\\d+)"', USE.NAMES = FALSE))
  ioff <- as.numeric(vapply(
    bands,
    g1,
    "",
    "<ImageOffset>(\\d+)</ImageOffset>",
    USE.NAMES = FALSE
  ))
  poff <- as.integer(vapply(
    bands,
    g1,
    "",
    "<PixelOffset>(\\d+)</PixelOffset>",
    USE.NAMES = FALSE
  ))
  loff <- as.integer(vapply(
    bands,
    g1,
    "",
    "<LineOffset>(\\d+)</LineOffset>",
    USE.NAMES = FALSE
  ))
  nd <- suppressWarnings(as.numeric(vapply(
    bands,
    g1,
    "",
    "<NoDataValue>([^<]+)</NoDataValue>",
    USE.NAMES = FALSE
  )))
  bytes <- if (dt[[1L]] == "Float32") 4L else 8L
  plane <- as.numeric(nx) * ny * bytes
  nb <- length(bands)
  ok <- !anyNA(bno) &&
    identical(bno, seq_len(nb)) &&
    !anyNA(ioff) &&
    all(ioff == (bno - 1) * plane) &&
    all(poff == bytes) &&
    all(loff == nx * bytes)
  if (!isTRUE(ok)) {
    return(NULL)
  }
  bin <- file.path(dirname(path), src[[1L]])
  if (!file.exists(bin) || file.size(bin) < nb * plane) {
    return(NULL)
  }
  list(
    bin = bin,
    nx = nx,
    ny = ny,
    nb = nb,
    bytes = bytes,
    dtype = if (bytes == 4L) "f32" else "f64",
    nodata = if (length(unique(nd)) == 1L) nd[[1L]] else NA_real_
  )
}

# The fast read: per band, seek to the window's first full-width row,
# read y_size rows in one gulp, column-subset when the window is
# narrower than the raster. Output shapes/dtypes/nodata semantics are
# byte-identical to the GDAL path (the equivalence test holds them
# together).
.raw_vrt_read <- function(
  info,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  nodata,
  out,
  scale = numeric(0),
  offset = numeric(0)
) {
  if (
    x_off < 0 || y_off < 0 || x_size < 1 || y_size < 1 ||
      x_off + x_size > info$nx || y_off + y_size > info$ny
  ) {
    cli::cli_abort(
      "Access window out of range: {x_off},{y_off} {x_size}x{y_size} on a {info$nx}x{info$ny} raw cube."
    )
  }
  con <- file(info$bin, "rb")
  on.exit(close(con))
  es <- info$bytes
  nx <- info$nx
  full <- x_off == 0L && x_size == nx
  nb <- length(band)
  n_px <- as.numeric(y_size) * x_size
  # pure-raw hot path: f32 source, no sentinel to map: the fused-read
  # shape (SI predict): plane-range reads, staying in raw end to end.
  # A partial-width window keeps each full-width row's run of column
  # bytes, so no numeric round-trip either way.
  if (
    out == "raw_f32" && es == 4L && length(nodata) != 1L && length(scale) != 1L
  ) {
    parts <- vector("list", nb)
    for (k in seq_len(nb)) {
      seek(
        con,
        ((band[[k]] - 1) * as.numeric(nx) * info$ny + as.numeric(y_off) * nx) *
          4
      )
      p <- readBin(con, "raw", n = as.numeric(y_size) * nx * 4)
      parts[[k]] <- if (full) {
        p
      } else {
        .Call("garry_raw_columns", p, nx * 4, x_off * 4, x_size * 4, PACKAGE = "garry")
      }
    }
    v <- if (nb == 1L) parts[[1L]] else do.call(c, parts)
    if (nb == 1L) {
      return(structure(v, gdim = c(y_size, x_size), gdt = "f32"))
    }
    return(structure(v, gdim = as.integer(c(nb, y_size, x_size)), gdt = "f32"))
  }
  # numeric path (matrix out, f64, sentinel mapping, partial width)
  v <- numeric(nb * n_px)
  for (k in seq_len(nb)) {
    seek(
      con,
      ((band[[k]] - 1) * as.numeric(nx) * info$ny + as.numeric(y_off) * nx) * es
    )
    p <- readBin(con, "numeric", n = as.numeric(y_size) * nx, size = es)
    if (!full) {
      # row-major rows: as an (nx x y_size) matrix each COLUMN is one
      # image row; subsetting its rows takes the window's columns, and
      # flattening back is row-major again
      p <- as.numeric(matrix(p, nrow = nx)[(x_off + 1L):(x_off + x_size), , drop = FALSE])
    }
    v[(k - 1) * n_px + seq_len(n_px)] <- p
  }
  .gdal_finish_planes(v, nb, y_size, x_size, scale, offset, out, nodata)
}

# Reverse dtype map for writing.
.gdal_dtype_rev <- c(
  u8 = "Byte",
  i8 = "Int8",
  u16 = "UInt16",
  i16 = "Int16",
  u32 = "UInt32",
  i32 = "Int32",
  u64 = "UInt64",
  i64 = "Int64",
  f32 = "Float32",
  f64 = "Float64"
)

# Can a band of this dtype hold `v`? GDAL rounds or clamps a nodata value
# its band cannot, and then rewrites every source cell equal to the result.
.dtype_holds <- function(dtype, v) {
  if (length(v) != 1L) {
    return(FALSE)
  }
  if (.dtype_family(dtype) == "float") {
    return(dtype == "f64" || isTRUE(abs(v) <= 3.4028235e38) || is.nan(v))
  }
  lo <- if (.dtype_family(dtype) == "int") -2^(.dtype_width(dtype) - 1L) else 0
  !is.nan(v) && v == round(v) && v >= lo && v < lo + 2^.dtype_width(dtype)
}

# The arguments that mark the cells a warp of a `dtype` band with sentinel
# `nodata` leaves empty: that sentinel where the band holds it, else NaN
# in a float band. An integer band has no spare value, so it widens
# and takes one past the source's range: resampling still rounds as for an
# integer band, and a read gives the cell back as NaN.
.warp_dst_nodata <- function(dtype, nodata) {
  if (.dtype_holds(dtype, nodata)) {
    return(c("-dstnodata", .gdal_num(nodata)))
  }
  if (.dtype_family(dtype) == "float") {
    return(c("-dstnodata", "nan"))
  }
  wide <- .warp_wide_type[[dtype]]
  c("-ot", wide, "-dstnodata", .gdal_num(.warp_wide_nodata[[wide]]))
}

# A 64-bit source has no wider integer; reads hold it in doubles anyway.
.warp_wide_type <- c(
  u8 = "Int16",
  i8 = "Int16",
  u16 = "Int32",
  i16 = "Int32",
  u32 = "Int64",
  i32 = "Int64",
  u64 = "Float64",
  i64 = "Float64"
)
.warp_wide_nodata <- c(Int16 = -2^15, Int32 = -2^31, Int64 = -2^40, Float64 = NaN)

#' Build a warped VRT of a source onto an exact target grid.
#'
#' Delegates every pixel of cross-CRS math to the GDAL warper:
#' `-te`/`-ts` pin the output grid exactly to `target_grid`. GDAL's default
#' tolerance applies, 0.125 source pixels, or none under
#' `garry.warp_exact = TRUE`.
#' A source nodata goes to the warper as `-srcnodata`, so it never enters
#' resampling. Area outside the source footprint reads as nodata
#' (`.warp_dst_nodata()`).
#'
#' @param src_path Source path/VSI URL. One source: gdalwarp writes a
#'   VRT from a single input only. A multi-path source node is read by
#'   `gdal_warp_window()` instead.
#' @param band 1-based source band (the VRT has this single band).
#' @param target_grid `GridSpec` to warp onto.
#' @param resampling GDAL resampling method name.
#' @param src_nodata Source sentinel (length 0 or 1), from the SourceNode.
#' @param open_options GDAL open options of the source ("KEY=VALUE"). The
#'   VRT records them, so every read of it opens the same source.
#' @param alike What makes sources warp alike: two sources with the same
#'   `alike` differ only in their name, so the second takes the first's VRT
#'   with its source renamed and is never opened here. It must cover what
#'   the VRT takes from the file, its type and row order among them
#'   (`.warp_read_plan()`). `NULL` builds.
#' @return Path to the VRT file (in `tempdir()`).
#' @keywords internal
gdal_warp_vrt <- function(
  src_path,
  band,
  target_grid,
  resampling,
  src_nodata = numeric(0),
  open_options = character(0),
  alike = NULL
) {
  if (length(src_path) != 1L) {
    cli::cli_abort("gdal_warp_vrt() takes one source; several are read by gdal_warp_window().")
  }
  key <- .warp_vrt_key(alike, band, target_grid, resampling, src_nodata, open_options)
  named <- .xml_escape(.gdal_href(src_path))
  memo <- .gdal_cache$warp_vrt
  hit <- if (!is.null(key)) memo[[key]]
  if (!is.null(hit)) {
    vrt <- .warp_vrt_file(hit$dst)
    writeLines(gsub(hit$named, named, hit$xml, fixed = TRUE), vrt)
    return(vrt)
  }
  args <- c(
    "-of",
    "VRT",
    "-te",
    .gdal_num(target_grid@extent),
    "-ts",
    target_grid@dims[["x"]],
    target_grid@dims[["y"]],
    "-r",
    resampling,
    as.vector(rbind("-b", band))
  )
  if (isTRUE(garry_opt("warp_exact"))) {
    args <- c(args, "-et", "0")
  }
  if (length(src_nodata) == 1L) {
    # The node's sentinel, whether the file declares it or the user did:
    # the warper must leave it out of resampling.
    args <- c(args, "-srcnodata", .gdal_num(src_nodata))
  }
  # through the cached handle: only a dataset carries open options to the
  # warper, and the handle's open has the remote hygiene
  ds <- .gdal_handle(src_path, open_options)
  dst <- .warp_dst_nodata(.gdal_band_dtype(ds, band[[1L]]), src_nodata)
  args <- c(args, dst)
  own <- ds$getNoDataValue(band[[1L]])
  if (.mosaic_source(src_path, open_options) && .nodata_replaces(own, src_nodata)) {
    where <- .url_scrub(src_path)
    cli::cli_abort(c(
      "Cannot warp {.path {where}} under nodata {src_nodata}: its tiles declare {own}.",
      "i" = "The warper would take that value, and every gap of the mosaic, as data. Leave {.arg nodata} unset."
    ), class = c("garry_source_error", "garry_error"))
  }
  vrt <- .warp_vrt_file(dst)
  gdalraster::warp(
    list(ds),
    vrt,
    t_srs = target_grid@crs,
    cl_arg = args,
    quiet = TRUE
  )
  xml <- readLines(vrt, warn = FALSE)
  # A source named more than once, or relative to the VRT, is not a rename.
  if (!is.null(key) && sum(lengths(regmatches(xml, gregexpr(named, xml, fixed = TRUE)))) == 1L) {
    if (length(memo) >= .gti_meta_max) {
      rm(list = ls(memo, all.names = TRUE), envir = memo)
    }
    memo[[key]] <- list(named = named, xml = xml, dst = dst)
  }
  vrt
}

# A warped VRT's file, where `dst` is its .warp_dst_nodata(). One that widens
# its band to Int64 is named for it, so every process that opens it knows the
# type is garry's own (.gdal_int64_noted()).
.warp_vrt_file <- function(dst) {
  wide <- identical(dst[1:2], c("-ot", "Int64"))
  tempfile(if (wide) .warp_int64_prefix else "file", fileext = ".vrt")
}

# What a warped VRT is remembered under: see gdal_warp_vrt()'s `alike`.
.warp_vrt_key <- function(alike, band, target_grid, resampling, src_nodata, open_options) {
  if (!is.null(alike) && !length(open_options)) {
    exact <- isTRUE(garry_opt("warp_exact"))
    rlang::hash(list(alike, band, target_grid, resampling, src_nodata, exact))
  }
}

#' GDAL runtime version as an integer `GDAL_VERSION_NUM` (adapter).
#'
#' `MAJOR*1000000 + MINOR*10000 + REV*100`, so 3.9.0 is `3090000`. garry
#' needs >= 3.9 for the GTI (GDAL Tile Index) mosaic driver that backs
#' `lazy_dataset()`.
#'
#' @return Integer version number.
#' @keywords internal
gdal_version_num <- function() {
  as.integer(gdalraster::gdal_version()[[2L]])
}

#' GDAL runtime version as a human string (adapter).
#' @return Character, e.g. `"GDAL 3.9.0, released ..."`.
#' @keywords internal
gdal_version_str <- function() gdalraster::gdal_version()[[1L]]

# The footprint of `path` on `grid`'s pixels: the columns and rows
# c(c0, r0, c1, r1) (end-exclusive) its extent covers, densified along
# its edges (curved reprojections bulge between corners) and two pixels
# wider each side; NULL when the extent has no finite image on the grid, or
# crosses the antimeridian there, which transform_bounds() gives as xmax < xmin
# and one box cannot hold.
gdal_footprint_px <- function(path, grid) {
  ds <- .gdal_handle(path)
  gt <- ds$getGeoTransform()
  xs <- gt[[1L]] + c(0, ds$getRasterXSize()) * gt[[2L]]
  ys <- gt[[4L]] + c(0, ds$getRasterYSize()) * gt[[6L]]
  e <- c(min(xs), min(ys), max(xs), max(ys))
  b <- gdalraster::transform_bounds(e, ds$getProjection(), grid@crs, densify_pts = 1001L)
  if (!all(is.finite(b)) || b[[3L]] < b[[1L]]) {
    return(NULL)
  }
  tt <- grid@transform
  c(
    floor((b[[1L]] - tt[[1L]]) / tt[[2L]]) - 2,
    floor((tt[[4L]] - b[[4L]]) / -tt[[6L]]) - 2,
    ceiling((b[[3L]] - tt[[1L]]) / tt[[2L]]) + 2,
    ceiling((tt[[4L]] - b[[2L]]) / -tt[[6L]]) + 2
  )
}

#' A lookup-table VRT decoding an 8-bit coded raster (adapter).
#'
#' Every band of `src` becomes a Float32 band whose ComplexSource maps
#' each code through `table` (`<LUT>`), with `nodata` masked (`<NODATA>`)
#' and NaN as the band's nodata: any GDAL read, warp or resampling of
#' the VRT sees decoded values, and averaging averages them, the order a
#' nonlinear code needs. The XML is written directly (no
#' `gdalbuildvrt`, which refuses south-up sources); the geotransform,
#' CRS and band descriptions are the source's. The read path for every
#' source [lazy_dataset()] decodes; an aligned read applies the same
#' table itself (`.gdal_read_decoded()`).
#'
#' @param vrt Output VRT path.
#' @param src The coded raster (Byte or Int8 bands).
#' @param lo The code of `table[[1L]]`.
#' @param table Decoded value of each code from `lo`; NaN entries (the
#'   nodata code) are left out of the LUT.
#' @param nodata Length-0 or length-1 code to mask.
#' @return `vrt`.
#' @keywords internal
gdal_decode_vrt <- function(vrt, src, lo, table, nodata = numeric(0)) {
  ds <- .gdal_handle(src)
  nx <- ds$getRasterXSize()
  ny <- ds$getRasterYSize()
  codes <- lo + seq_along(table) - 1L
  ok <- !is.nan(table)
  lut <- paste0(codes[ok], ":", .gdal_num(table[ok]), collapse = ",")
  href <- .xml_escape(
    if (file.exists(src)) normalizePath(src) else .gdal_href(src)
  )
  nd <- if (length(nodata) == 1L) {
    .glue("<NODATA>{.gdal_num(nodata)}</NODATA>")
  } else {
    ""
  }
  bands <- vapply(
    seq_len(ds$getRasterCount()),
    function(b) {
      desc <- .xml_escape(ds$getDescription(b))
      # the codes at full resolution only: GDAL would otherwise read an
      # overview's resampled codes for a coarse read
      .glue(
        '  <VRTRasterBand dataType="Float32" band="{b}">',
        "<Description>{desc}</Description>",
        "<NoDataValue>nan</NoDataValue>",
        "<ComplexSource>",
        '<SourceFilename relativeToVRT="0">{href}</SourceFilename>',
        '<OpenOptions><OOI key="OVERVIEW_LEVEL">NONE</OOI></OpenOptions>',
        "<SourceBand>{b}</SourceBand>",
        '<SrcRect xOff="0" yOff="0" xSize="{nx}" ySize="{ny}" />',
        '<DstRect xOff="0" yOff="0" xSize="{nx}" ySize="{ny}" />',
        "{nd}<LUT>{lut}</LUT>",
        "</ComplexSource></VRTRasterBand>"
      )
    },
    character(1)
  )
  gt <- paste(.gdal_num(ds$getGeoTransform()), collapse = ", ")
  writeLines(
    c(
      .glue('<VRTDataset rasterXSize="{nx}" rasterYSize="{ny}">'),
      .glue("  <SRS>{.xml_escape(ds$getProjection())}</SRS>"),
      .glue("  <GeoTransform>{gt}</GeoTransform>"),
      bands,
      "</VRTDataset>"
    ),
    vrt
  )
  vrt
}

# The nodata value each band of `path` declares (NA for none).
gdal_band_nodata <- function(path) {
  ds <- .gdal_handle(path)
  vapply(
    seq_len(ds$getRasterCount()),
    function(b) as.numeric(ds$getNoDataValue(b)),
    numeric(1)
  )
}

# The GDAL data type of each band of `path`.
gdal_band_types <- function(path) {
  ds <- .gdal_handle(path)
  vapply(seq_len(ds$getRasterCount()), function(b) ds$getDataTypeName(b), "")
}

# The scale and offset each band of `path` declares, one row a band (NA
# for none).
gdal_band_affine <- function(path) {
  ds <- .gdal_handle(path)
  t(vapply(
    seq_len(ds$getRasterCount()),
    function(b) c(ds$getScale(b), ds$getOffset(b)),
    numeric(2)
  ))
}

# `path` as a VRT declaring no nodata, for a node whose given `nodata`
# replaces the file's own: a plain read masks a band's declared sentinel
# whatever the node says, so the file's sentinel must stop being one for
# its cells to read as data. One file per source, so bands stay one source.
gdal_unmasked_vrt <- function(path) {
  src <- if (file.exists(path)) normalizePath(path) else .gdal_href(path)
  key <- rlang::hash(list(src, .gdal_local_stamp(src)))
  vrt <- file.path(tempdir(), .glue("garry-unmasked-{key}.vrt"))
  if (!file.exists(vrt)) {
    gdalraster::translate(
      .gdal_handle(src),
      vrt,
      cl_arg = c("-of", "VRT", "-a_nodata", "none"),
      quiet = TRUE
    )
  }
  vrt
}

#' Mosaic already-grid-aligned rasters into a VRT (adapter).
#'
#' `gdalbuildvrt` of same-grid single-band rasters: overlapping pixels take the
#' LAST input, so pass `files` in ascending priority (latest datetime last, to
#' match the highest-on-top overlap rule). Used to assemble multi-tile
#' mosaics (e.g. the file form of [lazy_dataset()]).
#'
#' `gdalbuildvrt` takes only north-up sources in one projection and
#' SKIPS, with a warning, any other: a tile stored south-up (positive
#' north-south pixel size; every AEF tile, seen 2026-09-25) or a tile
#' in the neighbouring UTM zone (ESD tiles on the MGRS grid, which
#' overlaps a zone boundary). A skipped tile would be a hole, or with
#' every tile skipped no mosaic at all, so a build that lost a source is
#' an error here. It also averages unequal resolutions and places a tile
#' off the first one's pixels by resampling. Sources like these do not
#' belong in a mosaic (`.mosaicable()`): the file form of [lazy_dataset()]
#' keeps them as a multi-path source node and the warper reads them
#' together (`gdal_warp_window()`).
#'
#' @param dst Output VRT path.
#' @param files Grid-aligned input rasters, low-to-high priority.
#' @return `dst`.
#' @keywords internal
gdal_mosaic_vrt <- function(dst, files) {
  do_build <- function() {
    gdalraster::buildVRT(dst, files, quiet = TRUE)
  }
  if (any(.gdal_is_remote(files))) {
    .gdal_quiet_remote(do_build())
  } else {
    do_build()
  }
  # one <SourceFilename> per band per source: count distinct sources
  xml <- paste(readLines(dst, warn = FALSE), collapse = "\n")
  srcs <- regmatches(xml, gregexpr("<SourceFilename[^>]*>[^<]*</SourceFilename>", xml))[[1L]]
  n_in <- length(unique(sub("^<SourceFilename[^>]*>([^<]*)</SourceFilename>$", "\\1", srcs)))
  if (n_in < length(unique(files))) {
    unlink(dst)
    kept <- basename(sub("^<SourceFilename[^>]*>([^<]*)</SourceFilename>$", "\\1", srcs))
    gone <- .url_scrub(setdiff(basename(files), kept))
    cli::cli_abort(c(
      "buildVRT mosaic took {n_in} of {length(files)} source{?s}.",
      "x" = "It skipped {.file {gone}}: see the GDAL warnings."
    ))
  }
  dst
}

# Header probes of several sources: geotransform, projection, size, and
# what each band declares.
.source_probes <- function(files) {
  lapply(files, function(f) {
    ds <- .gdal_handle(f)
    list(gt = ds$getGeoTransform(), srs = ds$getProjection(),
         nx = ds$getRasterXSize(), ny = ds$getRasterYSize(),
         nb = ds$getRasterCount(), dims = .gdal_band_dims(ds),
         types = gdal_band_types(f), nodata = gdal_band_nodata(f),
         affine = gdal_band_affine(f))
  })
}

# Which sources, of those in the first one's projection, miss its pixel
# lattice: another resolution, or an origin off its pixels.
.off_lattice <- function(probes) {
  ref <- probes[[1L]]
  rx <- ref$gt[[2L]]
  ry <- abs(ref$gt[[6L]])
  on_it <- function(p) {
    abs(p$nx * (p$gt[[2L]] / rx - 1)) < .rio_align_tol &&
      abs(p$ny * (abs(p$gt[[6L]]) / ry - 1)) < .rio_align_tol &&
      .rio_near_int((p$gt[[1L]] - ref$gt[[1L]]) / rx) &&
      .rio_near_int((p$gt[[4L]] - ref$gt[[4L]]) / ry)
  }
  which(vapply(probes, function(p) crs_equal(p$srs, ref$srs) && !on_it(p), NA))
}

# Do these sources leave a hole in their bounding box? Their edges cut the
# box into rectangles, each one wholly inside a source or wholly outside.
.tile_gaps <- function(probes) {
  box <- t(vapply(probes, function(p) {
    y <- p$gt[[4L]] + c(0, p$ny * p$gt[[6L]])
    c(p$gt[[1L]], p$gt[[1L]] + p$nx * p$gt[[2L]], min(y), max(y))
  }, numeric(4)))
  xs <- sort(unique(c(box[, 1:2])))
  ys <- sort(unique(c(box[, 3:4])))
  covered <- matrix(FALSE, length(ys) - 1L, length(xs) - 1L)
  for (i in seq_len(nrow(box))) {
    rows <- ys[-length(ys)] >= box[i, 3L] & ys[-1L] <= box[i, 4L]
    cols <- xs[-length(xs)] >= box[i, 1L] & xs[-1L] <= box[i, 2L]
    covered[rows, cols] <- TRUE
  }
  !all(covered)
}

# Can gdalbuildvrt mosaic these sources: all north-up in one projection,
# on one pixel lattice, and with a sentinel for the VRT's gaps if they
# leave any: with none, a gap reads as 0, indistinguishable from data.
.mosaicable <- function(probes) {
  ref <- probes[[1L]]$srs
  all(vapply(probes, function(p) {
    p$gt[[6L]] < 0 && p$gt[[3L]] == 0 && p$gt[[5L]] == 0 &&
      crs_equal(p$srs, ref)
  }, NA)) &&
    !length(.off_lattice(probes)) &&
    !(anyNA(probes[[1L]]$nodata) && .tile_gaps(probes))
}

# Does a given `nodata` replace the sentinel the file declares (`own`)?
# NaN is nodata in every read, so a file's NaN is not replaced.
.nodata_replaces <- function(own, nodata) {
  length(own) == 1L &&
    !is.na(own) &&
    length(nodata) == 1L &&
    !isTRUE(all.equal(own, nodata))
}

# A source GDAL assembles from tiles, or that open options select from: a
# path alone cannot name it, and its mosaic is built on each tile's own
# sentinel, whose value its gaps read as too.
.mosaic_source <- function(path, open_options) {
  length(open_options) > 0L || grepl("^GTI:|\\.gti($|\\.)", path)
}

# What a node reads for a given `nodata`: its own path, or that path with
# the sentinel `nodata` replaces undeclared (gdal_unmasked_vrt()). Several
# sources need neither, the warper takes the node's sentinel alone, and a
# tile index cannot be: a plain read of it masks its tiles' sentinel too.
.source_for_nodata <- function(path, own, nodata, open_options = character(0)) {
  if (
    length(path) != 1L ||
      .mosaic_source(path, open_options) ||
      !.nodata_replaces(own, nodata)
  ) {
    return(path)
  }
  gdal_unmasked_vrt(path)
}

# The planning grid of a multi-path source node: the first source's
# projection, resolution and type, over the union of every source's
# footprint (a footprint in another projection is transformed), snapped
# outward to the first source's lattice and north-up. Chunking and the
# read plan run on it; the warper serves each read from all sources.
.multi_source_meta <- function(files, probes) {
  m1 <- gdal_grid_spec(files[[1L]])
  g1 <- m1$grid
  gt <- g1@transform
  res <- c(gt[[2L]], abs(gt[[6L]]))
  exts <- lapply(probes, function(p) {
    e <- c(p$gt[[1L]], p$gt[[4L]] + p$ny * p$gt[[6L]], p$gt[[1L]] + p$nx * p$gt[[2L]], p$gt[[4L]])
    e <- c(min(e[c(1L, 3L)]), min(e[c(2L, 4L)]), max(e[c(1L, 3L)]), max(e[c(2L, 4L)]))
    if (crs_equal(p$srs, probes[[1L]]$srs)) {
      e
    } else {
      gdalraster::transform_bounds(e, p$srs, probes[[1L]]$srs)
    }
  })
  u <- c(min(vapply(exts, `[[`, 0, 1L)), min(vapply(exts, `[[`, 0, 2L)),
         max(vapply(exts, `[[`, 0, 3L)), max(vapply(exts, `[[`, 0, 4L)))
  x0 <- gt[[1L]]; y0 <- gt[[4L]]
  te <- c(x0 + floor((u[[1L]] - x0) / res[[1L]]) * res[[1L]],
          y0 - ceiling((y0 - u[[2L]]) / res[[2L]]) * res[[2L]],
          x0 + ceiling((u[[3L]] - x0) / res[[1L]]) * res[[1L]],
          y0 - floor((y0 - u[[4L]]) / res[[2L]]) * res[[2L]])
  m1$grid <- grid_spec(g1@crs, extent = te, res = res, dtype = g1@dtype)
  m1
}

#' Create an output raster for a grid.
#'
#' A single non-spatial dim ("t" or "band") maps to bands; more than
#' one is an error. A `.tif` destination writes a tiled GTiff; a
#' `.vrt` destination writes a raw-BSQ cube (`.bin` + sibling
#' `VRTRawRasterBand` VRT: the intermediate format whose reads bypass
#' GDAL's tile machinery; see [stage_raw_cube()]).
#'
#' @param path Destination path.
#' @param grid Output `GridSpec`.
#' @param nodata Optional sentinel to record in metadata (all bands).
#' @param options GTiff creation options. `NULL` (default) uses tiled DEFLATE
#'   (`TILED=YES`, 256x256 blocks, `BIGTIFF=IF_SAFER`) plus `INTERLEAVE=BAND`
#'   for multi-band grids. Band interleave matters: GDAL's GTiff defaults
#'   (pixel interleave, full-width 1-row strips) make every later per-band
#'   read decompress ALL bands of each strip, which amplifies read cost by
#'   the band count on files garry itself wrote.
#' @param band_names Optional character vector of band descriptions, in band
#'   order; written as each band's GDAL description (shows in `gdalinfo`).
#' @param dtype Optional dtype override for the created file (else the
#'   grid's dtype).
#' @param scale,offset Optional band scale/offset metadata written on every
#'   band, so readers (QGIS, GDAL, `scale = TRUE` reads) recover
#'   `stored * scale + offset`.
#' @return An open dataset object; the caller closes it with
#'   `gdal_close_output()`, which reports a failed close.
#' @keywords internal
gdal_create_output <- function(
  path,
  grid,
  nodata = numeric(0),
  options = NULL,
  band_names = NULL,
  dtype = NULL,
  scale = numeric(0),
  offset = numeric(0)
) {
  .gdal_handle_drop(path) # a cached reader would serve the old file
  if (!is.null(dtype)) {
    grid <- .grid_retype(grid, dtype)
  }
  dt <- unname(.gdal_dtype_rev[grid@dtype])
  if (is.na(dt)) {
    cli::cli_abort(c(
      "cannot write dtype {.val {grid@dtype}} to a raster file.",
      "i" = "Pass a numeric {.arg dtype} to the write."
    ))
  }
  outer <- .grid_outer(grid)
  if (length(outer) > 1L) {
    cli::cli_abort(
      "cannot write a grid with more than one non-spatial dim ({names(outer)})"
    )
  }
  n_bands <- if (length(outer) == 1L) as.integer(outer[[1L]]) else 1L
  if (length(band_names) && length(band_names) != n_bands) {
    cli::cli_abort(
      "{.arg band_names} names {length(band_names)} band{?s}; the output has {n_bands}.",
      class = c("garry_write_error", "garry_error")
    )
  }
  # A ".vrt" destination writes a raw-BSQ cube (.bin + sibling VRT)
  # instead of a GTiff: the intermediate format whose reads bypass the
  # tile machinery (~9x on multi-band windows). Update-writes go
  # through the VRT, so the streamed writer daemon works unchanged.
  if (grepl("\\.vrt$", path, ignore.case = TRUE)) {
    if (length(options)) {
      cli::cli_abort("{.arg options} do not apply to a {.path .vrt} raw cube.")
    }
    return(.raw_cube_create(path, grid, n_bands, nodata, band_names, scale, offset))
  }
  ds <- gdalraster::create(
    "GTiff",
    path,
    grid@dims[["x"]],
    grid@dims[["y"]],
    n_bands,
    dt,
    options = .gtiff_options(options, n_bands),
    return_obj = TRUE
  )
  # each setter reports failure by its value: an output that lost its
  # georeference or sentinel reads back as a different raster
  set <- function(ok, what) {
    if (!isTRUE(ok)) {
      cli::cli_abort(
        "cannot set the {what} of {.path {path}}.",
        class = c("garry_write_error", "garry_error")
      )
    }
  }
  set(ds$setGeoTransform(grid@transform), "geotransform")
  set(ds$setProjection(grid@crs), "projection")
  # NaN needs no declaring: it is the nodata of a float band already
  if (length(nodata) == 1L && !is.nan(nodata)) {
    for (b in seq_len(n_bands)) {
      set(ds$setNoDataValue(b, nodata), "nodata value")
    }
  }
  if (length(scale) == 1L) {
    for (b in seq_len(n_bands)) {
      set(ds$setScale(b, scale), "scale")
      set(ds$setOffset(b, if (length(offset) == 1L) offset else 0), "offset")
    }
  }
  for (b in seq_along(band_names)) {
    if (nzchar(band_names[[b]])) ds$setDescription(b, band_names[[b]])
  }
  ds
}

# A GTiff's creation options: `options`, or the default. NUM_THREADS parallelises
# per-tile DEFLATE inside the (single) writer daemon: the streamed-write flush of
# a 64-band AEF cube was a 57 s single-threaded backlog after the drain
# (2026-08-12). Tiles compress independently, so output bytes are unchanged.
.gtiff_options <- function(options, n_bands) {
  if (is.null(options)) {
    options <- c(
      "COMPRESS=DEFLATE",
      "TILED=YES",
      "BLOCKXSIZE=256",
      "BLOCKYSIZE=256",
      "BIGTIFF=IF_SAFER",
      "NUM_THREADS=ALL_CPUS"
    )
    if (n_bands > 1L) options <- c(options, "INTERLEAVE=BAND")
  } else if (!any(grepl("^NUM_THREADS=", options, ignore.case = TRUE))) {
    # user options keep the threaded compression unless they set it
    options <- c(options, "NUM_THREADS=ALL_CPUS")
  }
  options
}

# Copy bands of one file to a new GTiff, its cells as they are, decoding and
# compressing on every core.
gdal_copy_gtiff <- function(src, path, band, nodata, options, band_names) {
  .gdal_handle_drop(path)
  restore <- .gdal_threads_all(src)
  on.exit(restore(), add = TRUE)
  cl <- c(
    "-q", "-of", "GTiff", "-mask", "none",
    "-a_nodata", if (length(nodata)) .gdal_num(nodata) else "none",
    as.vector(rbind("-b", band)),
    as.vector(rbind("-co", .gtiff_options(options, length(band))))
  )
  res <- .gdal_attempt(gdal_translate_file(src, path, cl))
  why <- c(res$failed, if (file.exists(path)) .gtiff_incomplete(path) else "GDAL wrote no file")
  if (length(why)) {
    cli::cli_abort(
      c("could not copy {.path {src}} to {.path {path}}.", "x" = "{why[[1L]]}"),
      class = c("garry_write_error", "garry_error")
    )
  }
  if (any(nzchar(band_names))) {
    ds <- methods::new(gdalraster::GDALRaster, path, FALSE)
    for (b in seq_along(band_names)) {
      if (nzchar(band_names[[b]])) ds$setDescription(b, band_names[[b]])
    }
    gdal_close_output(ds, path)
  }
  invisible(path)
}

# A source on `grid`'s own pixels written as an f32 plane file, or FALSE for
# the warper. A translate reads the window with no warper and keeps the bytes
# out of R: on an aligned file the warper costs 2.4x, and an R vector a full
# gc a fetch. ENVI's raw band is the plane as a warp leaves it, but for the
# sentinel, which a translate keeps as a value and garry_bin_nan folds. The
# warper masks a float sentinel within a tolerance, so those keep the warper.
gdal_translate_plane <- function(src, band, grid, resampling, nodata, bin) {
  spec <- .rio_direct_spec(src, grid, resampling, band = band, nodata = nodata)
  if (is.null(spec)) {
    return(FALSE)
  }
  # the block cache this file fills must not outlive the fetch
  on.exit(.gdal_handle_drop(src), add = TRUE)
  ds <- .gdal_handle(src)
  sentinel <- if (length(nodata)) nodata else ds$getNoDataValue(band)
  if (
    spec$flip ||
      spec$fx != 1L ||
      spec$fy != 1L ||
      spec$resamp != "NEAREST" ||
      (!is.na(sentinel) && startsWith(ds$getDataTypeName(band), "Float"))
  ) {
    return(FALSE)
  }
  nx <- grid@dims[["x"]]
  ny <- grid@dims[["y"]]
  sidecars <- c(sub("\\.bin$", ".hdr", bin), paste0(bin, ".aux.xml"))
  done <- FALSE
  on.exit(unlink(c(sidecars, if (!done) bin)), add = TRUE)
  cl <- c(
    "-q", "-of", "ENVI", "-ot", "Float32", "-b", band,
    "-srcwin", spec$x_off, spec$y_off, nx, ny
  )
  # ENVI reopens what it wrote and must see the header beside it, which a
  # daemon's GDAL config hides; the open source handle needs no listing.
  prev <- .gdal_config_prev("GDAL_DISABLE_READDIR_ON_OPEN")
  gdalraster::set_config_option("GDAL_DISABLE_READDIR_ON_OPEN", "NO")
  on.exit(gdalraster::set_config_option("GDAL_DISABLE_READDIR_ON_OPEN", prev), add = TRUE)
  .gdal_with_retry(
    function() gdal_translate_file(ds, bin, cl),
    what = "slice read",
    src = src
  )
  if (!identical(file.size(bin), 4 * as.numeric(nx) * ny)) {
    where <- .url_scrub(src)
    cli::cli_abort(
      "translating {.path {where}} left {file.size(bin)} bytes of a {nx} x {ny} f32 plane.",
      class = c("garry_read_error", "garry_error")
    )
  }
  if (!is.na(sentinel)) {
    .Call("garry_bin_nan", bin, as.numeric(sentinel), PACKAGE = "garry")
  }
  done <- TRUE
  TRUE
}

#' Write a garry-oriented matrix into an open output dataset.
#'
#' NaN cells are converted back to the sink `nodata` value when given;
#' writing NaN into an integer band without a sentinel is an error.
#'
#' @param ds Open dataset from [gdal_create_output()].
#' @param x_off,y_off 0-based destination offsets.
#' @param m `[y, x]` matrix.
#' @param dtype Output dtype (for the NaN check).
#' @param nodata Optional sentinel for NaN demotion.
#' @param band 1-based destination band.
#' @param plane For a rank-3 `(band, y, x)` raw store payload, the
#'   1-based plane to write (taken by byte offset, no copy of the rest).
#' @return Invisibly, `NULL`.
#' @keywords internal
gdal_write_window <- function(
  ds,
  x_off,
  y_off,
  m,
  dtype,
  nodata = numeric(0),
  band = 1L,
  plane = 1L
) {
  w <- .write_vec(m, dtype, nodata, plane)
  .gdal_write(ds, as.integer(band), x_off, y_off, w$nc, w$nr, w$v)
  invisible(NULL)
}

# Run a GDAL call and collect what GDAL reported failed. A GDAL error
# reaches R only through the process's error handler, and a daemon
# discards what it says: gdalraster's handler alerts through cli, while
# sf's and terra's, when loaded, replace it and warn. It runs inside
# GDAL's stack, so this only records. `failed` lists GDAL's reports and
# then the call's error, the first being the nearest to the cause, with
# signed URLs scrubbed; `value` is the call's value or that error. A
# report naming a signed URL reaches the session afterwards without its
# token, as a message.
.gdal_attempt <- function(expr) {
  failed <- character(0)
  held <- character(0)
  listen <- function(cnd) {
    said <- trimws(cli::ansi_strip(conditionMessage(cnd)))
    if (grepl("GDAL (FAILURE|[Ee]rror)|error occurred during GDAL", said)) {
      failed <<- c(failed, .url_scrub(sub("^.*GDAL FAILURE [0-9]+: ", "", said)))
    }
    clean <- .url_scrub(said)
    if (!identical(clean, said)) {
      held <<- c(held, clean)
      invokeRestart(if (inherits(cnd, "warning")) "muffleWarning" else "muffleMessage")
    }
  }
  value <- tryCatch(
    withCallingHandlers(expr, message = listen, warning = listen),
    error = function(e) {
      failed <<- c(failed, .url_scrub(conditionMessage(e)))
      e
    }
  )
  lapply(held, message)
  list(value = value, failed = failed)
}

# Drop the query string of every URL in `x`: a signed URL's holds its
# token, and GDAL repeats the filename in its own reports.
.url_scrub <- function(x) {
  gsub("(https?://[^?[:space:]'\"]*)[?][^[:space:]'\"]*", "\\1", x)
}

# One band window of an output. GTiff's threaded compression reports a
# failed tile only through GDAL's error handler: write() returns normally
# and a reopened file keeps the tile's empty block, so the handler is the
# only witness, and the failure stops the write here, not at the close.
.gdal_write <- function(ds, band, x_off, y_off, nc, nr, v) {
  res <- .gdal_attempt(ds$write(band, x_off, y_off, nc, nr, v))
  if (length(res$failed)) {
    cli::cli_abort(
      c("writing {.path {ds$getFilename()}} failed.", "x" = "{res$failed[[1L]]}"),
      class = c("garry_write_error", "garry_error")
    )
  }
  invisible(NULL)
}

# The byte a GTiff's image data runs to, from its first directory: the
# largest offset + byte count of its tiles or strips. Unsigned values
# of 1 to 8 bytes, classic or BigTIFF, in either byte order. A short read
# past the end of a truncated file errors or warns here.
.gtiff_data_end <- function(path) {
  con <- file(path, "rb")
  on.exit(close(con))
  endian <- if (identical(readBin(con, "raw", 2L), charToRaw("II"))) "little" else "big"
  uint <- function(n, size) {
    if (size <= 2L) {
      return(readBin(con, "integer", n, size, signed = FALSE, endian = endian))
    }
    w <- as.numeric(readBin(con, "integer", n * size %/% 4L, 4L, endian = endian))
    w[is.na(w)] <- -2^31 # the one bit pattern R reads as NA
    w[w < 0] <- w[w < 0] + 2^32
    if (size == 4L) {
      return(w)
    }
    hi <- seq(if (endian == "little") 2L else 1L, by = 2L, length.out = length(w) %/% 2L)
    w[hi] * 2^32 + w[-hi]
  }
  bigtiff <- uint(1L, 2L) == 43L
  if (bigtiff) {
    uint(2L, 2L) # offset size and a reserved word
  }
  word <- if (bigtiff) 8L else 4L
  ifd <- uint(1L, word)
  seek(con, ifd)
  n <- uint(1L, if (bigtiff) 8L else 2L)
  first <- ifd + if (bigtiff) 8L else 2L
  tags <- list()
  for (e in first + (seq_len(n) - 1) * (if (bigtiff) 20L else 12L)) {
    seek(con, e)
    tag <- uint(1L, 2L)
    if (tag %in% c(273L, 279L, 324L, 325L)) {
      size <- c(1L, 2L, 4L, 8L)[match(uint(1L, 2L), c(1L, 3L, 4L, 16L))]
      count <- uint(1L, word)
      if (count * size > word) {
        seek(con, uint(1L, word)) # else the values sit in the entry
      }
      tags[[as.character(tag)]] <- uint(count, size)
    }
  }
  max(c(tags[["273"]], tags[["324"]]) + c(tags[["279"]], tags[["325"]]))
}

# What is wrong with a finished GTiff on disk, or NULL.
.gtiff_incomplete <- function(path) {
  size <- file.size(path)
  end <- tryCatch(.gtiff_data_end(path), error = function(e) NA, warning = function(w) NA)
  if (is.na(end)) {
    "its TIFF directory cannot be read"
  } else if (end > size) {
    bytes <- formatC(c(end, size), format = "f", digits = 0, big.mark = ",")
    .glue("its image data runs to byte {bytes[[1L]]}, but it holds {bytes[[2L]]} bytes")
  }
}

# Flush and close an output; what went wrong, or NULL. A close alone
# cannot say: gdalraster discards GDALClose()'s status on a created
# handle and only warns on a reopened one. Flushing first gives GDAL's
# status on both, and its reports cover the rest. Even so GDAL 3.13 can
# lose the last buffered bytes with every status clean (_tiffSeekProc
# ignores a failed GTHFlushBuffer()), leaving tile data past the end of
# the file, so a GTiff's directory is checked against its size. A raw
# cube has no directory, and a /vsi file is not on the filesystem.
.gdal_close_failure <- function(ds, path) {
  res <- .gdal_attempt({
    ds$flushCache()
    ds$close()
  })
  if (length(res$failed)) {
    return(res$failed[[1L]])
  }
  if (file.exists(path) && !grepl("\\.vrt$", path, ignore.case = TRUE)) {
    .gtiff_incomplete(path)
  }
}

# The abort for an output that did not close whole.
.gdal_close_abort <- function(path, why, call = rlang::caller_env()) {
  cli::cli_abort(
    c(
      "closing {.path {path}} failed, so the new file is incomplete.",
      "x" = "{why}",
      "i" = "Check the free space on its filesystem, then write it again."
    ),
    class = c("garry_write_error", "garry_error"),
    call = call
  )
}

# Close an output on the success path. A failed run's on.exit closes the
# handle with try(): closing twice is harmless, and that close must not
# bury the run's error.
gdal_close_output <- function(ds, path, call = rlang::caller_env()) {
  why <- .gdal_close_failure(ds, path)
  if (!is.null(why)) {
    .gdal_close_abort(path, why, call)
  }
  invisible(path)
}

# The vector a window write hands GDAL, in its row-major order, with
# its window size: list(v, nr, nc). Split from gdal_write_window() so
# the read pool can prepare a write the writer daemon only performs.
.write_vec <- function(m, dtype, nodata = numeric(0), plane = 1L) {
  if (.sv_is(m)) {
    # Raw store payloads are already in GDAL's row-major write order;
    # one C pass takes the plane out and folds NaN to the sentinel.
    # Quantized sink payloads arrive as ready-to-write integers from
    # g_quantize() at the producer (design: one device quantizer for
    # every route; the old writer-side round((v - offset) / scale) is
    # gone, so the single writer daemon only does IO).
    d <- .sv_dim(m)
    nr <- d[[length(d) - 1L]]
    nc <- d[[length(d)]]
    v <- .sv_plane_vec(m, plane, nodata, .dtype_family(dtype) != "float")
    if (is.integer(v)) {
      return(list(v = v, nr = nr, nc = nc))
    }
  } else {
    nr <- nrow(m)
    nc <- ncol(m)
    v <- if (is.integer(m)) as.integer(t(m)) else as.numeric(t(m))
    if (length(nodata) == 1L) {
      v[is.na(v)] <- nodata
    }
  }
  if (length(nodata) != 1L && .dtype_family(dtype) != "float" && anyNA(v)) {
    cli::cli_abort(
      paste0(
        "result contains nodata (NaN) but no {.arg nodata} sentinel was ",
        "given for integer output dtype {.val {dtype}}"
      ),
      class = c("garry_write_error", "garry_error")
    )
  }
  list(v = v, nr = nr, nc = nc)
}

#' Extract raster values at points (adapter).
#'
#' D13: the only home for the `gdalraster::pixel_extract` call. Handles
#' interpolation, kernel windows, point reprojection and the RAM guard
#' itself, and reads only the blocks holding points -- so garry delegates
#' rather than reimplementing any of it.
#'
#' @param raster Path or `GDALRaster` object.
#' @param ... Passed to [gdalraster::pixel_extract()].
#' @return As [gdalraster::pixel_extract()].
#' @keywords internal
gdal_pixel_extract <- function(raster, ...) {
  if (!is.character(raster)) {
    return(gdalraster::pixel_extract(raster, ...))
  }
  .gdal_with_retry(function() gdalraster::pixel_extract(raster, ...), "read", raster)
}

# A /vsi path, by GDAL's own list of them: on no filesystem file.rename() can
# reach. A local directory whose name only starts the same way is not one.
.gdal_is_vsi <- function(path) {
  sub("^(/vsi[^/]*/).*", "\\1", path) %in% gdalraster::vsi_get_fs_prefixes()
}

# Whether each path exists, on the filesystem or under /vsi.
gdal_exists <- function(paths) {
  vsi <- .gdal_is_vsi(paths)
  hit <- file.exists(paths)
  hit[vsi] <- vapply(paths[vsi], gdalraster::vsi_stat, logical(1), USE.NAMES = FALSE)
  hit
}

# A local path made absolute against the session, which a daemon in another
# working directory reads the same, behind any driver prefix (GTI:, ZARR:").
# A URL or /vsi path passes through.
.gdal_absolute <- function(path) {
  driver <- sub('^(GTI:|[A-Za-z0-9_]+:")?.*$', "\\1", path)
  file <- substring(path, nchar(driver) + 1L)
  rel <- !grepl("^(/|\\\\|~|[A-Za-z0-9_+.-]+:)", file)
  path[rel] <- paste0(driver[rel], file.path(getwd(), file[rel]))
  path
}

# The reason in a warning from base R's file functions, without their paths.
.file_reason <- function(w) {
  sub(".*reason '(.*)'$", "\\1", conditionMessage(w))
}

# Sidecars GDAL keeps beside a raster. They describe that file, and GDAL's
# create removes them with it, so they do not outlive a replaced target.
.gdal_sidecars <- c(".aux.xml", ".ovr", ".msk")

# Put a finished file at its final path: what went wrong, or NULL. A rename on
# the filesystem, into any directories the target lacks. A /vsi target is another
# filesystem and may have no rename, so it is copied.
gdal_place <- function(from, to) {
  if (.gdal_is_vsi(to)) {
    res <- .gdal_attempt(gdalraster::vsi_copy_file(from, to))
    if (length(res$failed)) {
      return(res$failed[[1L]])
    }
    return(if (res$value != 0L) "GDAL could not copy the file")
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  tryCatch(
    if (!file.rename(from, to)) "the rename failed",
    warning = .file_reason
  )
}

# Remove files at final paths, on the filesystem or under /vsi. A file that is
# not there is no failure.
gdal_remove <- function(paths) {
  for (p in paths) {
    gdalraster::vsi_unlink(p)
  }
  invisible(NULL)
}

# Whole-file gdal_translate (D13: the only home for the gdalraster call).
# Used by write_tif(cog = TRUE) to finalise a streamed GeoTIFF into COG
# layout. Returns TRUE on success.
gdal_translate_file <- function(src, dst, cl_arg) {
  gdalraster::translate(src, dst, cl_arg = cl_arg, quiet = TRUE)
}

# Warp sources straight into a caller-held f32 buffer (f64 at `bytes` = 8)
# via GDAL's MEM:::DATAPOINTER driver (warp-on-read, the GDAL-direct fast
# path): GDAL reads (windowed vsicurl for remote items), reprojects and
# mosaics `srcs` into `buf` in place, in the order given (last source wins
# on overlap). `-r near` and nan dst-nodata match the composite path.
# Returns the same `buf`, now filled.
# D13: the sole home for the direct-to-memory GDAL warp mechanics (the MEM
# driver open gate, the raw data pointer, and the warp) -- callers stay clean.
gdal_warp_to_buffer <- function(
  buf,
  nx,
  ny,
  gtstr,
  wkt,
  srcs,
  srcnodata = NULL,
  resampling = "near",
  band = NULL,
  exact = FALSE,
  overviews = TRUE,
  bytes = 4L
) {
  gdalraster::set_config_option("GDAL_MEM_ENABLE_OPEN", "YES") # >=3.10 gate
  # `buf` is a RAW float byte vector (the raw-f32 store, D19-D21) or a plane from
  # garry_plane_new(). The public gdalraster::rvector_to_MEM() infers the band
  # type from the R vector type (integer/double/complex) and cannot expose raw
  # bytes as Float32, so the pure-R way to zero-copy-warp into a float buffer is
  # the data pointer plus an explicit DATATYPE MEM DSN. get_data_ptr() is
  # exported from gdalraster 2.7.0, hence the version floor.
  ptr <- if (is.raw(buf)) {
    gdalraster::get_data_ptr(buf)
  } else {
    .Call("garry_plane_addr", buf, PACKAGE = "garry")
  }
  # several bands fill band-sequential planes (the MEM default BANDOFFSET)
  nb <- max(1L, length(band))
  gdt <- if (bytes == 4L) "Float32" else "Float64"
  dsn <- .glue(
    "MEM:::DATAPOINTER={ptr},PIXELS={nx},LINES={ny},BANDS={nb},",
    "DATATYPE={gdt},GEOTRANSFORM={gtstr}"
  )
  o <- methods::new(gdalraster::GDALRaster, dsn, FALSE)
  on.exit(o$close(), add = TRUE)
  o$setProjection(wkt)
  cl <- c("-r", resampling, "-q", "-dstnodata", "nan")
  if (exact) {
    # the exact transformer (garry.warp_exact)
    cl <- c(cl, "-et", "0")
  }
  if (!overviews) {
    cl <- c(cl, "-ovr", "NONE")
  }
  if (length(srcnodata) == 1L) {
    # each band's sentinel masks that band alone: GDAL's default for a
    # multi-band warp (UNIFIED_SRC_NODATA=PARTIAL) masks a pixel only when
    # every band holds nodata, so one band's sentinel passed through as a
    # value and, from a later source, overwrote an earlier one's data
    cl <- c(
      cl,
      "-srcnodata",
      .gdal_num(srcnodata),
      "-wo",
      "UNIFIED_SRC_NODATA=NO"
    )
  }
  if (length(band) == 1L) {
    cl <- c(cl, "-srcband", as.character(as.integer(band))) # GDAL >= 3.7
  } else if (length(band) > 1L) {
    cl <- c(cl, as.vector(rbind(
      "-srcband", as.integer(band), "-dstband", seq_along(band)
    )))
  }
  gdalraster::warp(srcs, o, "", cl_arg = cl)
  buf
}

# Read one window of a multi-path source node: every source's `band`
# warped straight into the window's f32 buffer in ONE gdalwarp (GDAL
# reads each source's blocks once, reprojects, mosaics; later sources
# win on overlap). No mosaic VRT (gdalbuildvrt cannot hold south-up or
# cross-projection tiles) and no warped VRT (gdalwarp writes a VRT from
# a single source only, and a warped VRT re-warps every band of a block
# whenever one band is read, which a per-band fan-out multiplies by the
# band count). The window is in `grid` pixels (a chunk with its halo);
# cells outside every source come back NaN.
#
# Several bands (a collapsed band stack, e.g. one year of a Zarr array
# across UTM zones) warp together into a (band, y, x) cube. The sources
# go to the warper as cached handles, not names: a name reopens the
# source on every call, and a Zarr store's open costs seconds and drops
# the decoded chunks the next band would reuse.
gdal_warp_window <- function(
  paths,
  band,
  grid,
  x_off,
  y_off,
  x_size,
  y_size,
  resampling = "near",
  nodata = numeric(0),
  out = c("matrix", "raw_f32"),
  scale = numeric(0),
  offset = numeric(0),
  exact = isTRUE(garry_opt("warp_exact")),
  overviews = TRUE,
  open_options = character(0)
) {
  out <- rlang::arg_match(out)
  nb <- length(band)
  gt <- grid@transform
  win <- c(gt[[1L]] + x_off * gt[[2L]], gt[[2L]], 0, gt[[4L]] + y_off * gt[[6L]], 0, gt[[6L]])
  gtstr <- paste(.gdal_num(win), collapse = "/")
  n_px <- as.numeric(x_size) * y_size
  for (p in paths[vapply(paths, .gdal_is_zarr, logical(1))]) {
    .gdal_zarr_budget(p, open_options, band, n_px)
  }
  # every source must stay open through the warp: read daemons cache one
  # handle by default, so lift the cap to the source count meanwhile
  old <- .gdal_handle_cap(max(.gdal_cache$cap, length(paths)))
  on.exit(.gdal_handle_cap(old), add = TRUE)
  srcs <- lapply(paths, .gdal_handle, open_options = open_options)
  # a matrix read of a dtype f32 does not hold warps at f64
  bytes <- if (out == "raw_f32" || grid@dtype %in% .f32_exact_dtypes) 4L else 8L
  buf <- rep(writeBin(NaN, raw(), size = bytes), n_px * nb)
  warp <- function() {
    gdal_warp_to_buffer(
      buf, x_size, y_size, gtstr, grid@crs, srcs,
      srcnodata = nodata, resampling = resampling, band = band,
      exact = exact, overviews = overviews, bytes = bytes
    )
  }
  # the warper reloads a Zarr band's dimension metadata, repeating the
  # open's coordinate probes and their noise: warp quietly, and on failure
  # warp again so GDAL's own messages say why (as .gdal_handle() opens)
  buf <- if (any(vapply(paths, .gdal_is_zarr, logical(1)))) {
    tryCatch(.gdal_quiet_errors(warp()), error = function(e) warp())
  } else {
    warp()
  }
  if (nb > 1L && out == "raw_f32" && length(scale) == 0L) {
    # the warped buffer is already the band-sequential f32 payload, nodata
    # NaN (-dstnodata nan): hand it over as is
    return(structure(buf, gdim = as.integer(c(nb, y_size, x_size)), gdt = "f32"))
  }
  v <- readBin(buf, "numeric", n = n_px * nb, size = bytes)
  .gdal_finish_planes(v, nb, y_size, x_size, scale, offset, out)
}

# Band-sequential row-major planes `v` (nodata already NaN) in the
# requested output form: one band's matrix or raw f32 payload, or a
# (band, y, x) cube or rank-3 raw f32 payload, after a sentinel and the
# band affine.
.gdal_finish_planes <- function(v, nb, y_size, x_size, scale, offset, out, nodata = numeric(0)) {
  n_px <- as.numeric(x_size) * y_size
  if (nb == 1L) {
    return(.gdal_finish_vec(v, y_size, x_size, nodata, scale, offset, out))
  }
  if (out == "raw_f32") {
    # finish every plane in one pass; the planes are already in order
    return(structure(
      as.vector(.gdal_finish_vec(v, nb * y_size, x_size, nodata, scale, offset, out)),
      gdim = as.integer(c(nb, y_size, x_size)),
      gdt = "f32"
    ))
  }
  cube <- array(NA_real_, c(nb, y_size, x_size))
  for (k in seq_len(nb)) {
    cube[k, , ] <- .gdal_finish_vec(
      v[(k - 1) * n_px + seq_len(n_px)],
      y_size,
      x_size,
      nodata,
      scale,
      offset,
      "matrix"
    )
  }
  cube
}

# Read one window of a multi-path source by nearest neighbour, source by
# source (.mosaic_read_spec()): each source reaching the window read
# directly (rows reversed for a south-up one) or warped alone, and laid
# over the window in source order, a later source's valid cells winning,
# as the warper mosaics them all. Cells no source covers stay NaN.
# A source in another projection is looked up (gdal_lookup_window()) where
# it can be, and warped where it cannot. Direct and looked-up parts, and
# warped ones under the exact transformer (garry.warp_exact), are clipped
# to the source and go in row slabs of about 128 MB across the bands;
# under GDAL's approximate transformer a pick depends on the warp window,
# so a warped part takes the whole window in one call, as the warper of
# all the sources does. A window one direct source fills is that source's
# own read when the f32 payload is wanted.
gdal_read_window_multi <- function(
  paths,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  decim,
  nodata = numeric(0),
  out = c("matrix", "raw_f32"),
  scale = numeric(0),
  offset = numeric(0)
) {
  out <- rlang::arg_match(out)
  nb <- length(band)
  exact <- isTRUE(garry_opt("warp_exact"))
  whole <- function(p) isTRUE(p$warp) && is.null(p$lookup) && !exact
  # each reaching part's share of the window, in window pixels
  shares <- list()
  for (i in seq_along(paths)) {
    b <- decim$parts[[i]]$box
    c0 <- max(0L, b[[1L]] - x_off)
    c1 <- min(x_size, b[[3L]] - x_off)
    r0 <- max(0L, b[[2L]] - y_off)
    r1 <- min(y_size, b[[4L]] - y_off)
    if (c1 > c0 && r1 > r0) {
      if (whole(decim$parts[[i]])) {
        c0 <- 0L
        c1 <- x_size
        r0 <- 0L
        r1 <- y_size
      }
      shares[[length(shares) + 1L]] <- c(
        i = i,
        c0 = c0,
        c1 = c1,
        r0 = r0,
        r1 = r1
      )
    }
  }
  # every reaching source stays open from window to window
  old <- .gdal_handle_cap(max(.gdal_cache$cap, length(shares)))
  on.exit(.gdal_handle_cap(old), add = TRUE)
  read_part <- function(i, c0, r0, w, h, out, scale, offset) {
    p <- decim$parts[[i]]
    if (isTRUE(p$warp)) {
      return(gdal_warp_window(
        paths[[i]],
        band,
        decim$grid,
        x_off + c0,
        y_off + r0,
        w,
        h,
        resampling = "near",
        nodata = nodata,
        out = out,
        scale = scale,
        offset = offset,
        overviews = !isTRUE(decim$codes)
      ))
    }
    # offsets count rows from the north, as a plain window read takes them
    gdal_read_window(
      paths[[i]],
      band,
      x_off + c0 + p$x_off,
      y_off + r0 + p$y_off,
      w,
      h,
      nodata = nodata,
      out = out,
      scale = scale,
      offset = offset
    )
  }
  if (length(shares) == 1L && out == "raw_f32") {
    sh <- shares[[1L]]
    if (
      !isTRUE(decim$parts[[sh[["i"]]]]$warp) &&
        sh[["c0"]] == 0 &&
        sh[["r0"]] == 0 &&
        sh[["c1"]] == x_size &&
        sh[["r1"]] == y_size
    ) {
      return(read_part(sh[["i"]], 0L, 0L, x_size, y_size, out, scale, offset))
    }
  }
  geo <- function(c0, r0, w, h) as.numeric(c(nb, x_size, y_size, c0, r0, w, h))
  # f32 band planes, NaN where no source reaches
  buf <- .Call(
    "garry_paste_f32",
    NULL,
    raw(0),
    geo(0, 0, 0, 0),
    PACKAGE = "garry"
  )
  slab <- max(1L, as.integer(2^27 %/% (4 * nb * as.numeric(x_size))))
  for (sh in shares) {
    w <- sh[["c1"]] - sh[["c0"]]
    q <- sh[["r0"]]
    part <- decim$parts[[sh[["i"]]]]
    while (q < sh[["r1"]]) {
      h <- if (whole(part)) sh[["r1"]] - q else min(slab, sh[["r1"]] - q)
      if (!is.null(part$lookup)) {
        gdal_lookup_window(
          buf, c(nb, x_size, y_size), paths[[sh[["i"]]]], band, part$lookup,
          decim$grid, c(x_off, y_off), c(sh[["c0"]], q, w, h), nodata
        )
        q <- q + h
        next
      }
      .Call(
        "garry_paste_f32",
        buf,
        read_part(
          sh[["i"]],
          sh[["c0"]],
          q,
          w,
          h,
          "raw_f32",
          numeric(0),
          numeric(0)
        ),
        geo(sh[["c0"]], q, w, h),
        PACKAGE = "garry"
      )
      q <- q + h
    }
  }
  if (out == "raw_f32" && length(scale) == 0L) {
    gdim <- if (nb > 1L) c(nb, y_size, x_size) else c(y_size, x_size)
    return(structure(buf, gdim = as.integer(gdim), gdt = "f32"))
  }
  v <- readBin(buf, "numeric", n = as.numeric(x_size) * y_size * nb, size = 4L)
  .gdal_finish_planes(v, nb, y_size, x_size, scale, offset, out)
}

# The lattice a looked-up window is transformed on, in cells, and the most
# source pixels it reads for each cell it fills before it goes in halves.
.lookup_step <- 32L
.lookup_spread <- 1.5

# Lay one source's share of a nearest window over the f32 buffer `buf`
# ((nb, x, y) = `dims`), in place, without the warper: the share's cells
# (`part` = c0, r0, width, height in the window, whose own offset on `grid`
# is `off`) are mapped to the source's pixels, the source window they fall
# in is read plainly, and each cell takes its pixel.
#
# The pixels are those of GDAL's exact transformer at the source's full
# resolution, so a cell does not depend on the window asking for it, at a
# fraction of the cost (a cell centre on a pixel edge to within rounding can
# fall either way, as GDAL's does): the exact
# transform runs on a lattice and for the few cells an interpolation could
# place wrongly (garry_nn_map()). It matters most where every band is a
# read of its own (a band-interleaved file), as each then repeats the
# transform.
#
# A rotated share falls in a source window larger than itself, most of all
# a wide and shallow one, so it is halved along its longer side until the
# window is mostly cells it takes. A share off the source reads nothing.
gdal_lookup_window <- function(buf, dims, path, band, src, grid, off, part, nodata) {
  w <- part[[3L]]
  h <- part[[4L]]
  map <- .lookup_map(src, grid, off[[1L]] + part[[1L]], off[[2L]] + part[[2L]], w, h)
  take <- function(q0, r0, q1, r1) {
    box <- .Call("garry_nn_box", map, as.numeric(c(w, q0, r0, q1, r1)), PACKAGE = "garry")
    if (box[[5L]] == 0) {
      return(invisible())
    }
    if (
      box[[3L]] * box[[4L]] > .lookup_spread * box[[5L]] &&
        max(q1 - q0, r1 - r0) > 512
    ) {
      if (q1 - q0 >= r1 - r0) {
        mid <- (q0 + q1) %/% 2
        take(q0, r0, mid, r1)
        take(mid, r0, q1, r1)
      } else {
        mid <- (r0 + r1) %/% 2
        take(q0, r0, q1, mid)
        take(q0, mid, q1, r1)
      }
      return(invisible())
    }
    px <- gdal_read_window(
      path, band, box[[1L]], box[[2L]], box[[3L]], box[[4L]],
      nodata = nodata, out = "raw_f32"
    )
    .Call(
      "garry_nn_gather", buf, px, map,
      as.numeric(c(dims, part[1:3], q0, r0, q1, r1, box[1:4])),
      PACKAGE = "garry"
    )
    invisible()
  }
  take(0, 0, w, h)
  invisible(buf)
}

# The source column and row of each cell of a window of `grid`
# (garry_nn_map()). Cell centres come from the whole grid's origin, so they
# are the same numbers whatever the window.
.lookup_map <- function(src, grid, x_off, y_off, w, h) {
  tt <- grid@transform
  gt <- src$gt
  # source pixels, in file order, of the target cells (cx, cy)
  px <- function(cx, cy) {
    q <- .transform_cells(
      cbind(
        tt[[1L]] + (x_off + cx + 0.5) * tt[[2L]],
        tt[[4L]] + (y_off + cy + 0.5) * tt[[6L]]
      ),
      grid@crs,
      src$crs
    )
    list((q[, 1L] - gt[[1L]]) / gt[[2L]], (q[, 2L] - gt[[4L]]) / gt[[6L]])
  }
  s <- .lookup_step
  nodes <- function(n) (seq_len((n - 1) %/% s + 4) - 2) * s
  mx <- nodes(w)
  my <- nodes(h)
  flip <- gt[[6L]] > 0
  at <- px(rep(mx, length(my)), rep(my, each = length(mx)))
  map <- .Call(
    "garry_nn_map", at[[1L]], at[[2L]],
    as.numeric(c(s, w, h, src$nx, src$ny, flip)),
    PACKAGE = "garry"
  )
  if (length(map$exact)) {
    at <- px(map$exact %% w, map$exact %/% w)
    .Call(
      "garry_nn_fix", map, at[[1L]], at[[2L]],
      as.numeric(c(src$nx, src$ny, flip)),
      PACKAGE = "garry"
    )
  }
  map
}

# transform_xy(), with NA for a point that has no image: it warns where some
# fail and stops where all do.
.transform_cells <- function(xy, from, to) {
  tryCatch(
    withCallingHandlers(
      .gdal_quiet_errors(gdalraster::transform_xy(xy, from, to)),
      warning = function(w) {
        if (grepl("failed to transform", conditionMessage(w), fixed = TRUE)) {
          invokeRestart("muffleWarning")
        }
      }
    ),
    error = function(e) {
      if (!grepl("failed for all points", conditionMessage(e), fixed = TRUE)) {
        stop(e)
      }
      xy[] <- NA_real_
      xy
    }
  )
}

# Read one window of a coarsened warp (.coarsen_read_plan()): its finer
# cells, `k` times as many each way, assembled from the sources as their
# nearest read assembles them (gdal_read_window_multi(), or one warp of
# them all where that read declines), decoded through the source's
# table when it has one, and each k x k block averaged over its valid
# values in C. Codes are never read from an overview. The finer cells go
# in row slabs of about 128 MB across the bands; the means go straight
# into the f32 payload when that is wanted.
gdal_read_window_coarsen <- function(
  paths,
  band,
  x_off,
  y_off,
  x_size,
  y_size,
  decim,
  nodata = numeric(0),
  out = c("matrix", "raw_f32"),
  scale = numeric(0),
  offset = numeric(0)
) {
  out <- rlang::arg_match(out)
  k <- decim$coarsen
  dec <- decim$decode
  nb <- length(band)
  n_px <- as.numeric(x_size) * y_size
  f32 <- out == "raw_f32" && length(scale) == 0L
  dst <- if (f32) {
    .Call(
      "garry_paste_f32",
      NULL,
      raw(0),
      as.numeric(c(nb, x_size, y_size, 0, 0, 0, 0)),
      PACKAGE = "garry"
    )
  } else {
    .Call("garry_alloc_double", nb * n_px, PACKAGE = "garry")
  }
  multi <- list(
    parts = decim$parts,
    grid = decim$grid,
    codes = length(dec) > 0L
  )
  fw <- x_size * k
  slab <- max(1L, as.integer(2^27 %/% (4 * nb * as.numeric(fw) * k)))
  r0 <- 0L
  while (r0 < y_size) {
    rows <- min(slab, y_size - r0)
    fx0 <- x_off * k
    fy0 <- (y_off + r0) * k
    fh <- rows * k
    finer <- if (length(decim$parts)) {
      gdal_read_window_multi(
        paths,
        band,
        fx0,
        fy0,
        fw,
        fh,
        decim = multi,
        nodata = nodata,
        out = "raw_f32"
      )
    } else {
      gdal_warp_window(
        paths,
        band,
        decim$grid,
        fx0,
        fy0,
        fw,
        fh,
        resampling = "near",
        nodata = nodata,
        out = "raw_f32",
        overviews = !multi$codes
      )
    }
    .Call(
      "garry_coarsen_into",
      dst,
      as.numeric(r0) * x_size,
      finer,
      as.numeric(c(nb, k, x_size, rows, n_px, dec$lo %||% 0)),
      dec$table %||% numeric(0),
      PACKAGE = "garry"
    )
    r0 <- r0 + rows
  }
  if (f32) {
    gdim <- if (nb > 1L) c(nb, y_size, x_size) else c(y_size, x_size)
    return(structure(dst, gdim = as.integer(gdim), gdt = "f32"))
  }
  .gdal_finish_planes(dst, nb, y_size, x_size, scale, offset, out)
}

# Run an idempotent read/fetch/warp thunk with task-scoped retries.
# GDAL's HTTP retry covers per-request failures inside one operation; a
# whole-operation failure (curl timeout, TLS reset, transient DNS, a
# failed open) is terminal without this. Attempts after the first back
# off exponentially (0.5 * 2^k s), jittered so a fleet tripping a
# provider limiter does not retry in lockstep. The last failure aborts
# the run, naming `src` and GDAL's own account of the cause, signed URLs
# scrubbed. garry's own errors are not IO and pass through. A retry warns, which reaches the user
# only on the host; on a daemon the task log carries it instead
# (.daemon_retries_take()).
.gdal_with_retry <- function(thunk, what, src) {
  retries <- as.integer(garry_opt("read_retry"))
  for (k in seq_len(retries + 1L)) {
    res <- .gdal_attempt(thunk())
    if (!inherits(res$value, "error")) {
      return(res$value)
    }
    if (inherits(res$value, "garry_error")) {
      stop(res$value)
    }
    if (k <= retries) {
      .gdal_cache$retries <- (.gdal_cache$retries %||% 0L) + 1L
      delay <- 0.5 * 2^(k - 1L) * stats::runif(1L, 0.75, 1.25)
      cli::cli_warn(
        paste0(
          "{what} failed (attempt {k} of {retries + 1L}), retrying in ",
          "{round(delay, 2)} s: {res$failed[[1L]]}"
        ),
        class = c("garry_read_warning", "garry_warning")
      )
      Sys.sleep(delay)
    }
  }
  where <- .url_scrub(src)
  cli::cli_abort(
    c("{what} failed: {.path {where}}.", "x" = "{res$failed[[1L]]}"),
    class = c("garry_read_error", "garry_error"),
    call = NULL
  )
}

# Retries since the last ask, for a timed task's envelope (.task_mirai()).
.daemon_retries_take <- function() {
  n <- .gdal_cache$retries %||% 0L
  .gdal_cache$retries <- 0L
  n
}

# Cap this process's GDAL block cache at `mb` MB. set_cache_max()
# applies whether or not GDAL has initialised its cache, unlike the
# GDAL_CACHEMAX config option, which is read once at first use.
# garry_daemons() broadcasts it to every pool.
.gdal_cache_cap <- function(mb) {
  gdalraster::set_cache_max(mb * 2^20)
  invisible(NULL)
}

#' Apply garry's default GDAL configuration for remote COG reads.
#'
#' Sets the GDAL config options garry's internal warp readers and
#' cloud-optimised remote reads want: HTTP multiplexing over HTTP/2,
#' automatic retries with backoff on transient HTTP errors plus request
#' timeouts (the cadence odc-stac uses), a capped block cache (GDAL
#' defaults to 5% of RAM *per process*, which many daemons would
#' multiply), single-range COG-header ingest, a skipped directory scan
#' and a vsicurl allowlist for fast remote opens (raster extensions,
#' plus the metadata and chunk keys of Zarr stores), and
#' permission to open MEM-driver datasets, which garry's internal warp
#' readers require. `garry_daemons()` calls this
#' on every read daemon automatically; call it yourself for host-side
#' discovery reads or when you drive `mirai::daemons()` directly. Each
#' option is set via `set_config_option`, so a value you set afterwards
#' wins.
#'
#' These are session-global GDAL settings. In particular
#' `GDAL_DISABLE_READDIR_ON_OPEN = EMPTY_DIR` speeds remote opens but can
#' hide sidecars (overviews, world files) for *local* multi-file reads in
#' the same session; pass `gdal_config = FALSE` to `garry_daemons()` to
#' skip it.
#'
#' @return Invisibly `NULL`.
#' @export
garry_gdal_config <- function() {
  sc <- gdalraster::set_config_option
  sc("GDAL_HTTP_MULTIPLEX", "YES")
  sc("GDAL_HTTP_VERSION", "2")
  sc("GDAL_HTTP_MAX_RETRY", "10")
  sc("GDAL_HTTP_RETRY_DELAY", "0.5")
  # GDAL_HTTP_RETRY_CODES stays unset: GDAL's default set is 429, 500 and
  # 502-504 plus curl timeouts and resets. GDAL matches an explicit list
  # by substring (GDAL 3.13), so "500" admits code 0 and every curl
  # failure, DNS included, retries with backoff for minutes.
  sc("GDAL_HTTP_TIMEOUT", "60")
  sc("GDAL_HTTP_CONNECTTIMEOUT", "10")
  sc("GDAL_CACHEMAX", as.character(as.integer(garry_opt("gdal_cachemax_mb"))))
  sc("GDAL_INGESTED_BYTES_AT_OPEN", .gdal_open_bytes_least)
  sc("GDAL_DISABLE_READDIR_ON_OPEN", "EMPTY_DIR")
  # Zarr's own keys (.zarr_allowed_ext); the list still refuses the
  # sidecar probes (.aux.xml, .ovr, .msk, ...) GDAL issues on every
  # remote open.
  sc(
    "CPL_VSIL_CURL_ALLOWED_EXTENSIONS",
    paste(c(".tif,.tiff,.TIF,.TIFF,.vrt,.jp2", .zarr_allowed_ext), collapse = ",")
  )
  sc("GDAL_MEM_ENABLE_OPEN", "YES") # >=3.10 gate for the direct warp
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# GTI (GDAL Raster Tile Index) support: the mosaic layer (decision D18).
# One datetime-attributed index serves every time slice via the FILTER
# open option; SORT_FIELD gives deterministic overlap resolution; mixed
# per-tile CRS is reprojected by the driver onto the pinned target grid.
# ---------------------------------------------------------------------------

#' Create a GTI tile index layer from a source table.
#'
#' `entries` must have a `location` column (paths / VSI URLs) and either
#' a `geom` column (WKT polygons in `crs`) or `xmin`/`ymin`/`xmax`/`ymax`
#' columns. All other columns become index fields (numeric -> Real,
#' otherwise String); a `datetime` column enables per-slice FILTERs and
#' SORT_FIELD ordering.
#'
#' @param entries data.frame describing one tile per row.
#' @param path Index path (".gti.gpkg" or ".gti.fgb" recommended).
#' @param crs CRS of the index geometries (any GDAL-interpretable form).
#' @param layer Layer name.
#' @return `path`, invisibly.
#' @seealso [gti_open_options()]
#' @export
gti_index_create <- function(entries, path, crs, layer = "index") {
  stopifnot(is.data.frame(entries), "location" %in% names(entries))
  has_geom <- "geom" %in% names(entries)
  if (!has_geom) {
    stopifnot(all(c("xmin", "ymin", "xmax", "ymax") %in% names(entries)))
  }

  field_cols <- setdiff(
    names(entries),
    c("geom", "xmin", "ymin", "xmax", "ymax")
  )
  defn <- gdalraster::ogr_def_layer(
    "POLYGON",
    srs = gdalraster::srs_to_wkt(crs)
  )
  for (col in field_cols) {
    defn[[col]] <- gdalraster::ogr_def_field(
      if (is.numeric(entries[[col]])) "OFTReal" else "OFTString"
    )
  }
  fmt <- if (grepl("\\.fgb$", path)) "FlatGeobuf" else "GPKG"
  if (!gdalraster::ogr_ds_create(fmt, path, layer = layer, layer_defn = defn)) {
    cli::cli_abort("failed to create GTI index dataset: {.path {path}}")
  }

  v <- methods::new(gdalraster::GDALVector, path, layer, read_only = FALSE)
  on.exit(v$close(), add = TRUE)
  for (i in seq_len(nrow(entries))) {
    ft <- as.list(entries[i, field_cols, drop = FALSE])
    ft$geom <- if (has_geom) {
      entries$geom[[i]]
    } else {
      gdalraster::bbox_to_wkt(as.numeric(
        entries[i, c("xmin", "ymin", "xmax", "ymax")]
      ))
    }
    if (!v$createFeature(ft)) {
      cli::cli_abort("failed to write index feature {i}")
    }
  }
  # Sidecar for the distributed scheduler's fetch/assemble split
  # (phase 12): the entries table lets the scheduler turn a remote
  # slice-mosaic read into per-item window fetches plus a local
  # reassembly (a location-rewritten copy of this index), without a
  # vector-read round-trip against the index file.
  saveRDS(
    list(entries = entries, crs = crs, layer = layer),
    paste0(path, ".meta.rds")
  )
  invisible(path)
}

# Source pixels fetched around a target window, for the warp kernel.
.fetch_margin <- 8L

#' Copy one source's target-window bytes to a local file.
#'
#' The fetch half of the fetch/assemble split: a plain
#' `gdal_translate -srcwin` of the window intersecting `ext` (plus
#' `.fetch_margin`, for the warp kernel), native dtype and blocks;
#' no warp, no mosaic on the remote path.
#'
#' @param location Source path/URL.
#' @param out_file Local destination GTiff.
#' @param ext,crs Target extent and CRS defining the window.
#' @return `TRUE`, invisibly. Errors if the source is unreadable. A source
#'   clear of the window yields its corner pixel: a tile for the local
#'   index that warps to nothing.
#' @keywords internal
gdal_fetch_window <- function(
  location,
  out_file,
  ext,
  crs,
  out_res = NULL
) {
  ds <- methods::new(gdalraster::GDALRaster, location, read_only = TRUE)
  gt <- ds$getGeoTransform()
  b <- gdalraster::transform_bounds(ext, crs, ds$getProjection())
  # the window's edges in pixels, whichever way the file stores its rows
  cols <- (b[c(1L, 3L)] - gt[[1L]]) / gt[[2L]]
  rows <- (b[c(2L, 4L)] - gt[[4L]]) / gt[[6L]]
  x0 <- max(0L, as.integer(floor(min(cols))) - .fetch_margin)
  y0 <- max(0L, as.integer(floor(min(rows))) - .fetch_margin)
  x1 <- min(ds$getRasterXSize(), as.integer(ceiling(max(cols))) + .fetch_margin)
  y1 <- min(ds$getRasterYSize(), as.integer(ceiling(max(rows))) + .fetch_margin)
  ds$close()
  # A tile clear of the window still gets a file: GTI's padded footprint
  # can select it, so the local index must find it. Its corner pixel lies
  # off the window as the tile does, and warps to nothing.
  if (!isTRUE(x1 > x0 && y1 > y0)) {
    x0 <- y0 <- 0L
    x1 <- y1 <- 1L
  }
  w <- x1 - x0
  h <- y1 - y0
  # When the target grid is coarser than the source (a preview), decimate the
  # fetch to ~the target resolution: -outsize makes GDAL read the matching COG
  # overview, so only preview-resolution data crosses the network. Full-res
  # reads have a ratio ~ 1 and are untouched. The assemble warps this tile to
  # the exact grid, so an approximate factor is safe. The ratio is source
  # pixels over target pixels across the window, so it holds when the two
  # CRSs differ in units (a degree source onto a metre grid).
  osz <- character(0)
  if (!is.null(out_res)) {
    k <- w / ((ext[[3L]] - ext[[1L]]) / out_res)
    if (is.finite(k) && k > 1.5) {
      osz <- c(
        "-outsize",
        max(1L, as.integer(round(w / k))),
        max(1L, as.integer(round(h / k)))
      )
    }
  }
  # Uncompressed on purpose: the cache lives on tmpfs for one slice
  # assembly, and re-encoding (DEFLATE) costs more CPU across a
  # 20-plus-fetcher fleet than the bytes are worth (source blocks
  # still arrive compressed; only the local copy is raw).
  gdalraster::translate(
    location,
    out_file,
    cl_arg = c(
      "-srcwin",
      x0,
      y0,
      w,
      h,
      osz,
      "-co",
      "TILED=YES",
      "-co",
      "COMPRESS=NONE",
      "-q"
    )
  )
  invisible(TRUE)
}

#' Build GTI open options pinning a target grid and slice filter.
#'
#' @param grid Optional `GridSpec`: pins SRS, resolution, and extent so
#'   every slice opens on exactly this grid.
#' @param filter Optional OGR SQL WHERE clause selecting index features
#'   (e.g. one datetime slice).
#' @param sort_field,sort_asc Optional deterministic overlap ordering
#'   (highest value on top when ascending).
#' @return Character vector of "KEY=VALUE" open options.
#' @seealso [gti_index_create()]
#' @export
gti_open_options <- function(
  grid = NULL,
  filter = NULL,
  sort_field = NULL,
  sort_asc = TRUE
) {
  oo <- character(0)
  if (!is.null(grid)) {
    oo <- c(
      oo,
      paste0("SRS=", grid@crs),
      paste0("RESX=", .gdal_num(grid@transform[2L])),
      paste0("RESY=", .gdal_num(-grid@transform[6L])),
      paste0("MINX=", .gdal_num(grid@extent[1L])),
      paste0("MINY=", .gdal_num(grid@extent[2L])),
      paste0("MAXX=", .gdal_num(grid@extent[3L])),
      paste0("MAXY=", .gdal_num(grid@extent[4L]))
    )
  }
  if (!is.null(filter)) {
    oo <- c(oo, paste0("FILTER=", filter))
  }
  if (!is.null(sort_field)) {
    oo <- c(
      oo,
      paste0("SORT_FIELD=", sort_field),
      paste0("SORT_FIELD_ASC=", if (isTRUE(sort_asc)) "YES" else "NO")
    )
  }
  oo
}

# A GTI source read at a non-nearest resampling: the GTI driver takes the method
# from a `.gti` XML wrapper (it has no RESAMPLING open option), so wrap the index
# beside itself, one wrapper a method, and return that path. "near"/"nearest" and
# non-GTI paths pass through unchanged -- GTI already defaults to nearest. The
# wrapper composes with the RESX/RESY/FILTER/SORT open options as usual.
.gti_resampled_path <- function(path, resampling = "near") {
  if (
    length(path) != 1L ||
      length(resampling) != 1L ||
      resampling %in% c("", "near", "nearest") ||
      !startsWith(path, "GTI:")
  ) {
    return(path)
  }
  idx <- sub("^GTI:", "", path)
  wrap <- paste0(idx, ".", resampling, ".gti")
  if (!file.exists(wrap)) {
    writeLines(
      .glue(
        "<GDALTileIndexDataset><IndexDataset>{idx}</IndexDataset>",
        "<IndexLayer>index</IndexLayer><Resampling>{resampling}</Resampling>",
        "</GDALTileIndexDataset>"
      ),
      wrap
    )
  }
  wrap
}

# Does GDAL identify `path` as a raster source? A header-only probe (no full
# open, no download for remote sources) that stays quiet on a non-raster, so
# callers can branch raster-vs-vector without spewing "not recognized" errors.
gdal_is_raster <- function(path) {
  isTRUE(nzchar(
    gdalraster::identifyDriver(.gdal_href(path), raster = TRUE, vector = FALSE)
  ))
}

# Read a vector source's bounding box in lon/lat (EPSG:4326). Lives in the
# adapter because it opens a GDALVector (decision D13); grid_from_src() calls it.
gdal_vector_bbox_ll <- function(x) {
  vec <- methods::new(gdalraster::GDALVector, .gdal_href(x))
  on.exit(vec$close())
  bb <- as.numeric(vec$bbox())
  srs <- vec$getSpatialRef()
  if (nzchar(srs) && !crs_equal(srs, gdalraster::srs_to_wkt("EPSG:4326"))) {
    bb <- as.numeric(gdalraster::transform_bounds(bb, srs, "EPSG:4326"))
  }
  bb
}

# Number of raster bands in a source. In the adapter (decision D13); preview()
# uses it to choose default bands.
gdal_band_count <- function(path) {
  .gdal_handle(path)$getRasterCount()
}

