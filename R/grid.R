# ---------------------------------------------------------------------------
# GridSpec: the spatial identity of a LazyRaster.
#
# CRS + affine transform + extent + dimensions + dtype. Every LazyRaster
# carries one. Binary ops require grid equality; mismatches are resolved
# via explicit `align_to()`, which injects a WarpNode.
#
# Locked conventions (decision register D1-D3, design/implementation-plan.md):
# - extent order is (xmin, ymin, xmax, ymax) everywhere in garry.
# - CRS is canonicalised to GDAL WKT at construction; fast equality is
#   string identity, semantic fallback is gdalraster::srs_is_same().
# - dtypes are anvl's vocabulary; promotion is XLA-style (float beats int;
#   f32 + i32 is f32, never R's f64).
# - Grids are north-up, unrotated: transform[3] == transform[5] == 0.
# ---------------------------------------------------------------------------

# -- dtype vocabulary and promotion -----------------------------------------

.garry_dtypes <- c(
  "f32",
  "f64",
  "i8",
  "i16",
  "i32",
  "i64",
  "u8",
  "u16",
  "u32",
  "u64",
  "pred"
)

.dtype_family <- function(dtype) {
  switch(substr(dtype, 1L, 1L), f = "float", i = "int", u = "uint", p = "pred")
}

.dtype_width <- function(dtype) {
  if (dtype == "pred") {
    return(1L)
  }
  as.integer(sub("^[fiu]", "", dtype))
}

# Dtypes f32 holds exactly. The f32 read paths (raw store payloads, window
# warps of tiles, the warp-on-read routes) serve these and no others.
.f32_exact_dtypes <- c("f32", "u8", "i8", "u16", "i16", "pred")

# The float dtype that holds every value of `dtype`: f32 up to 16 bits,
# else f64, exact to 2^53.
.exact_float <- function(dtype) {
  if (dtype %in% .f32_exact_dtypes) "f32" else "f64"
}

#' Is `dtype` a member of garry's dtype vocabulary?
#'
#' The valid dtype strings are `"f32"`, `"f64"`, `"i8"`, `"i16"`,
#' `"i32"`, `"i64"`, `"u8"`, `"u16"`, `"u32"`, `"u64"`, and `"pred"`
#' (a boolean/predicate type).
#'
#' @param dtype A dtype string, e.g. `"f32"`.
#' @return `TRUE` or `FALSE`.
#' @export
dtype_valid <- function(dtype) {
  is.character(dtype) && length(dtype) == 1L && dtype %in% .garry_dtypes
}

#' Promote two dtypes for a binary operation.
#'
#' The promotion rules:
#' - float dominates: float op int/uint/pred keeps the float type;
#' - within a family the wider type wins;
#' - pred promotes to the other operand;
#' - signed op unsigned promotes to a signed type wide enough for both
#'   (u64 has no signed container, so it promotes to f64, following NumPy);
#' - `divide = TRUE` forces a float result: 32-bit-or-narrower integer
#'   inputs give f32, 64-bit integer inputs give f64.
#'
#' @param a,b dtype strings from the garry vocabulary.
#' @param divide Is the operation a division?
#' @return The promoted dtype string.
#' @export
dtype_promote <- function(a, b, divide = FALSE) {
  if (!dtype_valid(a)) {
    cli::cli_abort("invalid dtype: {.val {a}}")
  }
  if (!dtype_valid(b)) {
    cli::cli_abort("invalid dtype: {.val {b}}")
  }

  fa <- .dtype_family(a)
  fb <- .dtype_family(b)
  wa <- .dtype_width(a)
  wb <- .dtype_width(b)

  out <- if (a == b) {
    a
  } else if (fa == "pred") {
    b
  } else if (fb == "pred") {
    a
  } else if (fa == "float" && fb == "float") {
    if (wa >= wb) a else b
  } else if (fa == "float") {
    a
  } else if (fb == "float") {
    b
  } else if (fa == fb) {
    if (wa >= wb) a else b
  } else {
    # signed vs unsigned
    uw <- if (fa == "uint") wa else wb
    sw <- if (fa == "int") wa else wb
    if (uw >= 64L) {
      "f64"
    } else {
      paste0("i", min(64L, max(sw, uw * 2L)))
    }
  }

  if (divide && .dtype_family(out) != "float") {
    out <- if (out != "pred" && .dtype_width(out) >= 64L) "f64" else "f32"
  }
  out
}

# -- CRS canonicalisation ----------------------------------------------------

# Memoised srs_to_wkt: GridSpecs are created per IR node, so avoid a PROJ
# lookup on every construction.
.crs_cache <- new.env(parent = emptyenv())

.canon_crs <- function(crs) {
  hit <- .crs_cache[[crs]]
  if (!is.null(hit)) {
    return(hit)
  }
  wkt <- tryCatch(gdalraster::srs_to_wkt(crs), error = function(e) "")
  if (!nzchar(wkt)) {
    cli::cli_abort("cannot interpret CRS: {.val {crs}}")
  }
  .crs_cache[[crs]] <- wkt
  wkt
}

#' Are two CRS strings the same reference system?
#'
#' Fast path: identity of canonical WKT. Fallback: PROJ semantic
#' comparison via gdalraster::srs_is_same().
#'
#' @param a,b CRS strings (any GDAL-interpretable form).
#' @return `TRUE` or `FALSE`.
#' @export
crs_equal <- function(a, b) {
  identical(a, b) || gdalraster::srs_is_same(a, b)
}

# A projected CRS's false origin c(easting, northing), read from its
# WKT1 parameters (NA when it declares none).
.crs_false_origin <- function(wkt) {
  vapply(
    c("false_easting", "false_northing"),
    function(nm) {
      pat <- paste0('PARAMETER\\["', nm, '",([^],]+)')
      m <- regmatches(wkt, regexec(pat, wkt, ignore.case = TRUE))[[1L]]
      if (length(m) == 2L) as.numeric(m[[2L]]) else NA_real_
    },
    numeric(1),
    USE.NAMES = FALSE
  )
}

# The WKT with its false origin zeroed and its own authority code
# dropped (the code names the origin: EPSG:32637 against 32737).
.crs_zero_origin <- function(wkt) {
  for (nm in c("false_easting", "false_northing")) {
    wkt <- sub(
      paste0('PARAMETER\\["', nm, '",[^],]+'),
      paste0('PARAMETER["', nm, '",0'),
      wkt,
      ignore.case = TRUE
    )
  }
  sub(',AUTHORITY\\["[^"]*","[^"]*"\\]\\]$', "]", wkt)
}

# Are two CRSs on one datum, so that one operation, with no grid or
# parameter choice, takes either to the other?
.crs_same_datum <- function(a, b) {
  datum <- function(crs) {
    wkt <- gdalraster::srs_to_wkt(crs)
    if (grepl("TOWGS84[", wkt, fixed = TRUE)) {
      return(NA_character_)
    }
    rx <- 'DATUM\\["[^"]*",SPHEROID\\["[^"]*",[^],]*,[^],]*'
    pm <- 'PRIMEM\\["[^"]*",[^],]*'
    m <- c(regmatches(wkt, regexpr(rx, wkt)), regmatches(wkt, regexpr(pm, wkt)))
    if (length(m) == 2L) paste(m, collapse = "|") else NA_character_
  }
  da <- datum(a)
  !is.na(da) && identical(da, datum(b))
}

# How far apart are the false origins of two CRSs that are otherwise the
# same (UTM north and south of one zone)? Coordinates differ by exactly
# this shift: x_a = x_b - shift[1], y_a = y_b - shift[2], in the CRS's
# linear unit. c(0, 0) for equal CRSs; NULL when they differ in anything
# else.
.crs_false_origin_shift <- function(a, b) {
  if (crs_equal(a, b)) {
    return(c(0, 0))
  }
  wa <- .canon_crs(a)
  wb <- .canon_crs(b)
  oa <- .crs_false_origin(wa)
  ob <- .crs_false_origin(wb)
  if (anyNA(c(oa, ob))) {
    return(NULL)
  }
  if (!gdalraster::srs_is_same(.crs_zero_origin(wa), .crs_zero_origin(wb))) {
    return(NULL)
  }
  ob - oa
}

# -- GridSpec -----------------------------------------------------------------

# Allowed dim names, in default assignment order (decision D7).
.dim_names <- c("x", "y", "t", "band")

#' Spatial grid specification.
#'
#' The constructor canonicalises `crs` to GDAL WKT, so two GridSpecs built
#' from "EPSG:4326" and the equivalent proj4/WKT string compare equal.
#'
#' @param crs CRS string in any GDAL-interpretable form.
#' @param transform GDAL geotransform, length 6, north-up.
#' @param extent Numeric length 4: xmin, ymin, xmax, ymax.
#' @param dims Integer dimensions: nx, ny (optionally nt, nb).
#' @param labels Optional named list of character vectors labelling the
#'   non-spatial dims (slice dates on `t`, band names on `band`); each
#'   length-matched to its dim. Metadata only: planning ignores labels.
#' @param dtype dtype string from the garry vocabulary.
#' @return A `GridSpec`.
#' @export
GridSpec <- S7::new_class(
  "GridSpec",
  properties = list(
    crs = S7::class_character,
    transform = S7::class_numeric, # length 6 (GDAL geotransform)
    extent = S7::class_numeric, # xmin, ymin, xmax, ymax
    dims = S7::class_integer, # nx, ny [, nt, nb]
    dtype = S7::class_character, # anvl-aligned: "f32", "i16", ...
    # Optional per-axis labels for the NON-SPATIAL dims (slice dates on
    # t, band names on band): a named list of character vectors, each
    # length-matched to its dim. Labels are METADATA, not data: no
    # planner pass reads them (grid_equal ignores them), so planning
    # stays grid-identity-trivial while label selection, labelled
    # output and dt-aware scans become expressible.
    labels = S7::class_list
  ),
  constructor = function(crs, transform, extent, dims, dtype, labels = list()) {
    if (!is.character(crs) || length(crs) != 1L || !nzchar(crs)) {
      cli::cli_abort("{.arg crs} must be a single non-empty string")
    }
    nm <- names(dims) # as.integer() strips names; keep them
    dims <- as.integer(dims)
    names(dims) <- if (is.null(nm)) .dim_names[seq_along(dims)] else nm
    S7::new_object(
      S7::S7_object(),
      crs = .canon_crs(crs),
      transform = as.numeric(transform),
      extent = as.numeric(extent),
      dims = dims,
      dtype = dtype,
      labels = labels
    )
  },
  validator = function(self) {
    if (length(self@labels)) {
      lnm <- names(self@labels)
      if (
        is.null(lnm) ||
          anyDuplicated(lnm) ||
          !all(lnm %in% setdiff(names(self@dims), c("x", "y")))
      ) {
        return(paste0(
          "`labels` must be named by non-spatial dims ",
          "present in `dims`"
        ))
      }
      for (nm2 in lnm) {
        v <- self@labels[[nm2]]
        if (!is.character(v) || length(v) != self@dims[[nm2]]) {
          return(.glue(
            "`labels${nm2}` must be a character vector of length ",
            "{self@dims[[nm2]]}"
          ))
        }
      }
    }
    if (length(self@transform) != 6L) {
      return("`transform` must be length 6 (GDAL geotransform)")
    }
    if (length(self@extent) != 4L) {
      return("`extent` must be length 4 (xmin, ymin, xmax, ymax)")
    }
    if (
      self@extent[1L] >= self@extent[3L] ||
        self@extent[2L] >= self@extent[4L]
    ) {
      return("`extent` must satisfy xmin < xmax and ymin < ymax")
    }
    if (
      length(self@dims) < 2L || length(self@dims) > 4L || any(self@dims <= 0L)
    ) {
      return("`dims` must have 2-4 positive entries")
    }
    nm <- names(self@dims)
    if (
      is.null(nm) ||
        !identical(nm[1:2], c("x", "y")) ||
        anyDuplicated(nm) ||
        !all(nm %in% .dim_names)
    ) {
      return(paste0(
        "`dims` must be named: first two \"x\", \"y\"; ",
        "extras from \"t\", \"band\""
      ))
    }
    if (!dtype_valid(self@dtype)) {
      return(paste0(
        "`dtype` must be one of: ",
        paste(.garry_dtypes, collapse = ", ")
      ))
    }
    gt <- self@transform
    if (gt[3L] != 0 || gt[5L] != 0) {
      return(
        "rotated grids are not supported (transform[3] and transform[5] must be 0)"
      )
    }
    if (gt[2L] <= 0 || gt[6L] >= 0) {
      return("grids must be north-up (transform[2] > 0, transform[6] < 0)")
    }
    # Coherence: extent must be derivable from transform + dim.
    nx <- self@dims[1L]
    ny <- self@dims[2L]
    tol <- 1e-6 * max(abs(gt[2L]), abs(gt[6L]))
    derived <- c(
      gt[1L], # xmin
      gt[4L] + ny * gt[6L], # ymin
      gt[1L] + nx * gt[2L], # xmax
      gt[4L]
    ) # ymax
    if (any(abs(derived - self@extent) > tol)) {
      return(.glue(
        "`extent` does not agree with `transform` + `dim` ",
        "(expected [{paste(format(derived), collapse = ', ')}])"
      ))
    }
    NULL
  }
)

#' Convenience constructor: derive the transform from extent + dims (or res).
#'
#' Give the pixel grid either directly as `dims` (nx, ny) or as `res` (pixel
#' size), from which `dims` is derived and the `extent` snapped to a whole number
#' of pixels. Exactly one of the two.
#'
#' @param crs CRS string in any GDAL-interpretable form.
#' @param extent Numeric length 4: xmin, ymin, xmax, ymax.
#' @param dims Integer dimensions `c(nx, ny)`. Provide this OR `res`, not both.
#' @param dtype dtype string from the garry vocabulary.
#' @param res Pixel resolution in the units of `crs`: a scalar (square pixels) or
#'   `c(xres, yres)`. Derives `dims` from `extent` and snaps `extent` to a whole
#'   number of pixels (anchored at the top-left, so the resolution is exactly
#'   `res`). Provide this OR `dims`, not both.
#' @return A `GridSpec`.
#' @seealso [grid_from_bbox()] and [grid_from_src()], the higher-level
#'   constructors that derive a grid from an area of interest;
#'   [GridSpec()], the underlying class constructor.
#' @export
grid_spec <- function(crs, extent, dims = NULL, dtype = "f32", res = NULL) {
  extent <- as.numeric(extent)
  if (is.null(dims) == is.null(res)) {
    cli::cli_abort(c(
      "Provide exactly one of {.arg dims} or {.arg res}.",
      "i" = "{.arg dims} sets the pixel grid directly; {.arg res} derives it from {.arg extent}."
    ))
  }
  if (!is.null(res)) {
    res <- rep_len(as.numeric(res), 2L) # scalar (square) or c(xres, yres)
    if (any(res <= 0)) {
      cli::cli_abort("{.arg res} must be positive.")
    }
    dims <- c(
      round((extent[3L] - extent[1L]) / res[1L]),
      round((extent[4L] - extent[2L]) / res[2L])
    )
    if (any(dims < 1L)) {
      cli::cli_abort(
        "{.arg res} is coarser than {.arg extent}; no whole pixels fit."
      )
    }
    # Snap the extent to a whole number of `res` pixels, anchored at the
    # top-left (xmin, ymax), so the derived resolution is exactly `res`.
    extent <- c(
      extent[1L],
      extent[4L] - dims[2L] * res[2L],
      extent[1L] + dims[1L] * res[1L],
      extent[4L]
    )
  }
  dims <- as.integer(dims)
  dx <- (extent[3L] - extent[1L]) / dims[1L]
  dy <- (extent[4L] - extent[2L]) / dims[2L]
  GridSpec(
    crs = crs,
    transform = c(extent[1L], dx, 0, extent[4L], 0, -dy),
    extent = extent,
    dims = dims,
    dtype = dtype
  )
}

# -- Equality -----------------------------------------------------------------

# Tolerance on transforms and extents, in the CRS's own units.
.grid_tol <- 1e-9

#' Structural equality of two grids (geometry only, not dtype).
#'
#' Transforms and extents match to within 1e-9 in the CRS's units; dtype and
#' axis labels are ignored.
#'
#' @param a,b `GridSpec` objects.
#' @return `TRUE` or `FALSE`.
#' @seealso [grid_diff()], which describes how two grids differ.
#' @export
grid_equal <- function(a, b) {
  crs_equal(a@crs, b@crs) &&
    all(abs(a@transform - b@transform) < .grid_tol) &&
    all(abs(a@extent - b@extent) < .grid_tol) &&
    length(a@dims) == length(b@dims) &&
    all(a@dims == b@dims) &&
    identical(names(a@dims), names(b@dims))
}

#' Describe how two grids differ.
#'
#' The diagnostic companion to [grid_equal()]: names the FIRST differing
#' component (CRS, resolution, extent offset in pixels, dims) so a
#' "grids differ" abort tells the user what to fix rather than only that
#' something is wrong. Embedded in every alignment error.
#'
#' @param a,b `GridSpec` objects.
#' @return A single character description; `"grids are equal"` when
#'   [grid_equal()] holds.
#' @export
grid_diff <- function(a, b) {
  if (!crs_equal(a@crs, b@crs)) {
    return("CRS differs")
  }
  ra <- c(a@transform[[2L]], -a@transform[[6L]])
  rb <- c(b@transform[[2L]], -b@transform[[6L]])
  if (any(abs(ra - rb) > .grid_tol)) {
    return(.glue(
      "resolution differs: {format(ra[[1L]])} x {format(ra[[2L]])}",
      " vs {format(rb[[1L]])} x {format(rb[[2L]])}"
    ))
  }
  if (any(abs(a@extent - b@extent) > .grid_tol)) {
    off <- (b@extent - a@extent) / c(ra[[1L]], ra[[2L]], ra[[1L]], ra[[2L]])
    return(.glue(
      "extents differ by {formatC(max(abs(off[c(1L, 3L)])), format = 'g', digits = 3, width = 1)}",
      " px in x, {formatC(max(abs(off[c(2L, 4L)])), format = 'g', digits = 3, width = 1)} px in y"
    ))
  }
  if (
    length(a@dims) != length(b@dims) ||
      any(a@dims != b@dims) ||
      !identical(names(a@dims), names(b@dims))
  ) {
    fmt <- function(d) paste(paste0(names(d), "=", d), collapse = ",")
    return(.glue("dims differ: ({fmt(a@dims)}) vs ({fmt(b@dims)})"))
  }
  "grids are equal"
}

# Internal: same CRS, spatial dims and affine transform; non-spatial
# dims and dtype ignored (a stack and its median share spatial
# geometry). Used by the planner's stage-merge pass.
.spatial_equal <- function(a, b) {
  crs_equal(a@crs, b@crs) &&
    all(abs(a@transform - b@transform) < .grid_tol) &&
    identical(unname(a@dims[c("x", "y")]), unname(b@dims[c("x", "y")]))
}

# A grid's outer dims: every dim but x and y.
.grid_outer <- function(grid) {
  d <- grid@dims
  d[!names(d) %in% c("x", "y")]
}

# Planes of a grid: the product of its outer dims, 1 for a plain raster.
.grid_planes <- function(grid) {
  max(1, prod(.grid_outer(grid)))
}

# Internal: same grid, different dtype (dtype promotion on binary ops,
# float promotion on reductions and nodata sources).
.grid_retype <- function(grid, dtype) {
  if (identical(grid@dtype, dtype)) {
    return(grid)
  }
  GridSpec(
    crs = grid@crs,
    transform = grid@transform,
    extent = grid@extent,
    dims = grid@dims,
    dtype = dtype,
    labels = grid@labels
  )
}

# Internal: same grid with one non-spatial axis (re)labelled. NULL
# labels (or a length mismatch, e.g. unnamed layers) leave the grid
# unchanged rather than erroring: labels are best-effort metadata.
.grid_relabel <- function(grid, dim, labels) {
  if (
    is.null(labels) ||
      !dim %in% names(grid@dims) ||
      length(labels) != grid@dims[[dim]] ||
      !all(nzchar(labels))
  ) {
    return(grid)
  }
  lb <- grid@labels
  lb[[dim]] <- as.character(labels)
  GridSpec(
    crs = grid@crs,
    transform = grid@transform,
    extent = grid@extent,
    dims = grid@dims,
    dtype = grid@dtype,
    labels = lb
  )
}

# Internal: the labels of a single-layer-axis grid, for labelled output
# ((t,y,x) or (band,y,x) results): the one non-spatial dim's labels, or
# NULL when absent/ambiguous.
.grid_layer_labels <- function(grid) {
  nsd <- setdiff(names(grid@dims), c("x", "y"))
  if (length(nsd) != 1L) {
    return(NULL)
  }
  grid@labels[[nsd]]
}
