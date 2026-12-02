# Range fetch: a read stage's bytes of a remote COG, fetched before its reads.
#
# A remote read waits on its file's round trips, window by window, and each
# reader waits on its own. A stage over a remote cloud-optimised GeoTIFF
# instead lists the bytes its reads will take: the file's header and its
# windows' tiles, as plan_reads() finds them. A run's stages' ranges are
# packed into fetch tasks on the read pool, each one call that reads several
# files' ranges into local blob files on tmpfs, the files in parallel and
# each file's ranges requested together (gdalraster's vsi_read_ranges(),
# VSIFReadMultiRangeL()). The stage's reads then open a sparse mirror of the
# file (GDAL's /vsisparse/): an XML map of the file whose fetched ranges come
# from the blobs and whose gaps come from the remote file at the same
# offsets. GDAL reads and decodes the mirror as it would the file.
#
# A byte the plan missed is read from the remote file, as before: the mirror
# cannot read a wrong byte, and a miss costs a round trip, not the result.
# Planning aims for no misses (gdal_cog_tile_ranges() follows GTiff's own
# ranges), and the tests hold it to that.

# A fetch task's bytes, at most: a run's ranges are packed into tasks of
# about this size, so a large run spreads over the read pool and a small one
# is one task, one call. On two CPUs, ten days of MUR SST (20 MB) ran as fast
# in one task as in a task a reader.
.fetch_ranges_task_bytes <- 32 * 2^20

# Ranges closer than this merge: one request in place of two costs the gap's
# bytes, well under a round trip's worth.
.fetch_ranges_gap <- 65536

# A mirror's regions, at most, so the gap widens until merged ranges fit:
# GDAL opens a handle for each region a read reaches.
.fetch_ranges_max_regions <- 256L

# Could read stage `s` be range fetched, as far as its source node shows? It
# must read a source, a plain or decimating read of a file or a warp of one,
# that is remote and that its opener saw, unless garry.fetch is "direct". A
# source given its grid is not opened before its reads (lazy_source()), so it
# is not opened to plan them either. Cheap: no read arguments, no open.
.fetch_ranges_candidate <- function(graph, s) {
  if (garry_opt("fetch") == "direct" || !s@kind %in% c("source_read", "warp")) {
    return(FALSE)
  }
  node <- graph_get(graph, s@members[[1L]])
  snode <- if (s@kind == "warp") graph_get(graph, node@parents[[1L]]) else node
  S7::S7_inherits(snode, SourceNode) &&
    length(snode@stored) > 0L &&
    length(snode@path) == 1L &&
    .gdal_is_remote(snode@path)
}

# The remote COG a range fetch of read stage `s` would mirror (`ra`, its read
# arguments), or NULL for a stage that reads otherwise: a candidate
# (.fetch_ranges_candidate()) whose route reads one remote COG
# (gdal_cog_fetchable()). The list holds the remote `file`, its `route` and
# its `open_options`.
.fetch_ranges_source <- function(graph, s, ra) {
  if (!.fetch_ranges_candidate(graph, s)) {
    return(NULL)
  }
  node <- graph_get(graph, s@members[[1L]])
  snode <- if (s@kind == "warp") graph_get(graph, node@parents[[1L]]) else node
  route <- .plan_read_route(s, snode, ra)
  if (!route %in% c("read", "direct", "warp")) {
    return(NULL)
  }
  file <- if (route == "warp") snode@path else ra$path
  oo <- snode@open_options
  if (length(file) != 1L || !gdal_cog_fetchable(file, oo)) {
    return(NULL)
  }
  list(file = file, route = route, open_options = oo)
}

# The range fetch of read stage `s` (`ra`, its read arguments), or NULL for a
# stage that reads otherwise (.fetch_ranges_source()). The list holds the
# remote `file`, its `route`, its `size` in bytes, and the merged ranges
# `start`, `end` to fetch: the header up to the first tile's data, or what an
# open ingests, and the tiles of every window the stage reads, warps by whole
# blocks of their warped VRT.
.fetch_ranges_plan <- function(graph, s, ra) {
  src <- .fetch_ranges_source(graph, s, ra)
  if (is.null(src)) {
    return(NULL)
  }
  file <- src$file
  oo <- src$open_options
  head_end <- gdal_cog_data_start(file, oo)
  if (is.na(head_end)) {
    return(NULL)
  }
  # an open reads the file's first GDAL_INGESTED_BYTES_AT_OPEN bytes,
  # whatever its header holds: a read daemon's open, this many
  # (garry_gdal_config()), past MUR SST's 29 KB header
  head_end <- max(head_end, as.numeric(.gdal_open_bytes_least))
  win <- .plan_stage_reads(graph, s, by_block = TRUE)
  win <- win[!is.na(win$tile_x0), , drop = FALSE]
  tiles <- unique(do.call(
    rbind,
    c(
      list(data.frame(tx = numeric(0), ty = numeric(0))),
      lapply(seq_len(nrow(win)), function(i) {
        expand.grid(
          tx = seq(win$tile_x0[[i]], win$tile_x1[[i]]),
          ty = seq(win$tile_y0[[i]], win$tile_y1[[i]])
        )
      })
    )
  ))
  level <- if (nrow(win)) win$overview[[1L]] else NA_integer_
  loo <- if (is.na(level)) oo else c(oo, .glue("OVERVIEW_LEVEL={level} only"))
  bands <- if (nrow(win)) {
    unique(as.integer(strsplit(win$band[[1L]], ",", fixed = TRUE)[[1L]]))
  } else {
    integer(0)
  }
  rng <- do.call(
    rbind,
    c(
      list(data.frame(start = 0, end = head_end)),
      lapply(bands, function(b) {
        if (nrow(tiles)) gdal_cog_tile_ranges(file, b, tiles$tx, tiles$ty, loo)
      })
    )
  )
  size <- gdal_file_size(file)
  m <- .fetch_ranges_merge(rng$start, rng$end, size)
  list(
    file = file,
    route = src$route,
    size = size,
    start = m$start,
    end = m$end
  )
}

# Ranges [start, end) clipped to a file of `size` bytes and merged where they
# overlap or lie within `gap` bytes, the gap doubling until at most
# `max_regions` / 2 ranges remain (each also leaves a gap region in the
# mirror). Sorted by start.
.fetch_ranges_merge <- function(
  start,
  end,
  size,
  gap = .fetch_ranges_gap,
  max_regions = .fetch_ranges_max_regions
) {
  start <- pmax(0, start)
  end <- pmin(size, end)
  keep <- end > start
  o <- order(start[keep])
  start <- start[keep][o]
  end <- end[keep][o]
  repeat {
    if (!length(start)) {
      return(list(start = numeric(0), end = numeric(0)))
    }
    # a range opens a new run where it starts past every earlier end by more
    # than the gap
    reach <- cummax(end)
    new_run <- c(TRUE, start[-1L] > reach[-length(reach)] + gap)
    run <- cumsum(new_run)
    s <- start[new_run]
    e <- as.numeric(tapply(end, run, max))
    if (length(s) <= max_regions %/% 2L) {
      return(list(start = s, end = e))
    }
    gap <- gap * 2
  }
}

# Merged ranges of one or more files (`file`, from 1) packed into fetch tasks
# of about `task_bytes` each, a range longer than that split between tasks:
# one row per piece, in the order given, with its `file`, its `task` (from 1)
# and its offset (`at`) in the blob that holds the task's pieces of its file.
.fetch_ranges_pieces <- function(
  start,
  end,
  task_bytes = .fetch_ranges_task_bytes,
  file = rep(1L, length(start))
) {
  cut <- lapply(seq_along(start), function(i) {
    b <- seq(start[[i]], end[[i]], by = task_bytes)
    b <- unique(c(b, end[[i]]))
    cbind(b[-length(b)], b[-1L], file[[i]])
  })
  p <- do.call(rbind, c(list(matrix(numeric(0), 0L, 3L)), cut))
  len <- p[, 2L] - p[, 1L]
  # a new task starts where the pieces so far reach the task size
  task <- integer(length(len))
  acc <- 0
  k <- 1L
  for (i in seq_along(len)) {
    if (acc > 0 && acc + len[[i]] > task_bytes) {
      k <- k + 1L
      acc <- 0
    }
    task[[i]] <- k
    acc <- acc + len[[i]]
  }
  fid <- as.integer(p[, 3L])
  at <- stats::ave(len, task, fid, FUN = function(x) cumsum(x) - x)
  data.frame(file = fid, start = p[, 1L], end = p[, 2L], task = task, at = at)
}

# The /vsisparse/ XML of a mirror of remote file `remote` (`size` bytes): its
# `pieces` (.fetch_ranges_pieces(), with the path of each one's `blob`), and
# every byte between them from the remote file at its own offset.
.fetch_ranges_xml <- function(remote, size, pieces) {
  num <- function(x) formatC(x, format = "f", digits = 0)
  region <- function(file, dst, src, len) {
    .glue(
      "<SubfileRegion><Filename relative=\"0\">{.xml_escape(file)}</Filename>",
      "<DestinationOffset>{num(dst)}</DestinationOffset>",
      "<SourceOffset>{num(src)}</SourceOffset>",
      "<RegionLength>{num(len)}</RegionLength></SubfileRegion>"
    )
  }
  ends <- c(0, pieces$end)
  starts <- c(pieces$start, size)
  gap <- starts > ends
  fetched <- if (nrow(pieces)) {
    region(
      pieces$blob,
      pieces$start,
      pieces$at,
      pieces$end - pieces$start
    )
  }
  holes <- if (any(gap)) {
    region(.gdal_href(remote), ends[gap], ends[gap], starts[gap] - ends[gap])
  }
  c(
    "<VSISparseFile>",
    .glue("<Length>{num(size)}</Length>"),
    fetched,
    holes,
    "</VSISparseFile>"
  )
}

# Read arguments `ra` of a stage, `route` (.fetch_ranges_plan()), reading the
# mirror `mirror` (a /vsisparse/ path) in place of remote file `file`. A plain
# or decimating read opens the mirror. A warp reads a copy of its warped VRT,
# written to `vrt`, whose source is the mirror. Its prefetch is dropped: the
# mirror is local.
.fetch_ranges_rewrite <- function(ra, route, file, mirror, vrt) {
  if (route != "warp") {
    ra$path <- mirror
    return(ra)
  }
  xml <- readLines(ra$path, warn = FALSE)
  named <- .xml_escape(.gdal_href(file))
  if (!any(grepl(named, xml, fixed = TRUE))) {
    cli::cli_abort(
      "The warped VRT {.path {ra$path}} does not name its source as expected.",
      class = c("garry_internal_error", "garry_error")
    )
  }
  writeLines(gsub(named, .xml_escape(mirror), xml, fixed = TRUE), vrt)
  ra$path <- vrt
  ra$prefetch <- NULL
  ra
}

# Would the scheduler fetch stage `s`'s bytes (.fetch_ranges_plan())? The
# read-only route then leaves the stage to the scheduler, as for a fetched
# mosaic (.read_would_fetch()).
.read_would_fetch_ranges <- function(graph, s, ra) {
  !is.null(.fetch_ranges_source(graph, s, ra))
}
