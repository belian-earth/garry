#' @include plan.R node.R generics.R ops.R options.R
#' @importFrom rlang %||%
#' @keywords internal
NULL

# ---------------------------------------------------------------------------
# Planner passes (decisions D10-D12). Run by collect(); pure functions of
# the IR graph. Two phases:
#   1. assignment : every reachable node lands in a stage (fusion,
#                    reduce decomposition, warp barriers);
#   2. finalise   : per-stage exports, composed closures, halo, focal
#                    placement check, chunking, export as Plan.
#
# Stage output contract: every stage closure returns a NAMED LIST keyed
# by node id (its "exports": members consumed by other stages, plus the
# stage tail). Consumers fetch by node id, so fusion decisions can never
# orphan an externally-referenced member.
# ---------------------------------------------------------------------------

# A warp reads its source itself, so only a source can be warped.
.warp_refusal <- function(call = rlang::caller_env()) {
  .garry_error(
    paste0(
      "warping a computed raster is not supported: align_to() ",
      "sources before computing on them, or materialise to disk ",
      "first (write_tif() / materialise())."
    ),
    "garry_warp_unsupported_error",
    call = call
  )
}

# Structured, cli-formatted garry error. `msg` is taken literally (interpolated
# once), so caller-built strings with stray braces are safe; the condition
# carries `class` plus "garry_error" and points at the calling function.
.garry_error <- function(msg, class, call = rlang::caller_env()) {
  cli::cli_abort("{msg}", class = c(class, "garry_error"), call = call)
}

# -- Chunk array layout (D13 + D7) --------------------------------------------

# 2D chunks are [y, x] matrices; outer dims stack before y in grid-dims
# order, e.g. (t, y, x).
.dim_layout <- function(dim_names) {
  c(setdiff(dim_names, c("x", "y")), "y", "x")
}

.dim_margins <- function(dim_names, over) {
  match(over, .dim_layout(dim_names))
}

# -- Node evaluation (shared by oracle tests and the Phase 5 executor) --------

.apply_reduce <- function(op, x, margins, nan_rm) {
  switch(
    op,
    sum = g_sum(x, dims = margins, nan_rm = nan_rm),
    mean = g_mean(x, dims = margins, nan_rm = nan_rm),
    min = .nan_if_empty(g_min(x, dims = margins, nan_rm = nan_rm), x, margins, nan_rm),
    max = .nan_if_empty(g_max(x, dims = margins, nan_rm = nan_rm), x, margins, nan_rm),
    median = g_median(x, dims = margins, nan_rm = nan_rm),
    count = g_count(x, dims = margins),
    .garry_error(
      paste0("reduction op not executable: ", op),
      "garry_reduce_unsupported_error"
    )
  )
}

# reduce_over() keeps an all-nodata pixel nodata for min/max, as mean and
# median already do. The g_min/g_max primitives return the XLA identity
# (+/-Inf) instead, which chunk partials combine through, so the remap
# lives here and in the combine step. Integer results hold no NaN and pass
# through.
.nan_if_empty <- function(r, x, margins, nan_rm) {
  float <- if (.g_traced(r)) {
    .g_dtype(r) %in% c("f16", "bf16", "f32", "f64")
  } else {
    is.double(r)
  }
  if (!nan_rm || !float) {
    return(r)
  }
  g_ifelse(g_count(x, dims = margins) > 0, r, NaN)
}

# A custom reducer's MLP weight matrices, empty for any other reducer.
.mlp_weights <- function(n) {
  w <- environment(n@fn[[1L]])$weights
  if (is.list(w) && length(w) && all(vapply(w, is.matrix, logical(1)))) w else list()
}

# Is any of `members` a node of class `cls`?
.has_member <- function(graph, members, cls) {
  any(vapply(members, function(id) S7::S7_inherits(graph_get(graph, id), cls), logical(1)))
}

# Does this node make its stage a NARROW halo stage (no new external
# inputs fused in; see the has_focal fusion guard)? Unweighted focals
# and patch kernels; weighted (differentiable) focals are exempt
# because the v1 gradient tape needs the whole loss in one stage.
.node_halo_narrow <- function(node) {
  (S7::S7_inherits(node, FocalNode) && length(node@weights) == 0L) ||
    S7::S7_inherits(node, PatchNode)
}

# The (dy, dx) rows of the shifts a focal node's fn receives: its own
# offsets, or the full square, row-major over (dy, dx).
.focal_offsets <- function(node) {
  if (length(node@offsets) > 0L) {
    return(node@offsets)
  }
  r <- node@radius
  o <- expand.grid(dx = -r:r, dy = -r:r)
  cbind(dy = o$dy, dx = o$dx)
}

# Evaluate one IR node given its parent chunk values. Focal members
# consume `radius` cells of padding via shifted slices (halo contract in
# plan.R), so array shapes track the remaining pad implicitly.
.eval_node <- function(node, pv, parent_dim_names) {
  if (S7::S7_inherits(node, MapNode)) {
    do.call(node@fn, pv)
  } else if (S7::S7_inherits(node, FocalNode)) {
    x <- pv[[1L]]
    r <- node@radius
    # window from the LAST two (spatial) dims: focal ops vectorise over
    # leading dims (a (band, y, x) cube filters every channel at once)
    sh <- if (.g_traced(x)) .g_shape(x) else dim(x)
    nr <- sh[[length(sh) - 1L]] - 2L * r
    nc <- sh[[length(sh)]] - 2L * r
    offsets <- .focal_offsets(node)
    shifts <- lapply(seq_len(nrow(offsets)), function(i) {
      g_shift_slice(x, offsets[[i, 1L]], offsets[[i, 2L]], nr, nc, r)
    })
    if (length(node@weights) > 0L) {
      Reduce(`+`, Map(function(s2, w) s2 * w, shifts, as.list(node@weights)))
    } else {
      node@fn(shifts)
    }
  } else if (S7::S7_inherits(node, PatchNode)) {
    # fn is size-preserving on the padded window; the evaluator trims
    # the consumed halo ring, mirroring the focal shift contract.
    x <- pv[[1L]]
    r <- node@radius
    sh <- if (.g_traced(x)) .g_shape(x) else dim(x)
    nr <- sh[[length(sh) - 1L]] - 2L * r
    nc <- sh[[length(sh)]] - 2L * r
    g_shift_slice(node@fn(x), 0L, 0L, nr, nc, r)
  } else if (S7::S7_inherits(node, StackNode)) {
    g_stack(pv)
  } else if (S7::S7_inherits(node, ReduceNode)) {
    margins <- .dim_margins(parent_dim_names, node@over)
    if (length(node@fn)) {
      # custom anvl reducer
      node@fn[[1L]](pv[[1L]], margins)
    } else {
      .apply_reduce(node@op, pv[[1L]], margins, node@nan_rm)
    }
  } else if (S7::S7_inherits(node, ScanNode)) {
    # Body contract: fn(xs, margin) over the LIST of parent values; the
    # scanned axis survives, so the output keeps the parent's shape. A
    # body with a third formal additionally receives the scanned axis's
    # labels (GridSpec labels; NULL when unlabelled), so irregular-dt
    # smoothers can derive their spacing instead of closing over it.
    body <- node@fn[[1L]]
    m <- .dim_margins(parent_dim_names, node@over)
    if (length(formals(body)) >= 3L) {
      body(pv, m, node@grid@labels[[node@over]])
    } else {
      body(pv, m)
    }
  } else {
    .garry_error(
      paste0(
        "node class not executable in a compute stage: ",
        class(node)[[1L]]
      ),
      "garry_plan_error"
    )
  }
}

# The window a node's dtype is traced on: a parent's outer dims, then its
# y and x no larger than a chunk could be. Kernels are shape-polymorphic
# in the plane, and a chunk's shape does not exist until the plan does.
.trace_shape <- function(grid) {
  d <- grid@dims
  c(.grid_outer(grid), min(d[["y"]], 4096L), min(d[["x"]], 4096L))
}

# The dtype `node` really returns over parents on these grids, so the
# graph, every executor and every writer agree on one: an unsigned input
# computes in its carrier (.carrier_dtype), so a kernel that returns the
# carrier declares it, since its values need not fit the unsigned dtype.
# A logical keeps `node@grid@dtype`, what its inputs promote to, and the
# node stores it as 0/1. A node that cannot be traced here would
# fail in its stage too, later, so the failure is raised now. The last
# answer is kept: one fn over a dataset's bands, slices or groups meets
# the same inputs thousands of times, and a large kernel traces for
# seconds.
.node_dtype <- function(node, parent_grids) {
  pdims <- names(parent_grids[[1L]]@dims)
  dtypes <- vapply(parent_grids, function(g) g@dtype, character(1))
  shapes <- lapply(parent_grids, .trace_shape)
  over <- if (!S7::S7_inherits(node, MapNode)) node@over
  id <- list(
    class(node)[[1L]],
    .fn_identity(node@fn),
    over,
    pdims,
    dtypes,
    shapes,
    node@grid@dtype,
    if (length(over)) node@grid@labels[[over[[1L]]]],
    .default_dtype_tag()
  )
  if (identical(.garry_state$node_dtype$id, id)) {
    return(.garry_state$node_dtype$dtype)
  }
  real <- tryCatch(
    .kernel_out_dtype(
      function(inputs) .eval_node(node, inputs, pdims),
      dtypes,
      shapes
    ),
    error = function(e) {
      why <- conditionMessage(e)
      reducer <- S7::S7_inherits(node, ReduceNode)
      cli::cli_abort(
        c(
          "cannot work out the dtype {.arg {if (reducer) 'op' else 'fn'}} returns.",
          "x" = "tracing it failed: {why}",
          "i" = if (!reducer) "Fix {.arg fn}, or pass {.arg dtype} to declare its output."
        ),
        class = c("garry_kernel_error", "garry_error"),
        call = NULL
      )
    }
  )
  dtype <- if (real == "bool") node@grid@dtype else .from_anvl_dtype(real)
  .garry_state$node_dtype <- list(id = id, dtype = dtype)
  dtype
}

# Trim `d` cells of padding from every side (centered slice) of the
# LAST two (spatial) dims; leading dims (t/band cubes) pass in full.
.trim_to_pad <- function(x, d) {
  d <- as.integer(d)
  if (d == 0L) {
    return(x)
  }
  sh <- if (.g_traced(x)) .g_shape(x) else dim(x)
  if (is.null(sh)) {
    sh <- length(x)
  }
  nr <- sh[[length(sh) - 1L]] - 2L * d
  nc <- sh[[length(sh)]] - 2L * d
  if (.g_traced(x) || length(sh) == 2L) {
    return(g_shift_slice(x, 0L, 0L, nr, nc, d))
  }
  # untraced (outer, y, x) cube
  idx <- c(
    rep(list(quote(expr = )), length(sh) - 2L),
    list((d + 1L):(d + nr), (d + 1L):(d + nc))
  )
  do.call(`[`, c(list(x), idx, list(drop = FALSE)))
}

# Content identity of a closure for signature hashes: formals, the
# body EXPRESSION (never bytecode) and the captured bindings .slim_fn
# would ship, captured functions reduced the same way. Serialising the
# closure object is not stable: the interpreter stamps a closure's
# header the first time it is called (JIT bookkeeping) and some R
# versions carry that stamp through `environment<-`, and compiled
# bodies serialise version-specific bytecode. Source references are
# dropped too: a package installed with R_KEEP_PKG_SOURCE=yes (the
# r-lib CI workflows) attaches them to every closure, and they carry
# the install path plus a lazily populated srcfile environment.
# Measured: the same scalar map signed differently before and after
# its first plan on every CI runner, splitting one kernel's jit-cache
# key in two, while hashing the same across a whole local suite.
.fn_identity <- function(fn, seen = new.env(parent = emptyenv())) {
  # an array's handle is a pointer, and a list or environment can hold one
  if (.g_is_array(fn)) {
    return(.g_array_identity(fn))
  }
  if (is.list(fn)) {
    out <- lapply(fn, .fn_identity, seen = seen)
    attributes(out) <- attributes(fn)
    return(out)
  }
  if (is.primitive(fn)) {
    return(list(primitive = deparse(fn)))
  }
  if (!is.function(fn) && !is.environment(fn)) {
    return(fn)
  }
  # A closure or environment can reach itself: its first visit counts its
  # content, and a later one is a mark, which ends the walk.
  addr <- rlang::obj_address(fn)
  if (!is.null(seen[[addr]])) {
    return(list(seen = TRUE))
  }
  seen[[addr]] <- TRUE
  if (is.environment(fn)) {
    named <- environmentName(fn)
    if (nzchar(named)) {
      return(list(env = named))
    }
    return(lapply(as.list(fn, all.names = TRUE, sorted = TRUE), .fn_identity, seen = seen))
  }
  frees <- codetools::findGlobals(fn, merge = FALSE)
  f <- utils::removeSource(.slim_fn(fn, frees))
  env <- environment(f)
  captures <- list()
  if (!is.null(env) && !isNamespace(env) && !identical(env, globalenv())) {
    captures <- lapply(
      as.list(env, all.names = TRUE, sorted = TRUE),
      .fn_identity,
      seen = seen
    )
  }
  # Globals resolve at trace time, so their values decide the program.
  reads <- .global_reads(unique(as.character(unlist(frees))), env)
  list(
    formals = formals(f),
    body = body(f),
    captures = captures,
    globals = lapply(mget(reads, envir = globalenv()), .fn_identity, seen = seen)
  )
}

# Which of `vars` resolve in the session's global environment from `env`:
# those it binds that no frame on the way binds first, whether a capture
# or a namespace.
.global_reads <- function(vars, env) {
  bound <- function(e) vapply(vars, exists, logical(1), envir = e, inherits = FALSE)
  while (!identical(env, globalenv())) {
    if (identical(env, emptyenv())) {
      return(character(0))
    }
    vars <- vars[!bound(env)]
    env <- parent.env(env)
  }
  vars[bound(env)]
}

# Rebind a user node fn onto a minimal environment holding only its
# free variables (found via codetools), parented on globalenv(). Node
# fns otherwise capture their construction environment, which typically
# references LazyRasters and through them the ENTIRE graph: one such
# closure serialized at ~117 MB in a 500-node plan, which a closure kernel
# ships to every daemon. Programs need it too, for identity. g_* calls
# resolve through globalenv() (garry attached), as they do on a daemon.
.slim_fn <- function(fn, frees = NULL) {
  if (!is.function(fn) || is.primitive(fn)) {
    return(fn)
  }
  env <- environment(fn)
  if (is.null(env) || identical(env, globalenv()) || isNamespace(env)) {
    return(fn)
  }
  frees <- frees %||% codetools::findGlobals(fn, merge = FALSE)
  # Reparent onto the closure's terminal environment: a namespace when
  # the chain ends in one (serialises by reference and keeps unexported
  # helpers resolvable on daemons and in sessions where the package is
  # not attached -- e.g. garry's own factory bodies like bilateral_focal),
  # else globalenv.
  terminal <- env
  while (
    !identical(terminal, globalenv()) &&
      !identical(terminal, emptyenv()) &&
      !isNamespace(terminal)
  ) {
    terminal <- parent.env(terminal)
  }
  if (!isNamespace(terminal)) {
    terminal <- globalenv()
  }
  e <- new.env(parent = terminal)
  for (v in unique(unlist(frees))) {
    # Copy only bindings that live BELOW globalenv/namespace boundaries
    # (true captures); package and global bindings resolve at run time.
    scope <- env
    while (
      !identical(scope, globalenv()) &&
        !identical(scope, emptyenv()) &&
        !isNamespace(scope)
    ) {
      if (exists(v, envir = scope, inherits = FALSE)) {
        assign(v, get(v, envir = scope), envir = e)
        break
      }
      scope <- parent.env(scope)
    }
  }
  environment(fn) <- e
  fn
}

# The members that put a parent's ring back to nodata before they read it: the
# windows (focal and patch members) over another member. A stage input needs
# nothing, as the read or a stage boundary left its cells past the raster at
# nodata. A member has computed those cells, and a NaN-ignoring window, a
# NaN-filling map, an integer cast or a count makes real-looking values of
# them, which the next window would read as data. One compiled kernel serves
# every chunk of a stage, so where the raster ends reaches it as a run-time
# input (.ring_cells), after its stage inputs, and only a stage with such a
# window takes it.
.ring_windows <- function(graph, members, input_nodes) {
  Filter(
    function(id) {
      node <- graph_get(graph, id)
      required_halo(node) > 0L && !node@parents[[1L]] %in% input_nodes
    },
    members
  )
}

.takes_ring <- function(graph, s) {
  length(.ring_windows(graph, s@members, s@input_nodes)) > 0L
}

# The map members a stage materialises at a barrier (.g_barrier): those
# read two or more times within the stage, by maps, band stacks and
# exports only. XLA CPU fuses a map's cheap arithmetic into each such
# reader and materialises the costly ops beneath it (gathers, exps,
# divides) one by one, so every reader re-reads each of those buffers and
# recomputes the arithmetic over them: a map of five table lookups read
# three ways became five buffers read three times. A barrier materialises
# the map's value once instead, as a stage boundary would without the trip
# through the store. A reduction, scan, window or model reads its input
# through a fusion of its own, which recomputes a map more cheaply than
# it reads one back: a barrier under a median and a max of one NDVI cube
# cost 5 %. So a map with such a reader, and every reducer, is left to XLA.
.stage_barrier_maps <- function(graph, members, exports) {
  keys <- .key(members)
  readers <- stats::setNames(vector("list", length(members)), keys)
  for (id in members) {
    for (p in unique(.key(graph_get(graph, id)@parents))) {
      if (p %in% keys) {
        readers[[p]] <- c(readers[[p]], list(graph_get(graph, id)))
      }
    }
  }
  exported <- .key(unlist(exports))
  elementwise <- function(n) {
    S7::S7_inherits(n, MapNode) || S7::S7_inherits(n, StackNode)
  }
  Filter(
    function(id) {
      k <- .key(id)
      r <- readers[[k]]
      length(r) + (k %in% exported) >= 2L &&
        all(vapply(r, elementwise, logical(1))) &&
        S7::S7_inherits(graph_get(graph, id), MapNode)
    },
    members
  )
}

# Composed closure for a compute stage: runs members in ascending (topo)
# order, returns the named list of exports. Each value carries a
# remaining-pad count: inputs start at `halo + out_pad` (D22), focal
# members consume `radius`, and map members that join branches with
# different pads trim the larger to the common minimum (the halo
# contract in plan.R generalised to DAGs). `.stage_export_pads` is the
# static mirror of this walk; keep them in lockstep.
#
# A window over a member reads its parent with the cells past the raster
# back at nodata (.ring_windows), so a chain gives the same answer inside
# a stage as across a boundary. That is a read of the parent, not a change
# to it: a map still sees what it saw, and an export is masked at the
# boundary. The stage then takes `.ring_cells()` as one input past
# `input_nodes`, counted at the padded inputs; a member at a lower pad sits
# `in_pad - pad` cells in from them.
#
# A map read two or more times, and only elementwise, is computed once,
# behind a barrier (.stage_barrier_maps).
#
# The closure captures per-member SPECS extracted from the graph, never
# the graph itself: a closure kernel crosses to its daemons, and a graph
# capture multiplies the whole plan into every payload (see .slim_fn).
# rm() below keeps the closure environment minimal.
.compose_stage_fn <- function(
  graph,
  members,
  input_nodes,
  exports,
  halo,
  out_pad = 0L
) {
  windows <- .ring_windows(graph, members, input_nodes)
  barriers <- .stage_barrier_maps(graph, members, exports)
  specs <- lapply(members, function(id) {
    node <- graph_get(graph, id)
    if (S7::S7_inherits(node, MapNode) || S7::S7_inherits(node, FocalNode)) {
      node@fn <- .slim_fn(node@fn)
    }
    # Custom reducer / scan bodies are NOT slimmed: factory-built bodies
    # (band_project, kalman_llt) reference garry internals through their
    # namespace-parented env, which serializes compactly by reference;
    # slimming would cut that resolution path on daemons.
    list(
      id = id,
      node = node,
      halo = required_halo(node),
      dtype = node@grid@dtype,
      pdims = names(graph_get(graph, node@parents[[1L]])@grid@dims),
      ring_dtype = if (id %in% windows) graph_get(graph, node@parents[[1L]])@grid@dtype,
      barrier = id %in% barriers
    )
  })
  in_pad <- as.integer(halo + out_pad)
  force(input_nodes)
  force(exports)
  rm(graph, members, halo, out_pad, windows, barriers)
  function(inputs) {
    vals <- new.env(parent = emptyenv())
    pads <- new.env(parent = emptyenv())
    for (i in seq_along(input_nodes)) {
      k <- .key(input_nodes[[i]])
      assign(k, inputs[[i]], envir = vals)
      assign(k, in_pad, envir = pads)
    }
    for (sp in specs) {
      node <- sp$node
      pv <- lapply(node@parents, function(p) get(.key(p), envir = vals))
      pp <- vapply(
        node@parents,
        function(p) get(.key(p), envir = pads),
        integer(1)
      )
      if (sp$halo > 0L) {
        out_pad <- pp[[1L]] - sp$halo
        if (!is.null(sp$ring_dtype)) {
          ring <- inputs[[length(input_nodes) + 1L]]
          pv[[1L]] <- .g_mask_ring(pv[[1L]], ring, in_pad - pp[[1L]], sp$ring_dtype)
        }
      } else {
        out_pad <- min(pp)
        pv <- Map(function(v, d) .trim_to_pad(v, d - out_pad), pv, as.list(pp))
      }
      # Every member holds its declared dtype, so a consumer reads the
      # same value inside a stage as across a boundary, and the planner
      # is free to place one wherever it pays.
      v <- .g_as_declared(
        .eval_node(node, pv, parent_dim_names = sp$pdims),
        sp$dtype
      )
      assign(.key(sp$id), if (sp$barrier) .g_barrier(v) else v, envir = vals)
      assign(.key(sp$id), as.integer(out_pad), envir = pads)
    }
    stats::setNames(
      mget(vapply(exports, .key, character(1)), envir = vals),
      vapply(exports, .key, character(1))
    )
  }
}

# Static mirror of .compose_stage_fn's pad walk (D22): the padding each
# export value carries at run time, computed at plan time so consumers
# and sink writers know how much to trim without inspecting values.
.stage_export_pads <- function(
  graph,
  members,
  input_nodes,
  exports,
  halo,
  out_pad
) {
  pads <- new.env(parent = emptyenv())
  for (i in input_nodes) {
    assign(.key(i), as.integer(halo + out_pad), envir = pads)
  }
  for (id in members) {
    node <- graph_get(graph, id)
    pp <- vapply(
      node@parents,
      function(p) get(.key(p), envir = pads),
      integer(1)
    )
    hc <- required_halo(node)
    out <- if (hc > 0L) pp[[1L]] - hc else min(pp)
    assign(.key(id), as.integer(out), envir = pads)
  }
  vapply(exports, function(e) get(.key(e), envir = pads), integer(1))
}

# Cells per row strip of a scan stage's kernel. XLA runs a scan step as a
# sequence of whole-plane passes over ~20 f64 planes, so on a full chunk
# every pass streams from memory and the kernel is bandwidth-bound (on 6
# cores it ran 2.1x faster than on 1); a strip of ~4k cells keeps each
# step's planes in cache. hutan's SI smoother stage took 0.28 s a 480 x 480
# chunk in 8-row strips on one core, against 0.71 s whole on one core and
# 0.34 s on six.
.scan_strip_px <- 4096

# Rows per strip for a stage's kernel (.strip_stage_fn), or 0 for the
# whole chunk. Only scan stages strip, and only those pointwise in y and
# x: no halo or output ring, no focal or patch member, no reduction over
# x or y.
.stage_strip_rows <- function(graph, s) {
  if (s@kind != "compute" || s@halo + s@out_pad > 0L) {
    return(0L)
  }
  nodes <- lapply(s@members, function(id) graph_get(graph, id))
  is_a <- function(cls) {
    vapply(nodes, function(n) S7::S7_inherits(n, cls), logical(1))
  }
  spatial <- is_a(FocalNode) |
    is_a(PatchNode) |
    vapply(
      nodes,
      function(n) {
        S7::S7_inherits(n, ReduceNode) && any(n@over %in% c("x", "y"))
      },
      logical(1)
    )
  if (!any(is_a(ScanNode)) || any(spatial)) {
    return(0L)
  }
  cd <- .modal_chunk(s@chunks)
  rows <- max(1L, as.integer(.scan_strip_px %/% cd[[1L]]))
  if (rows >= cd[[2L]]) 0L else rows
}

# Run a stage closure over row strips of its chunk inside one XLA
# program (.g_map_row_strips), so each step of a scan member works on
# planes that stay in cache. The members are pointwise in y and x, so a
# strip computes exactly the rows of the whole chunk it covers.
# Untraced values (the oracle) run whole.
.strip_stage_fn <- function(f, rows) {
  force(f)
  force(rows)
  function(inputs) {
    if (!length(inputs) || !.g_traced(inputs[[1L]])) {
      return(f(inputs))
    }
    .g_map_row_strips(f, inputs, rows)
  }
}

# Pass-through closure for source_read / warp stages (executor supplies
# the window array as the single input).
.passthrough_fn <- function(node_id) {
  force(node_id)
  function(inputs) stats::setNames(inputs[1L], .key(node_id))
}

# -- Reduce decomposition (D12) -----------------------------------------------

.algebraic_ops <- c("sum", "mean", "min", "max", "count")

.reduce_partial_fn <- function(node, dim_names) {
  force(node)
  force(dim_names)
  margins <- .dim_margins(dim_names, node@over)
  op <- node@op
  nan_rm <- node@nan_rm
  key <- .key(node@id)
  function(inputs) {
    x <- inputs[[1L]]
    part <- switch(
      op,
      sum = list(sum = .g_partial_sum(x, margins, nan_rm)),
      count = list(count = g_count(x, margins)),
      min = list(min = g_min(x, margins, nan_rm), count = g_count(x, margins)),
      max = list(max = g_max(x, margins, nan_rm), count = g_count(x, margins)),
      mean = list(sum = .g_partial_sum(x, margins, nan_rm), count = g_count(x, margins))
    )
    stats::setNames(list(part), key)
  }
}

.reduce_combine_fn <- function(node) {
  force(node)
  op <- node@op
  key <- .key(node@id)
  function(partials) {
    get_all <- function(field) lapply(partials, `[[`, field)
    out <- switch(
      op,
      sum = Reduce(`+`, get_all("sum")),
      count = Reduce(`+`, get_all("count")),
      min = Reduce(pmin, get_all("min")),
      max = Reduce(pmax, get_all("max")),
      mean = Reduce(`+`, get_all("sum")) / Reduce(`+`, get_all("count"))
    )
    # min/max over all-nodata stays nodata (see .nan_if_empty)
    if (op %in% c("min", "max") && node@nan_rm && is.double(out)) {
      out[Reduce(`+`, get_all("count")) == 0] <- NaN
    }
    stats::setNames(list(out), key)
  }
}

# -- Stage-merge pass (Phase 9) ------------------------------------------------

# Fuse compute stages into their consumers, to fixpoint: a compute
# stage consumed by EXACTLY ONE other compute stage folds its members
# into that consumer, so the whole chain runs as one XLA program and
# the producer's chunk-store round-trip disappears (e.g. per-slice
# mask maps fuse into the stack+median stage that consumes them).
#
# Guards (v1):
#   - single consumer, both stages "compute" (multi-consumer producers
#     stay materialised: fusing them would duplicate work);
#   - spatially identical grids, so chunk tables stay aligned (the
#     executors match input chunks by index);
#   - the merged stage must need no halo: focal members keep their own
#     narrow stage so the halo lands on the fewest reads (a cost
#     choice since D22 made padded compute boundaries executable);
#   - fusion never crosses a reduction into a join: a stage whose
#     consumed root is a ReduceNode does not fold into a consumer with
#     other inputs. Folding it would widen every chunk's dependency
#     frontier to the sibling subtrees' sources (e.g. three per-band
#     medians joined by a band stack would all wait for ALL bands'
#     reads), while keeping the boundary costs only the store
#     round-trip of the reduced - smallest possible - output.
.merge_stages <- function(protos, graph, halos = NULL) {
  repeat {
    did_merge <- FALSE
    # inputs -> consumer-stage index for this pass. Merges keep it a
    # SUPERSET of the truth (q inherits p's inputs below), so every
    # candidate is re-verified against the live protos before use;
    # this replaces an O(stages) scan per candidate per pass.
    cons <- vector("list", length(protos))
    for (j in seq_along(protos)) {
      q <- protos[[j]]
      if (is.null(q)) {
        next
      }
      for (inp in q$inputs) {
        cons[[inp]] <- c(cons[[inp]], j)
      }
    }
    for (i in seq_along(protos)) {
      p <- protos[[i]]
      if (is.null(p) || p$kind != "compute") {
        next
      }
      cids <- unique(cons[[i]])
      cids <- cids[vapply(
        cids,
        function(j) {
          q <- protos[[j]]
          !is.null(q) && p$id %in% q$inputs
        },
        logical(1)
      )]
      if (length(cids) != 1L) {
        next
      }
      # A stage sealed at a fanned-out reduce stays its own
      # single-export compute-on-read chain (Phase A, maybe_seal).
      if (isTRUE(p$sealed)) {
        next
      }
      q <- protos[[cids]]
      if (q$kind != "compute") {
        next
      }
      if (!.spatial_equal(p$grid, q$grid)) {
        next
      }
      if (length(q$inputs) > 1L) {
        # The barrier is the producer CONTAINING a reduction/scan, not
        # just producing one at the consumed boundary: a map after the
        # reduce would otherwise defeat the guard (the consumed root is
        # the MapNode) and fold the whole reduce subtree into the join,
        # widening every chunk's dependency frontier to the sibling
        # subtrees' sources (measured: a per-year post-reduce map
        # collapsed a 24-stage predict plan into 2 mega-stages and
        # inflated the task count 18x through the sizing passes).
        if (
          .has_member(graph, p$members, ReduceNode) ||
            .has_member(graph, p$members, ScanNode)
        ) {
          next
        }
      }
      members <- sort(unique(c(p$members, q$members)))
      input_nodes <- setdiff(unique(c(p$input_nodes, q$input_nodes)), members)
      if (.stage_halo(graph, members, input_nodes, halos) > 0L) {
        next
      }
      protos[[q$id]]$members <- members
      protos[[q$id]]$input_nodes <- input_nodes
      protos[[q$id]]$inputs <-
        setdiff(unique(c(p$inputs, q$inputs)), p$id)
      protos[p$id] <- list(NULL)
      for (inp in p$inputs) {
        cons[[inp]] <- c(cons[[inp]], q$id)
      }
      did_merge <- TRUE
    }
    if (!did_merge) break
  }
  .protos_compact(protos)
}

# Compact dead slots and renumber ids (inputs remapped to match).
.protos_compact <- function(protos) {
  live <- which(!vapply(protos, is.null, logical(1)))
  remap <- integer(length(protos))
  remap[live] <- seq_along(live)
  lapply(seq_along(live), function(j) {
    s <- protos[[live[[j]]]]
    s$id <- j
    s$inputs <- sort(unique(remap[s$inputs]))
    s
  })
}

# Is folding `n_stages` compute stages over `n_chunks` chunks worth it?
# What it saves, in seconds: about 10 ms of dispatch and store traffic
# per task removed, and the launch sweep, 17 us per pending task after
# each harvest. What it costs: about 20 ms of trace
# and compile per member. It must also clear a floor, as a small plan's
# merge widens its dependency frontier for little return: predict lost
# 35 % to that. Coarse constants, calibrated on four workloads; a sweep
# without its quadratic term would change them.
.merge_worth <- function(n_stages, n_chunks, n_members) {
  tasks <- n_stages * n_chunks
  saved_s <- (n_stages - 1) * n_chunks * 0.01 + 8.5e-6 * tasks^2
  saved_s >= max(5, 0.02 * n_members)
}

# Fold each connected group of spatially equal compute stages into one
# stage where .merge_worth() says so: one XLA program then runs a chunk's
# whole pipeline and nothing between its stages passes through the store.
# A group that a non-compute stage would both feed and read from stays
# split: a spatial reduce's combine runs on the host, and folding around
# it would make a cycle.
.merge_chunk_pipelines <- function(protos, graph, halos, chunk_dim) {
  n <- length(protos)
  n_cons <- tabulate(
    as.integer(unlist(lapply(protos, `[[`, "inputs"))),
    nbins = n
  )
  # Under cost placement a stage fed by one read that nothing else
  # consumes can run on that read's tasks (.placement_candidates()).
  # Where it exports fewer planes than it reads, folding it into its
  # consumer would hold the wider raw window in the store until the
  # consumer runs: 13 yearly 17-band predicts folded into their stack
  # ran on the compute pool and kept the read budget full. A stage that
  # does not shrink its read saves no store bytes on the reader, and
  # folding it keeps the chunk's pipeline in one program.
  on_read <- identical(garry_opt("placement"), "cost")
  consumed <- unique(unlist(lapply(protos, `[[`, "input_nodes")))
  planes <- function(ids) {
    sum(vapply(
      ids,
      function(id) .grid_planes(.node_grid(graph_get(graph, id))),
      numeric(1)
    ))
  }
  shrinks_read <- function(p) {
    on_read &&
      length(p$inputs) == 1L &&
      length(p$input_nodes) == 1L &&
      protos[[p$inputs]]$kind == "source_read" &&
      n_cons[[p$inputs]] == 1L &&
      planes(intersect(p$members, consumed)) < planes(p$input_nodes)
  }
  # As .merge_stages: a stage that needs a halo keeps its own ring and
  # edge handling, and a sealed stage stays on its reader.
  comp <- vapply(
    protos,
    function(p) {
      p$kind == "compute" &&
        !isTRUE(p$sealed) &&
        !shrinks_read(p) &&
        .stage_halo(graph, p$members, p$input_nodes, halos) == 0L
    },
    logical(1)
  )
  root <- seq_len(n)
  find <- function(i) {
    while (root[[i]] != i) {
      i <- root[[i]]
    }
    i
  }
  for (i in which(comp)) {
    for (j in protos[[i]]$inputs) {
      if (comp[[j]] && .spatial_equal(protos[[i]]$grid, protos[[j]]$grid)) {
        root[[find(i)]] <- find(j)
      }
    }
  }
  ancestors <- function(ids) {
    seen <- integer(0)
    while (length(ids)) {
      seen <- c(seen, ids)
      ids <- setdiff(unique(unlist(lapply(protos[ids], `[[`, "inputs"))), seen)
    }
    seen
  }
  ids <- which(comp)
  for (group in split(ids, vapply(ids, find, integer(1)))) {
    if (length(group) < 2L) {
      next
    }
    outside <- setdiff(
      unique(unlist(lapply(protos[group], `[[`, "inputs"))),
      group
    )
    if (length(intersect(ancestors(outside), group))) {
      next
    }
    keep <- group[[length(group)]]
    members <- sort(unique(unlist(lapply(protos[group], `[[`, "members"))))
    input_nodes <- setdiff(
      unique(unlist(lapply(protos[group], `[[`, "input_nodes"))),
      members
    )
    if (.stage_halo(graph, members, input_nodes, halos) > 0L) {
      next
    }
    d <- protos[[keep]]$grid@dims[c("x", "y")]
    n_chunks <- prod(ceiling(as.numeric(d) / as.numeric(chunk_dim)))
    if (!.merge_worth(length(group), n_chunks, length(members))) {
      next
    }
    protos[[keep]]$members <- members
    protos[[keep]]$input_nodes <- input_nodes
    protos[[keep]]$inputs <- outside
    protos[[keep]]$sealed <- FALSE
    for (k in setdiff(group, keep)) {
      protos[k] <- list(NULL)
    }
    for (j in seq_along(protos)) {
      if (!is.null(protos[[j]]) && any(protos[[j]]$inputs %in% group)) {
        protos[[j]]$inputs <- unique(replace(
          protos[[j]]$inputs,
          protos[[j]]$inputs %in% group,
          keep
        ))
      }
    }
  }
  .protos_compact(protos)
}

# -- Band-stack collapse (multi-band read coalescing) --------------------------
#
# A StackNode whose parents are all single-band SourceNodes addressing
# the SAME file (path, open options, nodata, resampling, spatially
# identical 2-D grids) is replaced IN PLACE by one multi-band
# SourceNode carrying the stack's node id and grid. Consumers are
# untouched: stage exports key on node ids, and the read value arrives
# as the same (band, y, x) cube g_stack would have built. The win is
# structural: one read task per (file, window) instead of one per
# (band, window): per-band reads of an N-band pixel-interleaved file
# decompress ~N x the window bytes, and with the read budget the task
# count scales as bands^2 (n_src = bands x files and windows shrink by
# bands), where the coalesced plan reads the same bytes in one task
# and one store region.
#
# A stack of WarpNodes over such sources (the shape lazy_dataset()
# builds for a multi-band file on a target grid) collapses the same
# way, when every warp has the same target grid and resampling and the
# file's bands share storage (.bands_share_blocks()): the stack becomes
# one WarpNode, at the stack's id, over the FIRST band's source, with
# every band in its `bands`. Reusing an existing source as the parent
# keeps parents ahead of children in id order (staging walks ids
# ascending) and leaves the per-band sources as they were for any other
# consumer. A Zarr array is where this matters most: its chunks hold
# many bands, so per-band reads spread over a pool fetch and decode
# every chunk once per band (11x the bytes on a 128-band OlmoEarth
# window, 2026-10-22), while one task reads them once. A band-interleaved
# file keeps its per-band warps: each band is its own range of bytes, and
# per-band tasks over the pool are the measured fastest remote read
# (design/gdal-multiband-fanout.md).
#
# Skips: stacks consumed by a
# WarpNode (the warp path takes scalar bands: warping a stack was an
# error before this pass and stays one); parents with outer dims or
# multi-band parents (a stack of stacks keeps its compute shape).
# Per-band sources still referenced elsewhere stay reachable and keep
# their own read stages.
.collapse_band_stacks <- function(graph, sink_ids) {
  if (!isTRUE(garry_opt("read_coalesce"))) {
    return(invisible(graph))
  }
  ids <- sort(unique(unlist(lapply(unique(sink_ids), function(i) {
    .reachable(graph, i)
  }))))
  consumers <- new.env(parent = emptyenv())
  for (id in ids) {
    for (p in .node_parents(graph_get(graph, id))) {
      consumers[[.key(p)]] <- c(consumers[[.key(p)]], id)
    }
  }
  for (id in ids) {
    st <- graph_get(graph, id)
    if (!S7::S7_inherits(st, StackNode) || length(.node_parents(st)) < 2L) {
      next
    }
    if (
      any(vapply(
        consumers[[.key(id)]],
        function(c2) {
          S7::S7_inherits(graph_get(graph, c2), WarpNode)
        },
        logical(1)
      ))
    ) {
      next
    }
    .collapse_stack(graph, st)
  }
  invisible(graph)
}

# Rewrite one band stack in place. A stack of reads of one file becomes
# the collapsed read (.collapsed_read()). A stack of one elementwise map
# applied per band (what lazy_map() over a dataset builds), possibly a
# chain of them, becomes ONE map over the collapsed read of the maps'
# inputs: lazy_map()'s fn is elementwise, so stack(f(x1), ..., f(xn)) is
# f(stack(x1, ..., xn)). The chain composes into a single MapNode at the
# stack's id, holding each member at its declared dtype as a fused stage
# does. The hoist fires only when the chain ends at a read whose bands
# share storage, so plans elsewhere are unchanged. The read is the one
# node added; it is a leaf (or a warp over an existing source) with an id
# above the map's, which staging and graph_import() order through
# .topo_order().
.collapse_stack <- function(graph, st) {
  ps <- lapply(.node_parents(st), function(p) graph_get(graph, p))
  read <- .collapsed_read(graph, st@id, .node_grid(st), ps)
  if (!is.null(read)) {
    .record_stack(graph, st)
    graph_replace(graph, st@id, read)
    return(invisible(TRUE))
  }
  chain <- .map_chain(graph, st, ps)
  if (is.null(chain)) {
    return(invisible(FALSE))
  }
  rid <- graph_add(graph, function(id) {
    chain$read@id <- id
    chain$read
  })
  .record_stack(graph, st)
  graph_replace(
    graph,
    st@id,
    MapNode(
      id = st@id,
      parents = rid,
      grid = .node_grid(st),
      role = ps[[1L]]@role,
      fn = .compose_maps(chain$fns, chain$dtypes)
    )
  )
  invisible(TRUE)
}

# Follow identical per-band maps down from a band stack's parents to a
# read that collapses with shared storage. The maps' fns and dtypes,
# outermost first, and the collapsed read (id 0, for the caller to
# place); NULL when the chain stops anywhere else.
.map_chain <- function(graph, st, ps) {
  fns <- list()
  dtypes <- character(0)
  cur <- ps
  while (.same_band_maps(cur)) {
    fns <- c(fns, list(cur[[1L]]@fn))
    dtypes <- c(dtypes, .node_grid(cur[[1L]])@dtype)
    cur <- lapply(cur, function(m) graph_get(graph, m@parents[[1L]]))
    grid <- .grid_retype(.node_grid(st), .node_grid(cur[[1L]])@dtype)
    read <- .collapsed_read(graph, 0L, grid, cur, shared_only = TRUE)
    if (!is.null(read)) {
      return(list(fns = fns, dtypes = dtypes, read = read))
    }
  }
  NULL
}

# One map from a chain of elementwise fns given outermost first, each
# held at its declared dtype, which a stage then does for the last.
.compose_maps <- function(fns, dtypes) {
  if (length(fns) == 1L) {
    return(fns[[1L]])
  }
  fns <- rev(lapply(fns, .slim_fn))
  dtypes <- rev(dtypes)
  function(x) {
    for (i in seq_along(fns)) {
      x <- .g_as_declared(fns[[i]](x), dtypes[[i]])
    }
    x
  }
}

# One elementwise map applied per band: single-input MapNodes on 2-D
# grids with the same fn, dtype and role.
.same_band_maps <- function(ps) {
  if (!all(vapply(ps, function(n) S7::S7_inherits(n, MapNode), logical(1)))) {
    return(FALSE)
  }
  m1 <- ps[[1L]]
  all(vapply(
    ps,
    function(m) {
      length(m@parents) == 1L &&
        length(setdiff(names(m@grid@dims), c("x", "y"))) == 0L &&
        identical(m@grid@dtype, m1@grid@dtype) &&
        identical(m@role, m1@role) &&
        (identical(m@fn, m1@fn) ||
          identical(.fn_identity(m@fn), .fn_identity(m1@fn)))
    },
    logical(1)
  ))
}

# The single read that replaces a band stack of reads of one file, as a
# node with the given id and grid, or NULL. Single-band sources collapse
# into a multi-band source (only when their bands share storage if
# `shared_only`); single-band warps onto one target grid with one
# resampling collapse into a multi-band warp over the first band's source
# when the bands share storage.
.collapsed_read <- function(graph, id, grid, ps, shared_only = FALSE) {
  if (all(vapply(ps, function(n) S7::S7_inherits(n, SourceNode), logical(1)))) {
    p1 <- ps[[1L]]
    # A multi-path source collapses only over shared storage: its files are
    # read by one warp per window, which per-band tasks over a
    # band-interleaved tile set (AEF across tile corners) outrun.
    if (
      !.same_file_bands(ps) ||
        ((shared_only || length(p1@path) > 1L) &&
          !.bands_share_blocks(.source_storage(p1), p1@open_options))
    ) {
      return(NULL)
    }
    return(SourceNode(
      id = id,
      parents = integer(0),
      grid = grid,
      path = p1@path,
      band = vapply(ps, function(n) n@band, integer(1)),
      collapsed = vapply(ps, function(n) n@id, integer(1)),
      nodata = p1@nodata,
      block_dim = p1@block_dim,
      open_options = p1@open_options,
      resampling = p1@resampling,
      scale = p1@scale,
      offset = p1@offset,
      decode = p1@decode,
      stored = p1@stored
    ))
  }
  if (!all(vapply(ps, .single_band_warp, logical(1), graph = graph))) {
    return(NULL)
  }
  w1 <- ps[[1L]]
  srcs <- lapply(ps, function(w) graph_get(graph, w@parents[[1L]]))
  same_warp <- vapply(
    ps[-1L],
    function(w) {
      identical(w@resampling, w1@resampling) &&
        identical(w@coarsen, w1@coarsen) &&
        grid_equal(w@target_grid, w1@target_grid)
    },
    logical(1)
  )
  if (
    !all(same_warp) || !.same_file_bands(srcs) ||
      !.bands_share_blocks(.source_storage(srcs[[1L]]), srcs[[1L]]@open_options)
  ) {
    return(NULL)
  }
  WarpNode(
    id = id,
    parents = srcs[[1L]]@id,
    grid = grid,
    target_grid = grid,
    resampling = w1@resampling,
    bands = vapply(srcs, function(n) n@band, integer(1)),
    coarsen = w1@coarsen
  )
}

# A WarpNode reading one band of a plain single-file source (not itself
# a collapsed warp).
.single_band_warp <- function(n, graph) {
  if (!S7::S7_inherits(n, WarpNode) || length(n@bands) > 0L) {
    return(FALSE)
  }
  src <- graph_get(graph, n@parents[[1L]])
  S7::S7_inherits(src, SourceNode) && length(src@band) == 1L &&
    length(src@collapsed) == 0L
}

# The files a source's bands are stored in: a decoded source's codes,
# not the lookup-table VRT its path names.
.source_storage <- function(n) {
  if (length(n@decode)) n@decode$src else n@path
}

# Do a file's bands share storage blocks, so that reading one band of a
# window decodes the others' bytes too? True for a Zarr array (its chunks
# may span bands; GDAL caches the decoded chunk per handle) and a
# pixel-interleaved file; false for a band-interleaved one.
.bands_share_blocks <- function(path, open_options = character(0)) {
  # a multi-path source (e.g. one Zarr array per UTM zone): every path
  if (length(path) > 1L) {
    for (p in path) {
      if (!.bands_share_blocks(p, open_options)) {
        return(FALSE)
      }
    }
    return(TRUE)
  }
  # Memoised per (path, open options, local file stamp): plans ask once per
  # band stack, and a remote store would otherwise reopen whenever the
  # handle cache has evicted it.
  key <- paste(c(path, open_options, .gdal_local_stamp(path)), collapse = "\x1f")
  hit <- .shares_memo[[key]]
  if (!is.null(hit)) {
    return(hit)
  }
  ds <- .gdal_probe(path, open_options)
  out <- identical(ds$getDriverShortName(), "Zarr") ||
    identical(toupper(ds$getMetadataItem(0L, "INTERLEAVE", "IMAGE_STRUCTURE")), "PIXEL")
  .shares_memo[[key]] <- out
  out
}
.shares_memo <- new.env(parent = emptyenv())

# Do these single-band SourceNodes address one file (or one set of files,
# a multi-path source) the same way: same path(s), open options, nodata,
# resampling, scale, offset and dtype, on spatially identical 2-D grids?
.same_file_bands <- function(ps) {
  if (!all(vapply(ps, function(n) length(n@band) == 1L, logical(1)))) {
    return(FALSE)
  }
  if (
    any(vapply(
      ps,
      function(n) {
        length(setdiff(names(.node_grid(n)@dims), c("x", "y"))) > 0L
      },
      logical(1)
    ))
  ) {
    return(FALSE)
  }
  p1 <- ps[[1L]]
  all(vapply(
    ps[-1L],
    function(n) {
      identical(n@path, p1@path) &&
        identical(n@open_options, p1@open_options) &&
        identical(n@nodata, p1@nodata) &&
        identical(n@resampling, p1@resampling) &&
        identical(n@scale, p1@scale) &&
        identical(n@offset, p1@offset) &&
        identical(.node_grid(n)@dtype, .node_grid(p1)@dtype) &&
        grid_equal(.node_grid(n), .node_grid(p1))
    },
    logical(1)
  ))
}

# -- Warp dedup (shared warp-on-read) ------------------------------------------
#
# graph_import() deduplicates SourceNodes (D6) but copies every derived
# node fresh, so a band used in two subexpressions carries two WarpNodes
# over the one shared source -- and the warp stage is where the read
# happens. `(nir - red) / (nir + red)` reads `red` twice: the left
# operand's graph is the base and the right operand is re-imported into
# each subexpression, taking new ids each time.
#
# A WarpNode is a pure function of (parent, target grid, resampling) with
# no closure, so consumers of an identical warp can share one node. The
# rewrite is semantics-preserving and idempotent, and duplicates are
# rewired rather than deleted, so a user-held LazyRaster pointing at one
# stays valid (it simply becomes unreachable from these sinks).
#
# Sharing a warp raises its consumer count, which the stage-merge pass
# reads: a multi-consumer producer stays materialised instead of fusing.
# For a read that trade is always worth taking -- one read plus a store
# round-trip beats decoding the same window from the file twice -- which
# is why this pass covers warps only and not compute nodes in general,
# where duplicating cheap arithmetic to keep a fusion can be the better
# plan.
.dedup_warps <- function(graph, sink_ids) {
  ids <- sort(unique(unlist(lapply(unique(sink_ids), function(i) {
    .reachable(graph, i)
  }))))
  protected <- unique(as.integer(sink_ids))

  # Bucket on the exact-match fields; grid equality is tolerance-based
  # (as in .source_index), so grids stay out of the key and every
  # candidate is verified with grid_equal().
  canon <- new.env(parent = emptyenv())
  remap <- new.env(parent = emptyenv())
  warp_ids <- Filter(
    function(id) S7::S7_inherits(graph_get(graph, id), WarpNode),
    ids
  )
  # Sinks first, so a requested output is always the canonical node and
  # never rewired away from under the caller.
  for (id in c(intersect(warp_ids, protected), setdiff(warp_ids, protected))) {
    n <- graph_get(graph, id)
    key <- paste(
      .node_parents(n)[[1L]],
      n@resampling,
      paste(n@bands, collapse = ","),
      n@coarsen,
      sep = "\x1f"
    )
    hit <- NULL
    for (ci in canon[[key]]) {
      if (grid_equal(graph_get(graph, ci)@target_grid, n@target_grid)) {
        hit <- ci
        break
      }
    }
    if (is.null(hit) || id %in% protected) {
      canon[[key]] <- c(canon[[key]], id)
    } else {
      remap[[.key(id)]] <- hit
    }
  }
  if (!length(ls(remap, all.names = TRUE))) {
    return(invisible(graph))
  }

  for (id in ids) {
    n <- graph_get(graph, id)
    ps <- .node_parents(n)
    if (!length(ps)) {
      next
    }
    new_ps <- vapply(ps, function(p) remap[[.key(p)]] %||% p, integer(1))
    if (!identical(as.integer(new_ps), as.integer(ps))) {
      n@parents <- as.integer(new_ps)
      graph_replace(graph, id, n)
    }
  }
  invisible(graph)
}

# -- The planner ---------------------------------------------------------------

#' Plan a LazyRaster: run all planner passes and export a Plan.
#'
#' Runs the full planner pass pipeline and returns a `Plan`: the
#' pipeline's operations fused into schedulable stages over a chunk
#' grid, ready for an executor. [collect()] calls this internally, so
#' most code never needs it directly; it is useful for inspecting a
#' pipeline with [plan_dot()] or executing a plan by hand.
#'
#' @param x A `LazyRaster`, a `LazyDataset` (its bands are assembled
#'   along the band axis first, as in [collect()]), or a named list of
#'   `LazyRaster`s (multi-export: one graph, one execution, several
#'   sinks).
#' @return A `Plan`.
#' @seealso [execute_plan()], [plan_dot()]
#' @export
plan_lazy <- function(x) {
  if (S7::S7_inherits(x, LazyDatasetGroups)) {
    cli::cli_abort(c(
      "{.cls LazyDatasetGroups} plans one execution per group.",
      "i" = "Pick one group, e.g. {.code plan_lazy(x@groups[[1]])}."
    ))
  }
  if (S7::S7_inherits(x, LazyDataset)) {
    x <- stack_bands(x)
  }
  # Multi-export: a NAMED list of LazyRasters plans as ONE graph with one
  # execution and several sinks (design/multi-export-collect.md).
  if (is.list(x) && !S7::S7_inherits(x, LazyRaster)) {
    stopifnot(length(x) >= 1L, !is.null(names(x)), all(nzchar(names(x))))
    for (i in seq_along(x)) {
      if (!S7::S7_inherits(x[[i]], LazyRaster)) {
        cli::cli_abort("sink {i} must be a {.cls LazyRaster}")
      }
    }
    graph <- x[[1L]]@graph
    sink_ids <- vapply(
      x,
      function(lr) graph_import(graph, lr@graph, lr@node_id),
      integer(1)
    )
    # The primary sink must be the id IN THE MERGED GRAPH: a sink built
    # on its own graph is renumbered by graph_import above, so
    # `x[[k]]@node_id` is a stale id from the source graph and matches a
    # stage only by coincidence (when it does not, the sink lookup in
    # .plan_lazy_impl finds nothing and Plan() errors).
    return(.plan_lazy_impl(
      graph,
      unname(sink_ids[[length(sink_ids)]]),
      sink_ids
    ))
  }
  stopifnot(S7::S7_inherits(x, LazyRaster))
  .plan_lazy_impl(x@graph, x@node_id, stats::setNames(x@node_id, "sink"))
}

.plan_lazy_impl <- function(graph, primary_id, sink_ids) {
  # Multi-band read coalescing rewrites same-file band stacks into
  # multi-band SourceNodes BEFORE staging (in place: the rewrite is
  # semantics-preserving and idempotent, so a shared user graph stays
  # valid for later collects).
  .collapse_band_stacks(graph, unname(sink_ids))
  # Share identical warp-on-read nodes before staging, so a band used in
  # several subexpressions is read once (same in-place, idempotent
  # contract as the collapse above).
  .dedup_warps(graph, unname(sink_ids))
  ids <- sort(unique(unlist(lapply(unique(sink_ids), function(i) {
    .reachable(graph, i)
  }))))

  # required_halo is static per node; computed once here, threaded
  # through the merge pass and finalise (S7 dispatch per call adds up
  # over the merge pass's repeated .stage_halo calls).
  halos <- stats::setNames(
    vapply(ids, function(i) required_halo(graph_get(graph, i)), integer(1)),
    as.character(ids)
  )

  # Consumer count per node within the planned set: a chunk-local
  # ReduceNode with several consumers is a fan-out point (see
  # `seal_after_reduce` below).
  n_cons <- new.env(parent = emptyenv())
  for (i in ids) {
    for (p in .node_parents(graph_get(graph, i))) {
      n_cons[[.key(p)]] <- (n_cons[[.key(p)]] %||% 0L) + 1L
    }
  }
  # Seal a source-fed compute stage at a fanned-out band/t reduce
  # (cost placement only). A stage keeps growing greedily through a
  # fan-out (a and b both read the reduce output, so both join its
  # stage), which leaves the stage multi-export and compute-on-read
  # refuses it: the WIDE kernel (a 72 -> 256 -> 256 -> 1 predict) then
  # runs on the compute pool over the stored 72-band windows instead
  # of on the reader that already holds them. Sealing cuts the stage
  # right after the reduce, so the source -> reduce chain is
  # single-export (one tiny plane) and fuses, and the consumers form
  # one downstream stage (they share the sealed stage as their only
  # input, so the join branch keeps them together). A reduce with ONE
  # consumer is not sealed: the consumer fuses as before. The merge
  # pass honours the seal (a sealed stage never folds forward).
  seal_after_reduce <- identical(garry_opt("placement"), "cost")
  maybe_seal <- function(sid, node) {
    if (
      seal_after_reduce &&
        S7::S7_inherits(node, ReduceNode) &&
        (n_cons[[.key(node@id)]] %||% 0L) > 1L &&
        length(protos[[sid]]$inputs) == 1L &&
        protos[[protos[[sid]]$inputs]]$kind %in% c("source_read", "warp")
    ) {
      protos[[sid]]$sealed <<- TRUE
    }
  }

  # ---- Phase A: assign nodes to proto-stages --------------------------------
  protos <- list() # id -> mutable list
  node_stage <- new.env(parent = emptyenv()) # node id -> stage id
  # Stages already consumed. An env, not a vector: the `%in%` form
  # re-scanned an ever-growing vector once per node (O(nodes^2): a
  # per-band pre-stack map arm tripled plan time at 2.5k sources).
  closed <- new.env(parent = emptyenv())
  is_closed <- function(sid) isTRUE(closed[[.key(sid)]])
  close_stages <- function(sids) {
    for (s2 in sids) {
      closed[[.key(s2)]] <- TRUE
    }
  }
  # Open compute stages indexed by their (sorted, unique) input-stage
  # set, replacing the linear Find over all protos in the join branch
  # below. Entries go stale when fusion widens a stage's inputs; the
  # lookup re-verifies each candidate against its live key.
  open_compute <- new.env(parent = emptyenv())
  inputs_key <- function(sids) {
    paste(sort(unique(as.integer(sids))), collapse = ",")
  }
  reg_open <- function(sid, inputs) {
    k <- inputs_key(inputs)
    open_compute[[k]] <- c(open_compute[[k]], sid)
  }

  new_proto <- function(
    kind,
    members,
    grid,
    inputs,
    input_nodes,
    has_focal = FALSE
  ) {
    id <- length(protos) + 1L
    protos[[id]] <<- list(
      id = id,
      kind = kind,
      members = members,
      grid = grid,
      inputs = unique(inputs),
      input_nodes = input_nodes,
      halo = 0L,
      fn = NULL,
      has_focal = has_focal
    )
    close_stages(inputs)
    if (kind == "compute") {
      reg_open(id, inputs)
    }
    id
  }

  for (id in .topo_order(graph, ids)) {
    node <- graph_get(graph, id)

    if (S7::S7_inherits(node, SourceNode)) {
      node_stage[[.key(id)]] <-
        new_proto("source_read", id, .node_grid(node), integer(0), id)
    } else if (S7::S7_inherits(node, WarpNode)) {
      pin <- .node_parents(node)[[1L]]
      pn <- graph_get(graph, pin)
      # A band stack collapsed into a multi-band read (in place, by an
      # earlier plan) is still a stack: the warper reads one band.
      if (
        !S7::S7_inherits(pn, SourceNode) ||
          length(pn@band) > 1L ||
          length(pn@collapsed) > 0L
      ) {
        .warp_refusal()
      }
      node_stage[[.key(id)]] <-
        new_proto("warp", id, node@target_grid, node_stage[[.key(pin)]], pin)
    } else if (
      S7::S7_inherits(node, ReduceNode) &&
        any(node@over %in% c("x", "y"))
    ) {
      if (!all(c("x", "y") %in% node@over)) {
        .garry_error(
          paste0(
            "reducing over a single spatial axis is not supported; ",
            "reduce over c(\"x\", \"y\")"
          ),
          "garry_reduce_unsupported_error"
        )
      }
      if (!node@op %in% .algebraic_ops) {
        .garry_error(
          paste0(
            "op \"",
            node@op,
            "\" cannot be distributed over spatial ",
            "chunks; algebraic ops (",
            paste(.algebraic_ops, collapse = ", "),
            ") only. median remains available over t/band."
          ),
          "garry_reduce_unsupported_error"
        )
      }
      pin <- .node_parents(node)[[1L]]
      # Partial stage chunks over the INPUT grid (it runs per input
      # chunk); only the combine stage lives on the reduced grid.
      part <- new_proto(
        "reduce_partial",
        id,
        .node_grid(graph_get(graph, pin)),
        node_stage[[.key(pin)]],
        pin
      )
      node_stage[[.key(id)]] <-
        new_proto("reduce_combine", id, .node_grid(node), part, id)
    } else {
      # Fusable: MapNode, FocalNode, chunk-local Reduce over t/band.
      parents <- .node_parents(node)
      parent_sids <- unique(vapply(
        parents,
        function(p) node_stage[[.key(p)]],
        integer(1)
      ))
      compute_sids <- parent_sids[vapply(
        parent_sids,
        function(s) {
          protos[[s]]$kind == "compute" &&
            !is_closed(s) &&
            !isTRUE(protos[[s]]$sealed)
        },
        logical(1)
      )]

      if (length(compute_sids) == 1L) {
        sid <- compute_sids
        ext <- parents[
          !parents %in% protos[[sid]]$members &
            !parents %in% protos[[sid]]$input_nodes
        ]
        if (protos[[sid]]$has_focal && length(ext) > 0L) {
          # Halo stages stay NARROW: fusing a node that brings new
          # external inputs into a focal-bearing stage would put the
          # stage's halo on every added source's reads (measured:
          # band reads inheriting the mask chain's halo-7 windows)
          # and widen its export set. Cut the boundary instead; D22
          # pad propagation keeps it executable (the producer emits
          # a recomputed ring), so this is a cost choice, not a
          # placement restriction. This is also what keeps source-fed
          # kernel chains single-input/single-export for
          # compute-on-read.
          # Weighted (differentiable) kernels are EXEMPT: see the
          # has_focal setters: the v1 gradient tape requires the
          # whole loss pipeline in one compute stage.
          node_stage[[.key(id)]] <-
            new_proto(
              "compute",
              id,
              .node_grid(node),
              vapply(parents, function(p) node_stage[[.key(p)]], integer(1)),
              parents,
              has_focal = .node_halo_narrow(node)
            )
          next
        }
        # Fuse into the single open compute ancestor.
        protos[[sid]]$members <- c(protos[[sid]]$members, id)
        if (.node_halo_narrow(node)) {
          protos[[sid]]$has_focal <- TRUE
        }
        if (length(ext) > 0L) {
          ext_sids <- vapply(ext, function(p) node_stage[[.key(p)]], integer(1))
          protos[[sid]]$input_nodes <- c(protos[[sid]]$input_nodes, ext)
          protos[[sid]]$inputs <- unique(c(protos[[sid]]$inputs, ext_sids))
          close_stages(ext_sids)
          reg_open(sid, protos[[sid]]$inputs) # key changed; old entry stale
        }
        protos[[sid]]$grid <- .node_grid(node)
        node_stage[[.key(id)]] <- sid
        maybe_seal(sid, node)
      } else if (length(compute_sids) == 0L) {
        # Join an open compute stage with the identical input set (keeps
        # diamonds in one stage), else start a new one. Candidates come
        # from the inputs-keyed index (earliest-created first, matching
        # the previous linear Find); stale entries (inputs widened by
        # fusion since registration) fail the live-key check.
        pk <- inputs_key(parent_sids)
        joinable <- NULL
        for (cand in open_compute[[pk]]) {
          s2 <- protos[[cand]]
          if (!is_closed(cand) && identical(inputs_key(s2$inputs), pk)) {
            joinable <- s2
            break
          }
        }
        if (is.null(joinable)) {
          sid <- new_proto(
            "compute",
            id,
            .node_grid(node),
            parent_sids,
            parents,
            has_focal = .node_halo_narrow(node)
          )
          node_stage[[.key(id)]] <- sid
        } else {
          sid <- joinable$id
          protos[[sid]]$members <- c(protos[[sid]]$members, id)
          if (.node_halo_narrow(node)) {
            protos[[sid]]$has_focal <- TRUE
          }
          protos[[sid]]$input_nodes <-
            unique(c(protos[[sid]]$input_nodes, parents))
          protos[[sid]]$grid <- .node_grid(node)
          node_stage[[.key(id)]] <- sid
        }
        maybe_seal(sid, node)
      } else {
        # Distinct compute ancestries meet: consume both, materialised.
        node_stage[[.key(id)]] <-
          new_proto(
            "compute",
            id,
            .node_grid(node),
            parent_sids,
            parents,
            has_focal = .node_halo_narrow(node)
          )
      }
    }
  }

  # ---- Stage-merge pass -------------------------------------------------------
  protos <- .merge_stages(protos, graph, halos)
  # Chunks are sized on the stages as they stand here: a whole-chunk
  # stage's summed footprint is not one kernel's working set. Each is
  # priced with the exports it has here, as Phase B will set them.
  chunk_dim <- .plan_chunk_dim(
    graph,
    protos,
    .proto_exports(protos, .proto_refs(protos), sink_ids)
  )
  # "auto"'s costs are measured on CPU
  if (
    identical(garry_opt("stage_merge"), "auto") &&
      identical(garry_opt("device"), "cpu")
  ) {
    protos <- .merge_chunk_pipelines(protos, graph, halos, chunk_dim)
  }

  # ---- Phase B: finalise -----------------------------------------------------

  # One-pass indexes over the (merged, renumbered) protos, replacing
  # three O(stages^2) scans below: proto id -> consuming proto ids, and
  # node id -> proto ids referencing it as an input. At ~2.5k stages
  # the per-stage Filter/unlist forms cost ~7 s of a 7.5 s plan.
  cons_idx <- vector("list", length(protos))
  for (j in seq_along(protos)) {
    for (inp in protos[[j]]$inputs) {
      cons_idx[[inp]] <- c(cons_idx[[inp]], j)
    }
  }
  ref_stages <- .proto_refs(protos)
  exports <- .proto_exports(protos, ref_stages, sink_ids)
  for (i in seq_along(protos)) {
    protos[[i]]$members <- sort(protos[[i]]$members)
    protos[[i]]$exports <- exports[[i]]
  }

  for (i in seq_along(protos)) {
    if (protos[[i]]$kind == "compute") {
      protos[[i]]$halo <- .stage_halo(
        graph,
        protos[[i]]$members,
        protos[[i]]$input_nodes,
        halos
      )
    }
    protos[[i]]$out_pad <- 0L
  }

  # D22: propagate output padding backwards over the stage DAG. A stage
  # whose consumer needs `halo + out_pad` cells computes its chunks
  # enlarged by that ring (recompute, not exchange:
  # design/halo-propagation.md). Fixpoint iteration: stage ids are
  # creation-ordered, not topological, and the DAG is small.
  repeat {
    changed <- FALSE
    for (i in seq_along(protos)) {
      if (protos[[i]]$kind %in% c("source_read", "warp")) {
        next
      }
      cons <- protos[cons_idx[[i]]]
      need <- if (length(cons) == 0L) {
        0L
      } else {
        max(vapply(
          cons,
          function(s) as.integer(s$halo + s$out_pad),
          integer(1)
        ))
      }
      if (need != protos[[i]]$out_pad) {
        protos[[i]]$out_pad <- need
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  for (s in protos) {
    if (s$kind == "reduce_combine" && s$out_pad > 0L) {
      .garry_error(
        paste0(
          "a focal window cannot follow a spatial reduction: the reduced ",
          "value has no neighbourhood to recompute. Materialise ",
          "first or restructure the pipeline."
        ),
        "garry_focal_placement_error"
      )
    }
    if (s$kind == "reduce_combine" && length(cons_idx[[s$id]])) {
      .garry_error(
        paste0(
          "a spatial reduction cannot feed further computation: its value ",
          "is combined on the host after every chunk has run. collect() ",
          "it and use the number."
        ),
        "garry_reduce_unsupported_error"
      )
    }
  }

  for (i in seq_along(protos)) {
    s <- protos[[i]]
    if (s$kind == "compute") {
      s$fn <- .compose_stage_fn(
        graph,
        s$members,
        s$input_nodes,
        s$exports,
        s$halo,
        s$out_pad
      )
      s$export_pads <- .stage_export_pads(
        graph,
        s$members,
        s$input_nodes,
        s$exports,
        s$halo,
        s$out_pad
      )
    } else if (s$kind == "reduce_partial") {
      rnode <- graph_get(graph, s$members[[1L]])
      pgrid <- graph_get(graph, rnode@parents[[1L]])@grid
      s$fn <- .reduce_partial_fn(rnode, names(pgrid@dims))
    } else if (s$kind == "reduce_combine") {
      s$fn <- .reduce_combine_fn(graph_get(graph, s$members[[1L]]))
    } else {
      s$fn <- .passthrough_fn(s$members[[1L]])
    }
    protos[[i]] <- s
  }

  # Source/warp stages inherit the max NEED (halo + out_pad, D22) of
  # their consumers: satisfied by enlarging the read window (D11).
  for (i in seq_along(protos)) {
    if (!protos[[i]]$kind %in% c("source_read", "warp")) {
      next
    }
    needs <- vapply(
      protos[cons_idx[[i]]],
      function(s) as.integer(s$halo + s$out_pad),
      integer(1)
    )
    protos[[i]]$halo <- if (length(needs)) max(0L, needs) else 0L
  }

  read_bpx <- .plan_read_bpx(graph, protos)
  read_px <- .plan_read_px(read_bpx)
  # Fusion-aware read window cap (design/placement-cost-pass.md): a
  # fused kernel executes at READ granularity, so the window must fit
  # one reader's fused working set (input planes + activation cubes)
  # or the placement pass refuses fusion at execute time regardless of
  # its merit. For a source whose sole consumer is a fusable-shaped
  # chain, cap the window at .fuse_reader_mb / act bytes-per-px. Only
  # under placement = "cost" and cpu device: rules mode never fuses
  # wide kernels, and shrinking its windows would only add read tasks.
  fuse_px_cap <- function(i) {
    if (!identical(garry_opt("placement"), "cost")) {
      return(Inf)
    }
    if (!identical(garry_opt("device"), "cpu")) {
      return(Inf)
    }
    s <- protos[[i]]
    if (s$kind != "source_read") {
      return(Inf)
    }
    cons <- unique(cons_idx[[i]])
    if (length(cons) != 1L) {
      return(Inf)
    }
    C <- protos[[cons]]
    if (
      C$kind != "compute" ||
        length(C$inputs) != 1L ||
        length(C$exports) != 1L
    ) {
      return(Inf)
    }
    nb <- length(graph_get(graph, s$members[[1L]])@band)
    act <- .stage_fuse_act_bytes_px(graph, C$members, nb)
    max(
      garry_opt("chunk_target_px"),
      floor(.fuse_reader_mb * 2^20 / act)
    )
  }
  # Per-stage read window target: a source/warp stage is budgeted by
  # ITS consumers' co-resident input sets, not the plan-wide widest
  # stage (a 145-input arm would otherwise shrink an unrelated
  # 64-input arm's windows too).
  read_px_of <- vapply(
    seq_along(protos),
    function(i) {
      if (!protos[[i]]$kind %in% c("source_read", "warp")) {
        return(read_px)
      }
      cons <- cons_idx[[i]]
      if (length(cons) == 0L) {
        # A source stage with no compute consumer is a sink itself
        # (a coalesced band stack written or collected as read): the
        # coarse window exists to amortise consumer chunk splits, and
        # here the only consumer is the write, so windows stay at
        # compute chunk size and the writer streams them as each read
        # lands instead of taking a handful of full-depth regions after
        # a three-way drain (issue #25: 4 windows x 64 bands, 8 idle
        # readers). So do warp sinks served by a direct read (an aligned
        # target, see .rio_direct_spec()). Other warp sinks keep the
        # coarse window, since the warper's per-call setup and source
        # block decode do not shrink with it, but sized by their own
        # bands: two windows of them fit the read budget, as two input
        # sets do for a consumer (.plan_read_px()). A 128-band warp at
        # the full read_target_px was one 16 GB f32 window.
        if (
          protos[[i]]$kind == "source_read" ||
            .warp_reads_direct(graph, protos[[i]])
        ) {
          return(prod(as.numeric(chunk_dim)))
        }
        nb <- .grid_planes(protos[[i]]$grid)
        return(min(
          read_px,
          max(1, garry_opt("read_budget_mb") * 2^20 / (2 * 4 * nb))
        ))
      }
      min(.plan_read_px(read_bpx[cons]), fuse_px_cap(i))
    },
    numeric(1)
  )
  stage_objs <- lapply(protos, function(s) {
    # A coarsened warp read for a sink holds k^2 finer f32 cells a band
    # for each of its own: its windows hold ram_budget_mb of them, as a
    # chunk holds its working set (.plan_chunk_dim()). A sink's windows
    # need not be unions of compute chunks.
    cd <- chunk_dim
    rpx <- read_px_of[[s$id]]
    kc <- .stage_coarsen(graph, s)
    if (kc > 1L && length(cons_idx[[s$id]]) == 0L) {
      nb <- .grid_planes(s$grid)
      px <- max(1, garry_opt("ram_budget_mb") * 2^20 / (4 * kc^2 * nb))
      cd <- rep(max(1L, as.integer(floor(sqrt(px)))), 2L)
      rpx <- prod(as.numeric(cd))
    }
    st <- Stage(
      id = as.integer(s$id),
      kind = s$kind,
      members = as.integer(s$members),
      fn = s$fn,
      halo = as.integer(s$halo),
      grid = s$grid,
      chunks = .chunk_for(
        s$grid,
        .stage_block(graph, protos, s),
        s$halo,
        s$kind,
        cd,
        rpx
      ),
      device = if (s$kind %in% c("compute", "reduce_partial")) {
        garry_opt("device")
      } else {
        "cpu"
      },
      inputs = as.integer(s$inputs),
      input_nodes = as.integer(s$input_nodes),
      exports = as.integer(s$exports),
      out_pad = as.integer(s$out_pad),
      export_pads = as.integer(s$export_pads)
    )
    rows <- .stage_strip_rows(graph, st)
    if (rows > 0L) {
      st@fn <- .strip_stage_fn(st@fn, rows)
      st@strip_rows <- rows
    }
    st
  })

  # The merge pass renumbers stages; find the sink by membership. A
  # spatially-reduced root is a member of BOTH its reduce_partial and
  # reduce_combine stages; the combine stage (created later) is the
  # sink, so take the last match.
  sinks <- Filter(function(s) primary_id %in% s$members, protos)
  Plan(
    stages = stage_objs,
    sink = as.integer(sinks[[length(sinks)]]$id),
    sinks = sink_ids,
    graph = graph
  )
}

# Reachable ids from a sink, ascending (= topo in an append-only graph).
.reachable <- function(graph, root_id) {
  nodes <- graph@nodes
  seen <- new.env(parent = emptyenv(), hash = TRUE)
  stack <- root_id
  while (length(stack) > 0L) {
    id <- stack[[length(stack)]]
    stack <- stack[-length(stack)]
    k <- .key(id)
    if (!is.null(seen[[k]])) {
      next
    }
    seen[[k]] <- TRUE
    stack <- c(stack, .node_parents(nodes[[k]]))
  }
  sort(as.integer(ls(seen, all.names = TRUE)))
}

# Within-stage halo: halo required on a member's inputs = its own
# requirement + max over in-stage consumers; stage halo = max over
# members that read stage inputs. `halos` is an optional precomputed
# required_halo lookup (named by node id); when every member's own
# requirement is zero the propagation is all-zero and the O(members^2)
# consumer scan is skipped: the common case, and the merge pass calls
# this once per attempted merge on an ever-growing member list.
.stage_halo <- function(graph, members, input_nodes, halos = NULL) {
  req <- if (is.null(halos)) {
    vapply(members, function(m) required_halo(graph_get(graph, m)), integer(1))
  } else {
    unname(halos[as.character(members)])
  }
  if (all(req == 0L)) {
    return(0L)
  }
  # Members run in order, so a walk back reaches a member after its consumers,
  # each of which leaves its depth on the member's `below`.
  parents <- lapply(members, function(m) .node_parents(graph_get(graph, m)))
  into <- split(
    match(unlist(parents), members),
    factor(rep(seq_along(members), lengths(parents)), levels = seq_along(members))
  )
  below <- integer(length(members))
  H <- integer(length(members))
  for (i in rev(seq_along(members))) {
    H[[i]] <- req[[i]] + below[[i]]
    for (p in into[[i]]) {
      if (!is.na(p) && H[[i]] > below[[p]]) {
        below[[p]] <- H[[i]]
      }
    }
  }
  readers <- vapply(parents, function(p) any(p %in% input_nodes), logical(1))
  if (!any(readers)) {
    return(0L)
  }
  max(H[readers])
}

# Native block for a stage: from the SourceNode if declared, else
# unconstrained; compute stages inherit their first input's block.
.stage_block <- function(graph, protos, s) {
  if (s$kind == "source_read") {
    node <- graph_get(graph, s$members[[1L]])
    if (length(node@block_dim) == 2L) {
      return(node@block_dim)
    }
    return(c(1L, 1L))
  }
  if (length(s$inputs) > 0L) {
    return(.stage_block(graph, protos, protos[[s$inputs[[1L]]]]))
  }
  c(1L, 1L)
}

# Per-pixel resident estimate for one stage's chunk task, in bytes: what
# a compute daemon holds while the kernel runs. Its inputs as device
# buffers; two working copies of the widest member, which is what XLA
# keeps of a band stack before its reduction or of a map several members
# read; and every export twice, as the kernel's output and as the copy
# downloaded for the store. Each at the dtype the kernel holds it in, so
# an f64 plane costs 8 B, an f32 one 4 and a u16 one 4 (its i32 carrier). Against XLA's buffer assignment for the compiled
# kernels plus the downloads: an NDVI time series 336 B/px against 380, a
# six-band stack median 960 against 960, a median of masked dates 200
# against 104, three f64 six-band exports of table lookups 438 against
# 392. An estimate, not a bound. Shared by the chunking pass (worst stage
# caps chunk size) and the pooled scheduler's compute-budget balancer (a
# mask chunk is ~20 B/px, a stacked median ~1 KB/px: the budget is what
# lets many small tasks and few big ones share the pool safely).
.stage_bytes_per_px <- function(graph, members, input_nodes, exports) {
  # at the dtype the kernel holds: an unsigned value rides a wider carrier
  dev <- function(id) {
    g <- .node_grid(graph_get(graph, id))
    .grid_planes(g) * max(8L, .dtype_width(.carrier_dtype(g@dtype))) / 8
  }
  widest <- max(vapply(members, dev, numeric(1)))
  # Inputs price their OUTER dims, not just their count: one coalesced
  # 145-band source input costs what 145 single-band inputs did.
  ins <- sum(vapply(input_nodes, dev, numeric(1)))
  outs <- sum(vapply(
    exports,
    function(id) {
      dev(id) +
        .node_outer_nb(graph, id) *
          .store_bytes_of(.node_grid(graph_get(graph, id))@dtype)
    },
    numeric(1)
  ))
  # A scan body holds far more than its output. A forward filter emits
  # ~7 (T, y, x) f64 state cubes that stay live for the step (kalman_llt).
  # A BIDIRECTIONAL smoother additionally keeps the whole forward set live
  # while the backward RTS pass consumes it and emits its own, and a
  # robust reweight re-runs both -- ~20 live cubes at peak. Charge bidir
  # scans for that; a one-way scan keeps the ~7-cube figure. Undercounting
  # here oversizes the scan chunk and lets the compute budget over-admit
  # concurrent scan chunks against their true f64 working set.
  scan_px <- max(c(
    0,
    vapply(
      members,
      function(id) {
        n <- graph_get(graph, id)
        if (!S7::S7_inherits(n, ScanNode)) {
          return(0)
        }
        cubes <- if (identical(n@direction, "bidir")) 20 else 7
        8 * cubes * .grid_planes(.node_grid(n))
      },
      numeric(1)
    )
  ))
  # A patch kernel (model inference) declares its own working set: the
  # planner cannot introspect an arbitrary model closure, and an
  # unpriced model is exactly the AEF-MLP OOM failure mode.
  patch_px <- max(c(
    0,
    vapply(
      members,
      function(id) {
        n <- graph_get(graph, id)
        if (S7::S7_inherits(n, PatchNode)) n@bytes_px else 0
      },
      numeric(1)
    )
  ))
  ins + 2 * widest + outs + scan_px + patch_px
}

# Per-pixel COMPUTE estimate for one stage's kernel, in flops. The
# memory companion to .stage_bytes_per_px, consumed by the placement
# pass's fuse-vs-materialise comparison. Coarse by design: the
# placement decision rides on order-of-magnitude separations (an
# elementwise mask ~10 flops/px, a 145-band MLP ~2e4), not
# percentages. Custom reducers are introspected: an mlp_project
# reducer's layer matrices live in its closure environment, which
# custom bodies keep (.slim_fn exemption), so matmul flops are
# recoverable as 2 * sum(nrow x ncol). A custom body without
# recognisable weights: or any scan: returns NA: unknown compute
# cost, which the placement pass treats as never-fuse-uncapped.
.stage_flops_per_px <- function(graph, members) {
  sum(vapply(
    members,
    function(id) {
      n <- graph_get(graph, id)
      if (S7::S7_inherits(n, FocalNode)) {
        return(if (length(n@offsets)) nrow(n@offsets) else (2 * n@radius + 1)^2)
      }
      if (S7::S7_inherits(n, PatchNode)) {
        return(n@flops_px)
      }
      if (S7::S7_inherits(n, ScanNode)) {
        return(NA_real_)
      }
      if (S7::S7_inherits(n, ReduceNode)) {
        if (!identical(n@op, "custom")) {
          pd <- .node_grid(graph_get(graph, n@parents[[1L]]))@dims
          return(max(1, prod(pd[names(pd) %in% n@over])))
        }
        if (!length(n@fn)) {
          return(NA_real_)
        }
        w <- .mlp_weights(n)
        if (length(w)) {
          return(
            2 *
              sum(vapply(
                w,
                function(m) {
                  nrow(m) * ncol(m)
                },
                numeric(1)
              ))
          )
        }
        return(NA_real_)
      }
      1
    },
    numeric(1)
  ))
}

# Per-pixel ACTIVATION footprint of a stage's kernel when it runs
# fused on a whole read window, in bytes: the input planes plus the
# widest pair of adjacent live layers of an introspected matmul chain
# (for elementwise/focal kernels just the input and output planes).
# A fused kernel executes at READ granularity: no chunking: so this
# times the window pixel count is what one reader's XLA client holds
# live; the placement pass refuses fusion when that does not fit
# (measured: the 64->256->256->1 AEF MLP at ~2 KB/px ran a 4.2 Mpx
# window to ~9 GB per reader and OOM-killed the fleet at crop=2048,
# while the same kernel fit at crop=1024).
.stage_fuse_act_bytes_px <- function(graph, members, nb_in) {
  maxw <- 0
  f64 <- FALSE
  for (id in members) {
    n <- graph_get(graph, id)
    if (identical(n@grid@dtype, "f64")) {
      f64 <- TRUE
    }
    if (S7::S7_inherits(n, PatchNode)) {
      maxw <- max(maxw, n@bytes_px / 4)
    }
    if (
      S7::S7_inherits(n, ReduceNode) &&
        identical(n@op, "custom") &&
        length(n@fn)
    ) {
      w <- .mlp_weights(n)
      if (length(w)) {
        maxw <- max(maxw, 2 * max(vapply(w, nrow, numeric(1))))
      }
    }
  }
  # f64 members double the activation element size (defect hunt L4).
  (if (f64) 8 else 4) * (max(1, nb_in) + max(2, maxw))
}

.gcd2 <- function(a, b) if (b == 0) a else .gcd2(b, a %% b)
# in double: native blocks of mixed strip widths overflow an int32 LCM
.lcm2 <- function(a, b) as.numeric(a) / .gcd2(a, b) * b

# Node id -> the protos that read it as an input node.
.proto_refs <- function(protos) {
  ref_stages <- new.env(parent = emptyenv())
  for (j in seq_along(protos)) {
    for (nid in protos[[j]]$input_nodes) {
      k <- .key(nid)
      ref_stages[[k]] <- c(ref_stages[[k]], j)
    }
  }
  ref_stages
}

# Each proto's exports: members other stages read, its tail, and every
# requested sink among its members (multi-export).
.proto_exports <- function(protos, ref_stages, sink_ids) {
  lapply(seq_along(protos), function(i) {
    members <- sort(protos[[i]]$members)
    ext <- members[vapply(
      members,
      function(m) {
        r <- ref_stages[[.key(m)]]
        !is.null(r) && any(r != i)
      },
      logical(1)
    )]
    sort(unique(c(
      ext,
      members[[length(members)]],
      intersect(members, unname(sink_ids))
    )))
  })
}

# Plan-wide chunk dim: ONE spatial tiling for every stage, because the
# executors align input chunks by index, so chunk tables must tile
# identically across stages (sources with different native blocks
# would otherwise snap to different chunk heights). The target aims
# for garry_opt("chunk_target_px") but is capped by the per-worker RAM
# budget against the WORST per-pixel footprint of any stage: a fused
# stage holds device copies of its stacked members (outer dims, e.g.
# t = 55), one input buffer per input node and its exports
# (.stage_bytes_per_px). Snapping uses the LCM
# of all stages' native blocks per axis; incommensurable blocks fall
# back to no snapping (alignment is correctness, block snap is only a
# read optimisation).
.plan_chunk_dim <- function(graph, protos, exports) {
  bytes_per_px <- vapply(
    seq_along(protos),
    function(i) {
      s <- protos[[i]]
      .stage_bytes_per_px(graph, s$members, s$input_nodes, exports[[i]])
    },
    numeric(1)
  )
  px_cap <- garry_opt("ram_budget_mb") * 2^20 / max(bytes_per_px)
  target <- max(1, min(garry_opt("chunk_target_px"), px_cap))
  # A patch (model) stage wants the LARGEST chunk the RAM budget
  # allows: its kernel already saturates the machine, so intra-scene
  # chunk parallelism adds only dispatch and halo-recompute overhead
  # (measured: 2.1x recompute at ~580 px chunks under a 128 px halo).
  # An explicitly set chunk_target_px still wins (tests, tuning).
  has_patch <- any(vapply(
    protos,
    function(s) .has_member(graph, s$members, PatchNode),
    logical(1)
  ))
  if (has_patch && is.null(getOption("garry.chunk_target_px"))) {
    target <- max(1, px_cap)
  }
  side <- max(1L, as.integer(floor(sqrt(target))))

  blocks <- lapply(protos, function(s) .stage_block(graph, protos, s))
  block <- vapply(
    1:2,
    function(ax) {
      l <- Reduce(.lcm2, vapply(blocks, `[[`, integer(1), ax), 1)
      if (l > 2 * side) 1L else as.integer(l)
    },
    integer(1)
  )
  snap_to_blocks(c(side, side), block)
}

# Chunk-size policy (D14): tile a stage's grid by the plan-wide
# chunk dim. Source/warp stages read COARSER: their chunk dim is an
# integer multiple of the compute chunk dim sized toward
# garry_opt("read_target_px"), and reads split producer-side into
# per-compute-chunk store values (windowed reads of warped mosaics
# decompress the same source blocks whatever the window, so small
# read windows amplify transfer). A halo rides on the coarse window:
# coarse chunks are unions of whole compute chunks, so every compute
# chunk's halo-padded window is contained in the coarse window
# padded by the same halo (phase 11.2: this is what keeps 55
# per-slice mask-cleanup sources at 55 coarse reads instead of
# 55 x chunks halo'd reads).
# Plan-wide coarse-read target, in pixels. Reads want to be big (a
# windowed read of a warped mosaic decompresses the same source blocks
# whatever the window), but a coarse read region stays resident until
# every compute chunk it feeds has retired, and a stage consuming n
# input bands pins ALL n of its regions at once. So the target is
# capped so TWO of the widest stage's full window sets fit in
# garry_opt("read_budget_mb"): one set computing while the next set's
# reads drain (the scheduler launches reads window-major, so sets
# complete contiguously). A 2-input map keeps the full read_target_px;
# a 145-band MLP predict reads in windows ~140x smaller and holds the
# same bytes. The set is priced in BYTES per pixel (4 B x each input's
# outer-dim product), so one coalesced 145-band source input sizes the
# window exactly as 145 per-band inputs did: residency is identical,
# only the task and region count differ.
.plan_read_px <- function(bpx) {
  cap <- garry_opt("read_budget_mb") * 2^20 / (2 * max(c(4, bpx)))
  max(1, min(garry_opt("read_target_px"), cap))
}

# Bytes per pixel of each stage's input set. Priced once: every read of a sink
# with n inputs asks for that sink's set, which is n^2 lookups when read each time.
.plan_read_bpx <- function(graph, protos) {
  vapply(
    protos,
    function(s) {
      if (length(s$input_nodes) == 0L) {
        return(4)
      }
      sum(vapply(
        s$input_nodes,
        function(nid) {
          g <- .node_grid(graph_get(graph, nid))
          # true element size: f64 inputs pin twice the bytes (L4)
          (if (identical(g@dtype, "f64")) 8 else 4) * .grid_planes(g)
        },
        numeric(1)
      ))
    },
    numeric(1)
  )
}

.chunk_for <- function(
  grid,
  block,
  halo,
  kind,
  chunk_dim,
  read_px
) {
  if (kind == "reduce_combine") {
    return(ChunkGrid(
      grid = grid,
      chunk_dim = unname(grid@dims[c("x", "y")]),
      block_dim = c(1L, 1L),
      halo = 0L
    ))
  }
  if (kind %in% c("source_read", "warp")) {
    nx <- as.integer(grid@dims[["x"]])
    cxy <- as.numeric(chunk_dim)
    if (block[[1L]] >= nx && nx > chunk_dim[[1L]]) {
      # Full-width row bands for full-width-strip sources: a DEFLATE
      # strip decompresses whole whatever the window, so square read
      # windows re-decompress every strip once per window COLUMN
      # (~5x on the 8820-px bc grid). Full-width windows keep the
      # coarse chunks unions of whole compute chunks (integer
      # multiples on both axes), so the split contract holds.
      fx <- as.integer(ceiling(nx / cxy[[1L]]))
      fy <- max(
        1L,
        as.integer(floor(
          read_px / (fx * cxy[[1L]] * cxy[[2L]])
        ))
      )
      chunk_dim <- chunk_dim * c(fx, fy)
    } else {
      f <- max(
        1L,
        as.integer(floor(sqrt(
          read_px / prod(cxy)
        )))
      )
      chunk_dim <- chunk_dim * f
    }
  }
  ChunkGrid(
    grid = grid,
    chunk_dim = chunk_dim,
    block_dim = block,
    halo = as.integer(halo)
  )
}
