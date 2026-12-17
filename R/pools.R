#' @include daemon.R options.R
#' @keywords internal
NULL

# ---------------------------------------------------------------------------
# Pool management: machine probes (cores, RAM, cgroup, shm, per-pid
# anon), the width-1 compute-profile set, CPU affinity and per-plan
# shaping, and the public pool lifecycle (garry_daemons /
# garry_pool_hygiene / garry_daemons_set).
# ---------------------------------------------------------------------------

# Package-local runtime state shared across scheduler calls: daemon
# topology recorded by garry_daemons() (reader_threads = the per-reader
# CPU-affinity width, NA/NULL when uncapped), read by the placement
# pass's cost mode.
.garry_state <- new.env(parent = emptyenv())


# The CPUs this process may use: list(logical, cpus). `cpus` are the ids a
# daemon's mask may name; `logical` is how many of them the process can
# keep busy, which sizes the pools and the placement pass's widths. On
# Linux `cpus` is the process's affinity list, which a cgroup cpuset
# (docker --cpuset-cpus, systemd AllowedCPUs) or a parent's taskset
# narrows, and a cgroup CPU quota (docker --cpus, an ECS task's CPU)
# caps `logical`, rounded up. detectCores() counts the whole machine:
# pools sized from it on 4 of 20 CPUs ran 20 readers, a mask naming no
# allowed CPU failed and left its pool unpinned, and masks under a taskset
# moved daemons onto CPUs the run was never given. Elsewhere
# detectCores() is all there is. It can return NA: pools then size from
# an assumed 4 cores, which the warning says, once a session. The paths
# are injectable for tests.
.garry_cores <- function(
  status = "/proc/self/status",
  root = "/sys/fs/cgroup",
  self = "/proc/self/cgroup"
) {
  cpus <- .cpus_allowed(status)
  if (!is.null(cpus)) {
    n <- min(length(cpus), ceiling(.garry_cgroup_cpus(root, self)))
    return(list(logical = as.integer(n), cpus = cpus))
  }
  logi <- parallel::detectCores(logical = TRUE)
  if (is.na(logi) || logi < 1L) {
    logi <- 4L
    cli::cli_warn(
      c(
        "cannot read this machine's core count, so garry assumes {logi} cores.",
        "i" = "Pass {.arg read} and {.arg compute} to {.fn garry_daemons}, and set {.code garry.pool_affinity = \"off\"}: CPU masks wrap at the assumed count."
      ),
      class = c("garry_cores_warning", "garry_warning"),
      .frequency = "once",
      .frequency_id = "garry_cores_unknown"
    )
  }
  list(logical = as.integer(logi), cpus = seq_len(logi) - 1L)
}

# This process's affinity list from /proc ("0-3,8" as 0:3 and 8); NULL off
# Linux, or on a kernel whose status file has no such line. A line that
# is there and will not parse aborts.
.cpus_allowed <- function(status = "/proc/self/status") {
  if (!file.exists(status)) {
    return(NULL)
  }
  ln <- grep(
    "^Cpus_allowed_list:",
    .cgroup_lines(status, what = "cpu"),
    value = TRUE
  )
  if (!length(ln)) {
    return(NULL)
  }
  v <- trimws(sub("^Cpus_allowed_list:", "", ln[[1L]]))
  ids <- lapply(strsplit(v, ",", fixed = TRUE)[[1L]], function(part) {
    r <- suppressWarnings(as.integer(strsplit(part, "-", fixed = TRUE)[[1L]]))
    if (!length(r) || length(r) > 2L || anyNA(r) || r[[1L]] > r[[length(r)]]) {
      .cgroup_abort(status, .glue("its Cpus_allowed_list is {v}"), "cpu")
    }
    seq(r[[1L]], r[[length(r)]])
  })
  if (!length(ids)) {
    .cgroup_abort(status, "its Cpus_allowed_list is empty", "cpu")
  }
  sort(unique(unlist(ids)))
}

# The tightest cgroup CPU quota over this process's cgroup and its
# ancestors, in CPUs (quota / period); Inf when none. Walked as
# .garry_cgroup_mem() walks memory: a quota often sits on an ancestor,
# and a container sees its own cgroup at the mount root. cgroup v2 reads
# cpu.max ("max 100000" is none); v1 the cpu controller's CFS quota and
# period (a quota of -1 is none).
.garry_cgroup_cpus <- function(
  root = "/sys/fs/cgroup",
  self = "/proc/self/cgroup"
) {
  lv <- .cgroup_levels("cpu", root, self)
  best <- Inf
  for (dir in lv$dirs) {
    if (lv$v1) {
      fq <- file.path(dir, "cpu.cfs_quota_us")
      fp <- file.path(dir, "cpu.cfs_period_us")
      if (!file.exists(fq) || !file.exists(fp)) {
        next
      }
      q <- .cgroup_number(.cgroup_lines(fq, 1L, "cpu"), fq, "cpu")
      per <- .cgroup_number(.cgroup_lines(fp, 1L, "cpu"), fp, "cpu")
      if (q < 0) {
        next
      }
      src <- fp
    } else {
      f <- file.path(dir, "cpu.max")
      if (!file.exists(f)) {
        next
      }
      v <- strsplit(.cgroup_lines(f, 1L, "cpu"), " ", fixed = TRUE)[[1L]]
      if (length(v) != 2L) {
        .cgroup_abort(f, .glue("it holds {paste(v, collapse = ' ')}"), "cpu")
      }
      if (identical(v[[1L]], "max")) {
        next
      }
      q <- .cgroup_number(v[[1L]], f, "cpu")
      per <- .cgroup_number(v[[2L]], f, "cpu")
      src <- f
    }
    if (q <= 0 || per <= 0) {
      .cgroup_abort(src, .glue("its quota is {q} per period of {per}"), "cpu")
    }
    best <- min(best, q / per)
  }
  best
}

# This process's cgroup for `controller` and each ancestor up to the
# hierarchy's mount root, leaf first: list(v1, dirs). cgroup v1 (and
# hybrid hosts, where a controller stays on v1) reads that controller's
# line and mount; v2 the unified line. NULL off Linux or with no cgroup.
.cgroup_levels <- function(controller, root, self) {
  if (!file.exists(self)) {
    return(NULL)
  }
  what <- if (identical(controller, "memory")) "memory" else "cpu"
  ln <- .cgroup_lines(self, 50L, what)
  v1 <- grep(
    .glue("^[0-9]+:([^:]*,)?{controller}(,[^:]*)?:"),
    ln,
    value = TRUE
  )[1L]
  v2 <- grep("^0::", ln, value = TRUE)[1L]
  if (!is.na(v1)) {
    rel <- sub("^[^:]*:[^:]*:", "", v1)
    base <- file.path(root, controller)
  } else if (!is.na(v2)) {
    rel <- sub("^0::", "", v2)
    base <- root
  } else {
    return(NULL)
  }
  if (!nzchar(rel)) {
    return(NULL)
  }
  parts <- strsplit(sub("^/", "", rel), "/", fixed = TRUE)[[1L]]
  parts <- parts[nzchar(parts)]
  dirs <- vapply(
    rev(seq(0L, length(parts))),
    function(k) {
      if (k == 0L) {
        base
      } else {
        file.path(base, paste(parts[seq_len(k)], collapse = "/"))
      }
    },
    character(1)
  )
  list(v1 = !is.na(v1), dirs = dirs)
}

# The memory cgroup level whose limit binds this process, in MB:
# list(avail, current, limit, active_file, clean_cache, dirty_cache),
# where avail is the tightest (limit - usage + .cgroup_cache_avail())
# over the process's cgroup and every ancestor with a finite limit, and
# the rest belong to that level. clean_cache and dirty_cache split its
# page cache, active and inactive. NULL when no level is limited. A limit
# file that is there and will not read or parse aborts (.cgroup_lines()):
# only a level without one, or one holding "max", is unlimited.
# /proc/meminfo reports the HOST, so inside a container, a SLURM step or
# a systemd scope it can report tens of free GB while this process is a
# breath away from its own limit -- budgeting on it would overcommit
# straight into a cgroup OOM kill. Limits often sit on an ancestor
# (SLURM's job cgroup, a systemd slice), and usage counts the page cache
# the kernel reclaims at the limit, so the leaf alone either misses the
# limit or reads near-zero headroom in any run that has read a few GB.
#
# The walk includes the hierarchy's MOUNT ROOT. A container with a
# private cgroup namespace (Docker's default on cgroup v2, so every
# AL2023 Batch worker) sees its own cgroup as "0::/", whose files sit at
# the root itself; the walk used to skip it, so garry budgeted against
# the host's RAM there. A host's own root cgroup has no limit files, so
# including it costs nothing. cgroup v1 (and hybrid hosts, where memory
# stays on v1) reads the memory controller's line and files instead; a
# v1 container sees its cgroup at the mount root under a path that does
# not exist inside it, which the root step also covers. `root` and
# `self` are injectable for tests.
.garry_cgroup_mem <- function(
  root = "/sys/fs/cgroup",
  self = "/proc/self/cgroup"
) {
  lv <- .cgroup_levels("memory", root, self)
  if (is.null(lv)) {
    return(NULL)
  }
  f <- if (lv$v1) {
    c("memory.limit_in_bytes", "memory.usage_in_bytes")
  } else {
    c("memory.max", "memory.current")
  }
  keys <- if (lv$v1) {
    c("total_inactive_file", "total_active_file", "total_dirty", "total_writeback")
  } else {
    c("inactive_file", "active_file", "file_dirty", "file_writeback")
  }
  # NA when the level has no such file, Inf for "max"
  read1 <- function(p) {
    if (!file.exists(p)) {
      return(NA_real_)
    }
    v <- .cgroup_lines(p, 1L)
    if (identical(v, "max")) Inf else .cgroup_number(v, p)
  }
  # `keys` of the level's memory.stat in MB, read once so that they agree;
  # 0 for one it lacks
  stats <- function(dir) {
    p <- file.path(dir, "memory.stat")
    ln <- if (file.exists(p)) .cgroup_lines(p) else character(0)
    vapply(
      keys,
      function(name) {
        key <- paste0("^", name, " ")
        v <- sub(key, "", grep(key, ln, value = TRUE))
        if (length(v)) .cgroup_number(v[[1L]], p) / 2^20 else 0
      },
      numeric(1),
      USE.NAMES = FALSE
    )
  }
  best <- NULL
  for (dir in lv$dirs) {
    mx <- read1(file.path(dir, f[[1L]]))
    cur <- read1(file.path(dir, f[[2L]]))
    # v1 writes unlimited as ~2^63
    if (is.na(mx) || is.na(cur) || mx >= 2^60) {
      next
    }
    st <- stats(dir)
    cache <- st[[1L]] + st[[2L]]
    dirty <- min(cache, st[[3L]] + st[[4L]])
    avail <- max(
      0,
      (mx - cur) / 2^20 + .cgroup_cache_avail(cache - dirty, st[[1L]])
    )
    if (is.null(best) || avail < best$avail) {
      best <- list(
        avail = avail,
        current = cur / 2^20,
        limit = mx / 2^20,
        active_file = st[[2L]],
        clean_cache = cache - dirty,
        dirty_cache = dirty
      )
    }
  }
  best
}

# MB of a cgroup's page cache that an allocation may take. A task that
# reaches the limit reclaims clean file pages itself, before any OOM kill,
# whichever LRU list they are on: pages read twice go active, and a run
# that had read 210 GB of cubes twice under a 240 GB limit was left a
# compute budget of about 2.4 GB. So clean cache counts whole, less a
# margin, in the form of the kernel's MemAvailable: min(half the cache, a
# fixed headroom).
#
# The margin holds what is reclaimable but should stay: the mapped pages
# of R, GDAL and XLA, which are on these lists too and would only fault
# back in. It also covers what may be allocated between two readings
# without being priced: one reader's window set holds up to about 2.4 GB.
# Budgets commit garry.exec_ram_fraction of the answer, so a wide pool's
# growth has that share as well.
#
# Never under the inactive list alone, which the kernel takes first,
# writing back what is dirty on it. tmpfs is not in any of these figures:
# shmem pages sit on the anon lists, so a full store still uses up `avail`.
.cgroup_cache_margin_mb <- 2048
.cgroup_cache_avail <- function(clean, inactive) {
  max(inactive, clean - min(clean / 2, .cgroup_cache_margin_mb))
}

# A kernel-written cgroup or /proc file, whose failure leaves a limit
# unknown: budgeting past a memory limit risks the OOM kill it will
# deliver, and sizing past a CPU limit oversubscribes it.
.cgroup_lines <- function(path, n = -1L, what = "memory") {
  tryCatch(
    suppressWarnings(readLines(path, n = n, warn = FALSE)),
    error = function(e) .cgroup_abort(path, conditionMessage(e), what)
  )
}

.cgroup_number <- function(v, path, what = "memory") {
  n <- suppressWarnings(as.numeric(v))
  if (length(n) != 1L || is.na(n)) {
    .cgroup_abort(path, .glue("it holds {paste(v, collapse = ' ')}"), what)
  }
  n
}

.cgroup_abort <- function(path, why, what = "memory") {
  if (identical(what, "memory")) {
    msg <- "cannot read {.file {path}}, so this process's memory limit is unknown."
    hint <- "Make the cgroup files readable in this container."
    cls <- "garry_memory_error"
  } else {
    msg <- "cannot read {.file {path}}, so the CPUs this process may use are unknown."
    hint <- "Make the cgroup and {.file /proc} files readable in this container."
    cls <- "garry_cores_error"
  }
  cli::cli_abort(
    c(msg, "x" = "{why}", "i" = hint),
    class = c(cls, "garry_error"),
    call = NULL
  )
}

# Headroom (MB) under the binding cgroup limit; NA when unlimited.
.garry_cgroup_avail_mb <- function(
  root = "/sys/fs/cgroup",
  self = "/proc/self/cgroup"
) {
  .garry_cgroup_mem(root, self)$avail %||% NA_real_
}

# macOS reclaimable memory in MB via vm_stat, NA elsewhere or on parse
# failure. Darwin keeps truly-FREE pages near zero by design (file
# cache and inactive pages fill RAM), so memuse's freeram reads ~0.1 GB
# on an idle 7 GB machine and every garry budget clamps to its floor
# (measured on CI: the whole distributed suite serialised chunk-by-
# chunk and blew the 60-minute test budget at 28 min of CPU). The
# honest figure is free + inactive + speculative + purgeable: all
# reclaimable on demand. `lines` is injectable for off-platform tests.
.garry_darwin_avail_mb <- function(lines = NULL) {
  if (is.null(lines)) {
    if (!identical(Sys.info()[["sysname"]], "Darwin")) {
      return(NA_real_)
    }
    lines <- tryCatch(
      system2("vm_stat", stdout = TRUE, stderr = FALSE),
      error = function(e) character(0)
    )
  }
  if (length(lines) < 2L) {
    return(NA_real_)
  }
  ps <- suppressWarnings(as.numeric(
    sub(".*page size of (\\d+) bytes.*", "\\1", lines[[1L]])
  ))
  if (!is.finite(ps) || ps <= 0) {
    return(NA_real_)
  }
  page_of <- function(key) {
    ln <- grep(paste0("^Pages ", key, ":"), lines, value = TRUE)
    if (!length(ln)) {
      return(0)
    }
    v <- suppressWarnings(as.numeric(gsub("[^0-9]", "", ln[[1L]])))
    if (is.finite(v)) v else 0
  }
  pages <- page_of("free") +
    page_of("inactive") +
    page_of("speculative") +
    page_of("purgeable")
  if (pages <= 0) {
    return(NA_real_)
  }
  pages * ps / 2^20
}

# Available RAM in MB, as the MINIMUM of what the machine reports free and
# what this process's cgroup still allows. memuse supplies the machine
# figure portably (Linux/Windows/BSD); on macOS the vm_stat reclaimable
# figure replaces memuse's misleading freeram (see above). The cgroup
# term is what makes the answer meaningful inside a container, systemd
# scope or SLURM step, where the machine figure can be tens of GB while
# this process is a breath from its own limit. NA when neither can be
# determined, which leaves every budget open: that warns, once a session,
# and a run still ends in the same values.
.garry_ram_avail_mb <- function() {
  host <- .garry_darwin_avail_mb()
  why <- "no reading"
  if (!is.finite(host)) {
    host <- tryCatch(
      as.numeric(memuse::Sys.meminfo()$freeram) / 2^20,
      error = function(e) {
        why <<- conditionMessage(e)
        NA_real_
      }
    )
  }
  if (length(host) != 1L || !is.finite(host)) {
    host <- NA_real_
  }
  cg <- .garry_cgroup_avail_mb()
  if (is.na(host) && is.na(cg)) {
    cli::cli_warn(
      c(
        "cannot read the available RAM, so garry runs with no memory budget.",
        "x" = "{why}",
        "i" = "Nothing limits what runs at once: use fewer daemons if this machine runs short."
      ),
      class = c("garry_memory_warning", "garry_warning"),
      .frequency = "once",
      .frequency_id = "garry_ram_unknown"
    )
    return(NA_real_)
  }
  min(host, cg, na.rm = TRUE)
}

# Free space on /dev/shm in MB, NA when absent or unreadable. The mori
# store and the fetch cache live on tmpfs, whose pages are
# unreclaimable RAM; the budget's resident-byte accounting is an
# estimate decremented at queue-drop time, so physical high-water can
# run ahead of it within a flush window. This is the ground truth the
# budget refresh clamps against.
.garry_shm_free_mb <- function() {
  if (!dir.exists("/dev/shm")) {
    return(NA_real_)
  }
  .garry_statvfs_mb("/dev/shm")[["avail"]]
}

# Total, available and used MB of the filesystem holding `path` (NA
# when unreadable), as df reports them, without forking the host R
# process for df on every memory sweep.
.garry_statvfs_mb <- function(path) {
  v <- .Call("garry_statvfs_mb", path, PACKAGE = "garry")
  stats::setNames(v, c("total", "avail", "used"))
}

# Used space on /dev/shm in MB (the task log's shm samples), NA when
# absent or unreadable.
.garry_shm_used_mb <- function() {
  if (!dir.exists("/dev/shm")) {
    return(NA_real_)
  }
  .garry_statvfs_mb("/dev/shm")[["used"]]
}

# Human-readable size from MB: MB below 1 GiB (rounding small budgets
# to "0 GiB" erased both numbers from the oversized-chunk warning).
.garry_fmt_mb <- function(mb) {
  if (!is.finite(mb)) {
    return(as.character(mb))
  }
  if (mb >= 1024) {
    paste0(round(mb / 1024, 1), " GiB")
  } else if (mb >= 10) {
    paste0(round(mb), " MB")
  } else {
    paste0(signif(mb, 2), " MB")
  }
}

# Number of connected daemons in a mirai profile (0 if it has none).
.gd_n_compute <- function(prof) {
  as.integer(mirai::status(.compute = prof)$connections)
}

# Active compute-pool profile names: the N width-1 profiles
# garry_daemons() created (design/routed-dispatch.md). Every
# compute-facing seam (creation, teardown, affinity, pids, hygiene, ABI,
# warm-up, dispatch) loops this, and it is empty with no compute pool.
.comp_profiles <- function() {
  .garry_state$comp_profiles %||% character(0)
}

# Tasks a daemon is sent at once: one running and one queued behind it,
# so it never idles between tasks.
.daemon_depth <- 2L

# Total connected compute daemons across the profile set.
.comp_n <- function() {
  sum(vapply(.comp_profiles(), .gd_n_compute, integer(1)))
}

# A run id unique on this machine: the host pid plus a per-session count.
# It names the run's store regions and fetch directory, so it must not
# come from the RNG (drawing would move the user's .Random.seed, and two
# sessions seeded alike would share regions and a fetch directory).
.garry_run_id <- function() {
  n <- (.garry_state$run_count %||% 0L) + 1L
  .garry_state$run_count <- n
  .glue("{Sys.getpid()}x{n}")
}

# Which of `profiles` can take no task: fewer daemons connected than
# garry_daemons() started there, whose pids it recorded (none at all for a
# profile it did not start), or a dispatcher found stuck
# (.assert_pools_moving()).
.pools_down <- function(profiles) {
  have <- vapply(profiles, .gd_n_compute, integer(1), USE.NAMES = FALSE)
  want <- lengths(lapply(profiles, function(p) .garry_state$prof_pids[[p]]))
  stuck <- profiles %in% .garry_state$pool_stuck
  list(
    down = have < pmax(want, 1L) | stuck,
    have = have,
    want = want,
    stuck = stuck
  )
}

# Abort if a pool in `profiles` is short of the daemons it started with,
# or stuck. A lost daemon (an OOM kill, a crash) leaves its profile
# registered, and a wait on it can then last forever: a width-1 profile
# has no dispatcher to fail the task it lost, and a dispatcher strands a
# broadcast's last task when the one daemon that took no other task of it
# dies before taking that one, with every later task queued behind it.
# The check runs at a run's start and once a second in every wait. A pool
# stays down until garry_daemons() restarts it.
.assert_pools_alive <- function(profiles, call = rlang::caller_env()) {
  s <- .pools_down(profiles)
  if (!any(s$down)) {
    return(invisible(profiles))
  }
  p <- profiles[s$down]
  have <- s$have[s$down]
  want <- s$want[s$down]
  stuck <- s$stuck[s$down]
  lines <- ifelse(
    stuck,
    .glue("\"{p}\" takes no more tasks"),
    ifelse(
      want > 0L,
      .glue("\"{p}\" has {have} of its {want}"),
      .glue("\"{p}\" has none")
    )
  )
  cli::cli_abort(
    c(
      "{length(p)} garry daemon pool{?s} cannot run tasks: {lines}.",
      "i" = if (!all(stuck)) "A daemon was probably killed (out of memory?).",
      "i" = if (any(stuck)) "A broadcast left a task no daemon may take.",
      "i" = "Call {.fn garry_daemons} to restart the pools."
    ),
    class = c("garry_pool_error", "garry_error"),
    call = call
  )
}

# Abort if a dispatcher of `profiles` hands out no task with all its
# daemons connected: tasks queued, none running, and none finished since
# `before` (this function's value at the last check, a second or more
# ago). A task waits on an idle daemon for milliseconds at most, unless a
# broadcast left its sync generation open: its last task cancelled while
# queued, or its send cut partway. The next broadcast then puts every
# daemon in that generation, and its own last tasks can never go out
# (design/mirai-broadcast-wedge.md). garry does neither, so this is a
# defect, and no daemon of the pool takes a task again. The pool is
# marked stuck, so every later run fails at its start, until
# garry_daemons() restarts it; it is not closed from inside the wait. A
# width-1 profile has no dispatcher and no queue.
.assert_pools_moving <- function(profiles, before = list(), call = rlang::caller_env()) {
  now <- lapply(
    stats::setNames(nm = profiles),
    function(p) mirai::status(.compute = p)$mirai
  )
  blocked <- function(q) {
    !is.null(q) && q[["awaiting"]] > 0L && q[["executing"]] == 0L
  }
  stuck <- Filter(
    function(p) {
      blocked(now[[p]]) &&
        blocked(before[[p]]) &&
        now[[p]][["completed"]] == before[[p]][["completed"]]
    },
    profiles
  )
  if (length(stuck)) {
    .garry_state$pool_stuck <- union(.garry_state$pool_stuck, stuck)
    .assert_pools_alive(profiles, call = call)
  }
  now
}

# One idle step of a wait on `profiles`: a short sleep, and once a
# second the checks that every pool still has the daemons it started
# with and that its queue moves. A task a lost daemon leaves, or one a
# stuck dispatcher holds, can stay unresolved forever, and only this
# ends the wait.
.idle_step <- function(profiles, call = rlang::caller_env()) {
  last_check <- Sys.time()
  queues <- list()
  function() {
    if (difftime(Sys.time(), last_check, units = "secs") > 1) {
      .assert_pools_alive(profiles, call = call)
      queues <<- .assert_pools_moving(profiles, queues, call = call)
      last_check <<- Sys.time()
    }
    Sys.sleep(0.002)
  }
}

# Seconds a pool's close waits before it says what it waits for, and
# before it stops the daemons still mid-task.
.pools_close_s <- function() c(say = 3, kill = 60)

# Close garry's pools `profiles`, the only place garry closes one, once no
# daemon of them can still send a reply: closing a pool under a reply can
# hang R for good, in a race in NNG's IPC transport (fixed in NNG 1.12.5,
# not yet bundled in nanonext). Every daemon gets a pid probe, which it
# answers once it has finished what it holds, and a pool is done once each
# of its probes has come back, or its daemon has gone. A dispatcher pool is
# also done with its probes queued and nothing running: a stranded task, or
# an open generation, holds them for good (design/mirai-broadcast-wedge.md),
# and no daemon of it is mid-task. At `say` seconds the wait names the pools
# still mid-task and the daemons that have not answered. A Ctrl-C, or `kill`
# seconds, stops those daemons with SIGKILL, as a dead daemon cannot be
# mid-reply; the pools then close, and a Ctrl-C is raised again. A pool
# still mid-task with no daemon garry can identify (no pid recorded, or on
# Windows, where garry reads no command line) fails the close instead.
.pools_close <- function(profiles) {
  live <- profiles[vapply(profiles, .gd_n_compute, integer(1)) > 0L]
  probe <- .pool_send(quote(Sys.getpid()), live)
  answered <- function() {
    got <- Filter(Negate(mirai::unresolved), unlist(probe, recursive = FALSE))
    unlist(Filter(is.integer, lapply(got, function(h) h$data)))
  }
  # the pools still mid-task
  busy <- function() {
    Filter(
      function(p) {
        s <- mirai::status(.compute = p)
        q <- s$mirai
        open <- any(vapply(probe[[p]], mirai::unresolved, logical(1)))
        if (is.null(q)) {
          open && s$connections > 0L
        } else {
          open && (q[["executing"]] > 0L || q[["awaiting"]] == 0L)
        }
      },
      live
    )
  }
  # The daemons of pool `p` that have not answered, as pids whose process
  # still runs one: its command line names the pool's URL. A daemon lost
  # before the close never answers, and its pid may since have gone to
  # another process.
  pending <- function(p) {
    url <- mirai::nextget("url", .compute = p)
    pids <- setdiff(.garry_state$prof_pids[[p]], answered())
    ours <- vapply(
      pids,
      function(i) grepl(url, .pid_cmdline(i), fixed = TRUE),
      logical(1)
    )
    pids[ours]
  }
  # pools `ps`, with the daemons `pids` of each that have not answered
  mid_task <- function(ps, pids = lapply(ps, pending)) {
    who <- vapply(pids, paste, "", collapse = ", ")
    .glue(
      "\"{ps}\" ({ifelse(nzchar(who), paste('pid', who), 'no daemon garry can stop')})"
    )
  }
  wait <- .pools_close_s()
  t0 <- Sys.time()
  said <- FALSE
  # TRUE once no daemon is mid-task, FALSE at the deadline, NA on a Ctrl-C
  idle <- tryCatch(
    {
      repeat {
        ps <- busy()
        waited <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
        if (!length(ps) || waited >= wait[["kill"]]) {
          break
        }
        if (!said && waited >= wait[["say"]]) {
          said <- TRUE
          lines <- mid_task(ps)
          cli::cli_inform(
            c(
              "i" = "Closing garry's pools once no daemon is mid-task: {lines}.",
              " " = "A pool closed while a daemon replies can hang R for good (an NNG race, fixed in NNG 1.12.5 and not yet in nanonext).",
              " " = "Press Ctrl-C to close now by stopping those daemons; garry stops them after {wait[['kill']]} s."
            ),
            class = c("garry_pool_message", "garry_message")
          )
        }
        Sys.sleep(0.005)
      }
      !length(ps)
    },
    interrupt = function(i) NA
  )
  ps <- if (isTRUE(idle)) character(0) else busy()
  if (length(ps)) {
    pids <- lapply(ps, pending)
    lines <- mid_task(ps, pids)
    if (!all(lengths(pids))) {
      cli::cli_abort(
        c(
          "garry's pools cannot close while a daemon is mid-task: {lines}.",
          "x" = "garry cannot identify a daemon to stop in each of these pools.",
          "i" = "Wait for their tasks or stop their daemons, then call {.fn garry_daemons} again."
        ),
        class = c("garry_pool_error", "garry_error"),
        call = NULL
      )
    }
    tools::pskill(unlist(pids), tools::SIGKILL)
    cli::cli_inform(
      "Stopped {length(unlist(pids))} daemon{?s} still mid-task to close garry's pools: {lines}.",
      class = c("garry_pool_message", "garry_message")
    )
    while (length(busy())) {
      Sys.sleep(0.005) # until each pool has seen its daemons go
    }
  }
  suspendInterrupts(lapply(profiles, function(p) {
    mirai::daemons(0L, .compute = p)
  }))
  if (is.na(idle)) {
    rlang::interrupt()
  }
  invisible(NULL)
}

# Wait for a task, but not for a daemon that has gone. A caller with its
# own failure policy takes a bare error value back; otherwise it is the
# connection, not the task, and the caller would take it for a result.
.await_task <- function(
  h,
  profiles,
  lost = c("abort", "return"),
  call = rlang::caller_env()
) {
  lost <- match.arg(lost)
  idle <- .idle_step(profiles, call)
  while (mirai::unresolved(h)) {
    idle()
  }
  if (
    identical(lost, "abort") &&
      inherits(h$data, "errorValue") &&
      !inherits(h$data, "miraiError")
  ) {
    .task_abort("task failed on daemon", h$data, call = call)
  }
  h$data
}

# What a failed task reports. A bare error value is the connection: 19
# is a reset, the daemon dying under the task. A daemon's error is its
# header alone in as.character(): cli's bullets, where garry puts GDAL's
# cause and the next step, ride as `body`.
.task_failure <- function(x) {
  if (!inherits(x, "miraiError")) {
    code <- as.integer(x)
    if (identical(code, 19L)) {
      return("its daemon exited, probably killed (out of memory?)")
    }
    return(.glue("daemon connection error {code}"))
  }
  paste(c(as.character(x), attr(x, "body", exact = TRUE)), collapse = " ")
}

# Abort on a failed task: `what` failed, with the daemon's account, classed
# `class` and whatever garry class the daemon raised, so a handler sees the
# one condition on every route.
.task_abort <- function(
  what,
  x,
  class = "garry_task_error",
  ...,
  call = rlang::caller_env()
) {
  why <- .task_failure(x)
  raised <- grep("^garry_", attr(x, "condition.class", exact = TRUE), value = TRUE)
  cli::cli_abort(
    "{what}: {why}",
    class = unique(c(class, raised, "garry_error")),
    ...,
    call = call
  )
}

# Send one QUOTED expression to every daemon of each of `profiles`,
# shipping `...` as task args, and return the handles by profile without
# waiting: .pool_await() waits. do.call defeats everywhere()'s NSE so one
# language object serves the whole loop (probed 2026-08-02). A broadcast
# cut partway, by an interrupt or a time limit, leaves its dispatcher's
# sync generation open, and the next one wedges the pool
# (.assert_pools_moving()), so a send runs to its end. It never blocks:
# garry's pools set no memory limit for mirai to gate on.
.pool_send <- function(expr, profiles, ...) {
  args <- c(list(.wire(expr)), .wire(list(...)))
  stats::setNames(
    lapply(profiles, function(p) {
      suspendInterrupts(unclass(do.call(
        mirai::everywhere,
        c(args, list(.compute = p))
      )))
    }),
    profiles
  )
}

# Wait for broadcast handles `sent` (by profile, as .pool_send() returns
# them) on every profile before judging any, so a failure on one leaves no
# reply in flight on another, then abort on the first failure, naming its
# pool. A task that raised says why, classed `class`. A daemon lost under
# the broadcast (a bare error value, such as 19 for a reset connection), or
# a wait that found its pool down (.idle_step()), is a garry_pool_error as
# well, which `live_only` lets pass. Returns every value, in order.
.pool_await <- function(
  sent,
  live_only = FALSE,
  what = "a pool broadcast",
  class = "garry_pool_error",
  call = rlang::caller_env()
) {
  out <- list()
  raised <- lost <- NULL
  for (p in names(sent)) {
    got <- tryCatch(
      lapply(sent[[p]], .await_task, p, lost = "return", call = call),
      garry_pool_error = function(e) e
    )
    if (inherits(got, "condition")) {
      lost <- lost %||% list(p = p, why = conditionMessage(got))
      next
    }
    out <- c(out, got)
    bad <- Filter(function(r) inherits(r, "errorValue"), got)
    mine <- Filter(function(r) inherits(r, "miraiError"), bad)
    if (length(mine)) {
      raised <- raised %||%
        list(p = p, n = length(mine), why = .task_failure(mine[[1L]]))
    } else if (length(bad)) {
      lost <- lost %||% list(p = p, why = .task_failure(bad[[1L]]))
    }
  }
  if (!is.null(raised)) {
    p <- raised$p
    cli::cli_abort(
      c(
        "{what} failed on {raised$n} daemon{?s} of {.val {p}}.",
        "x" = "{raised$why}"
      ),
      class = c(class, "garry_error"),
      call = call
    )
  }
  if (!is.null(lost) && !live_only) {
    p <- lost$p
    cli::cli_abort(
      c(
        "{what} failed on {.val {p}}: its pool can no longer run it.",
        "x" = "{lost$why}"
      ),
      class = unique(c(class, "garry_pool_error", "garry_error")),
      call = call
    )
  }
  invisible(out)
}

# Broadcast one QUOTED expression to every daemon of `profiles`,
# shipping `...` as task args and awaiting completion. A task that fails
# aborts, classed `class` and saying `what` failed: a daemon that misses
# a broadcast keeps stale state. `live_only` is for work a dead daemon has
# no need of (hygiene, credentials, teardown): it skips a pool that is
# down (.pools_down()), which every run refuses until garry_daemons()
# restarts it, and a daemon lost under the broadcast ends that wait;
# otherwise both abort.
.pool_broadcast <- function(
  expr,
  profiles = .comp_profiles(),
  ...,
  live_only = FALSE,
  what = "a pool broadcast",
  class = "garry_pool_error",
  call = rlang::caller_env()
) {
  if (live_only) {
    profiles <- profiles[!.pools_down(profiles)$down]
  } else {
    .assert_pools_alive(profiles, call = call)
  }
  # Send to every profile, then wait. A fresh daemon's first task loads
  # garry, about a second, so a wait per profile before the next send is
  # that second per profile. The same reason as .garry_abi_check().
  .pool_await(
    .pool_send(expr, profiles, ...),
    live_only = live_only,
    what = what,
    class = class,
    call = call
  )
}

# A run's store broadcasts: the region drops it sends while it works, and
# the clear at its end, to the profiles that ran a task of the run (`used`,
# and use(p) as tasks go out). A daemon pins only regions its own tasks
# created, so a profile with no task holds none of the run's, and a
# broadcast to it would wait out whatever it is doing, such as a kernel
# warm-up. A drop is not waited for when sent, as it queues behind each
# reader's current read, but the run waits for every broadcast before it
# returns, and a daemon lost under one fails the run with a
# garry_pool_error naming the pool (.pool_await()). .run_guard() ends the
# run with finish() or fail().
.store_broadcasts <- function(used = character(0), call = rlang::caller_env()) {
  what <- "releasing the run's shared memory"
  sent <- list()
  done <- FALSE
  send <- function(expr, profiles, ...) {
    got <- .pool_send(expr, profiles, ...)
    for (p in names(got)) {
      sent[[p]] <<- c(sent[[p]], got[[p]])
    }
  }
  clear <- function(profiles) {
    send(quote(asNamespace("garry")$.daemon_shm_clear()), profiles)
  }
  # Wait for the broadcasts on `profiles`, all of them or those landed.
  settle <- function(profiles, landed = FALSE) {
    got <- list()
    for (p in intersect(names(sent), profiles)) {
      take <- !landed | !vapply(sent[[p]], mirai::unresolved, logical(1))
      got[[p]] <- sent[[p]][take]
      sent[[p]] <<- sent[[p]][!take]
    }
    .pool_await(got, what = what, call = call)
  }
  list(
    use = function(p) used <<- union(used, p),
    used = function() used,
    # Drop regions `regs`, after settling the drops that have landed, so a
    # daemon lost under one fails the run as soon as its reply comes back.
    drop = function(regs) {
      settle(names(sent), landed = TRUE)
      send(
        quote(asNamespace("garry")$.daemon_shm_drop(regs)),
        used,
        regs = regs
      )
    },
    finish = function() {
      done <<- TRUE
      clear(used)
      settle(used)
    },
    # A failed run's end, once the run's own frames have cancelled their
    # tasks and settled the writer: the clear and the wait as finish()
    # does, on every used pool that is not down (a pool that is down fails
    # every later run, and a wait on it only waits out the loss). Nothing
    # here touches a task of the run: a reply that landed uncollected maps
    # a region the clear frees. What fails is said once, as a message, so
    # the caller receives the run's own condition whatever `warn` is.
    fail = function() {
      if (done) {
        return(invisible(NULL))
      }
      done <<- TRUE
      fails <- character(0)
      keep <- function(expr) {
        tryCatch(expr, error = function(e) {
          fails <<- c(fails, gsub("\\s*\n\\s*", " ", conditionMessage(e)))
          NULL
        })
      }
      live <- keep(used[!.pools_down(used)$down])
      # No clear goes out before every compute daemon has received the tasks
      # queued for it. A daemon that receives a task whose input region a
      # clear has freed exits; a task already running keeps its input. A
      # compute task's inputs live on readers and on other compute daemons,
      # and a width-1 profile runs its queue in order, so a no-op's reply
      # means every task before it has been received.
      comp <- setdiff(live, "garry_read")
      keep(send(quote(NULL), comp))
      keep(settle(comp))
      live <- keep(live[!.pools_down(live)$down])
      keep(clear(live))
      keep(settle(live))
      if (length(fails)) {
        cli::cli_inform(
          c(
            "!" = "garry could not clean up after the run:",
            stats::setNames(
              gsub("([{}])", "\\1\\1", fails),
              rep("x", length(fails))
            ),
            "i" = "Call {.fn garry_daemons} to restart the pools."
          ),
          class = c("garry_pool_message", "garry_message")
        )
      }
      invisible(NULL)
    }
  )
}

# Evaluate `expr`, a run's body, and end its store broadcasts (`store`,
# .store_broadcasts()): finish() once it returns, fail() however else it
# ends (an error, an interrupt, a time limit). fail() runs as this frame
# exits, after the run's own frames have cancelled their tasks and settled
# the writer on their way out.
.run_guard <- function(expr, store) {
  on.exit(store$fail())
  out <- withVisible(expr)
  store$finish()
  if (out$visible) out$value else invisible(out$value)
}

# Close the outputs the writer daemon holds. A writer that dies under
# the close leaves its last blocks unflushed, so its loss aborts here
# (.await_task()) as a failed close does.
.writer_close <- function(call = rlang::caller_env()) {
  closed <- .pool_broadcast(
    quote(asNamespace("garry")$.daemon_write_close()),
    profiles = "garry_write",
    what = "closing the writer's outputs",
    class = "garry_write_error",
    call = call
  )
  for (r in closed) {
    if (length(r)) {
      .gdal_close_abort(names(r)[[1L]], r[[1L]], call)
    }
  }
  invisible(NULL)
}

# A failed run's end on the writer: wait out its queued writes, whose
# errors no longer matter, then close its handles so the partial output
# is closed and deletable (Windows cannot delete an open file). The run
# already has its error, so nothing here adds one.
.writer_settle <- function(tasks) {
  prof <- "garry_write"
  if (.gd_n_compute(prof) > 0L) {
    try(
      {
        lapply(tasks, function(w) .await_task(w$h, prof, lost = "return"))
        .pool_broadcast(
          quote(asNamespace("garry")$.daemon_write_close()),
          profiles = prof,
          live_only = TRUE
        )
      },
      silent = TRUE
    )
  }
  invisible(NULL)
}

# What a daemon must hold before it reads for a run. Daemons do not
# inherit host options, so read policy is resolved here and shipped. One
# list, so no route can miss an option.
.daemon_policy <- function() {
  list(
    garry.read_retry = garry_opt("read_retry"),
    garry.warp_tolerance = garry_opt("warp_tolerance"),
    .garry_open_bytes = .gdal_daemon_open_bytes() # no user option: see .gdal_quiet_remote()
  )
}

# Start a run on `profiles`: garry attached (user stage closures call
# the g_* vocabulary unqualified), the read policy set and, with `trim`,
# the previous run's arenas trimmed (a tail plan otherwise starts with
# the fleet at the predict plan's high-water).
.daemons_run_start <- function(profiles, trim = FALSE) {
  .pool_broadcast(
    quote({
      suppressMessages(library(garry))
      options(policy)
      ns <- asNamespace("garry")
      ns$.daemon_hygiene(trim = trim && ns$.daemon_gc_due())
    }),
    profiles = profiles,
    policy = .daemon_policy(),
    trim = trim,
    what = "starting the run"
  )
}

# Every daemon pid of a mirai profile: what the CPU masks and the memory
# measurements work from, so a daemon that will not answer stops the pool.
.garry_pool_pids <- function(profile) {
  unlist(.pool_broadcast(quote(Sys.getpid()), profiles = profile, what = "the pid query"))
}

# The command line of process `pid`, or "" for none: from /proc on Linux,
# from ps elsewhere on Unix (macOS). Windows gives "".
.pid_cmdline <- function(pid) {
  if (dir.exists("/proc/self")) {
    b <- tryCatch(
      readBin(file.path("/proc", pid, "cmdline"), "raw", 65536L),
      error = function(e) raw(0),
      warning = function(w) raw(0)
    )
    b[b == as.raw(0L)] <- as.raw(32L)
    rawToChar(b)
  } else if (.Platform$OS.type == "unix") {
    paste(
      suppressWarnings(system2(
        "ps",
        c("-o", "command=", "-p", pid),
        stdout = TRUE,
        stderr = FALSE
      )),
      collapse = " "
    )
  } else {
    ""
  }
}

# Measured ANONYMOUS resident memory (MB) summed over the daemon
# fleet, from /proc/<pid>/status RssAnon. Anon only, deliberately: the
# mori store regions are tmpfs mappings that appear in the RSS of every
# daemon that maps them (double counted fleet-wide) and are already
# clamped against physical /dev/shm free space; RssAnon is the part the
# byte-admission model prices as working sets (R heap, XLA buffers,
# compile arenas). NA off Linux, when no pid is readable, or when the
# pid set is empty. This is the scheduler's only PER-DAEMON
# measurement: the budgets are estimates corrected by aggregate free
# RAM, and every recent memory defect was an estimate diverging from
# reality with nothing attributing the divergence to the fleet.
.garry_anon_mb_of <- function(pid) {
  # a pid may have died since the pool snapshot (e.g. a torn-down
  # writer): the error is caught, and the connection warning that
  # precedes it must not leak either
  s <- tryCatch(
    suppressWarnings(readLines(.glue("/proc/{pid}/status"), warn = FALSE)),
    error = function(e) character(0)
  )
  ln <- grep("^RssAnon:", s, value = TRUE)
  if (length(ln) != 1L) {
    return(NA_real_)
  }
  kb <- suppressWarnings(as.numeric(
    strsplit(trimws(sub("^RssAnon:", "", ln)), "\\s+")[[1L]][[1L]]
  ))
  if (is.finite(kb)) kb / 1024 else NA_real_
}

.garry_fleet_anon_mb <- function(pids) {
  if (length(pids) == 0L) {
    return(NA_real_)
  }
  v <- vapply(pids, .garry_anon_mb_of, numeric(1))
  if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
}

# glibc malloc thresholds: big freed buffers get mmap'd and really returned to
# the OS instead of retained in arenas (a fused chunk otherwise leaves a daemon
# resident at its peak). These are read at process start, so they MUST be in the
# environment BEFORE daemons spawn -- children inherit them at exec. Only-if-
# unset, so a value the user exported themselves wins.
.garry_env_defaults <- function() {
  defs <- c(
    MALLOC_MMAP_THRESHOLD_ = "131072",
    MALLOC_TRIM_THRESHOLD_ = "131072"
  )
  unset <- defs[!nzchar(Sys.getenv(names(defs)))]
  if (length(unset)) do.call(Sys.setenv, as.list(unset))
}

# Cap each daemon of a pool to a disjoint interleaved CPU-affinity
# mask, so an XLA client created there sizes its thread pool to k CPUs
# instead of all cores. This is a GENERAL rule, not a reader special
# case: every process that may run an XLA client: readers via fused
# kernels, compute daemons always: gets a bounded, mostly-disjoint
# slice of the CPUs this process may use (.garry_cores()), which is
# what makes pool width a free
# parameter (slots) while admission controls concurrency. XLA sizes
# its eigen pool via tsl::port::MaxParallelism() = NumSchedulableCPUs,
# which respects sched_setaffinity, and the client inits lazily on the
# first g_jit: so affinity applied at pool creation bounds every
# later client (spike A, design/benchmark-history.md 2026-07-29: uncapped 93
# threads/daemon; k=2 -> 39 on disjoint pairs; k=1 SEGFAULTS the
# client, hence the hard floor of 2; spike B: 10 narrow clients ~2x
# the throughput of 2 uncapped fat ones on matmul kernels). Linux only;
# anywhere else the pool stays uncapped and the placement pass's
# .fuse_flops_max gate keeps wide kernels off the readers. On Linux a
# mask that cannot be set warns: the pool runs, on uncapped clients.
# `pids` take DISJOINT global slices in order: routed compute pools span
# N width-1 profiles, whose pids the caller combines. Returns the cap
# (NULL when uncapped) for .garry_state.
.pool_affinity_apply <- function(pids, k = NULL) {
  if (!identical(Sys.info()[["sysname"]], "Linux")) {
    return(NULL)
  }
  if (!nzchar(Sys.which("taskset"))) {
    .affinity_warn("the {.code taskset} program is not installed")
    return(NULL)
  }
  cr <- .garry_cores()
  n <- length(cr$cpus)
  k <- as.integer(k %||% max(2L, cr$logical %/% max(1L, length(pids))))
  if (k >= n) {
    return(NULL)
  } # cap would be a no-op
  # Masks take consecutive slices of the CPUs this process may use,
  # wrapping past the last.
  failed <- .taskset_each(pids, function(i) {
    lo <- ((i - 1L) * k) %% n
    cr$cpus[seq(lo, lo + k - 1L) %% n + 1L]
  })
  if (length(failed)) {
    .affinity_warn(
      "{.code taskset} failed on {length(failed)} of {length(pids)} daemon{?s}: {failed[[1L]]}"
    )
    return(NULL)
  }
  k
}

# Unmask `pids`, for work that wants every CPU this process may use, as a
# COG pass compressing on threads does (.cog_finalise). The caller restores
# the pool's masks with .pool_affinity_apply().
.pool_affinity_lift <- function(pids) {
  cpus <- .garry_cores()$cpus
  failed <- .taskset_each(pids, function(i) cpus)
  if (length(failed)) {
    cli::cli_warn(
      c(
        "cannot unmask the read pool's daemons, so each COG pass runs on its daemon's few CPUs.",
        "x" = "{.code taskset} failed on {length(failed)} of {length(pids)} daemon{?s}: {failed[[1L]]}"
      ),
      class = c("garry_affinity_warning", "garry_warning")
    )
  }
  invisible(NULL)
}

# Mask every thread of each of `pids` to the CPUs `cpus_of(i)` gives, and
# return taskset's complaint for each that failed. EVERY mask is applied
# before the caller judges success: an early return would leave the pool
# half re-masked while the recorded thread state kept the old width.
.taskset_each <- function(pids, cpus_of) {
  failed <- character(0)
  for (i in seq_along(pids)) {
    out <- suppressWarnings(system2(
      "taskset",
      c("-a", "-cp", paste(cpus_of(i), collapse = ","), pids[[i]]),
      stdout = TRUE,
      stderr = TRUE
    ))
    if (!is.null(attr(out, "status"))) {
      failed <- c(failed, paste(out, collapse = " "))
    }
  }
  failed
}

.affinity_warn <- function(what, env = parent.frame()) {
  why <- cli::format_inline(what, .envir = env)
  cli::cli_warn(
    c(
      "cannot pin the pool's daemons to CPUs, so their XLA clients run uncapped.",
      "x" = "{why}",
      "i" = "Install {.code util-linux}, or set {.code garry.pool_affinity = \"off\"} to run without masks."
    ),
    class = c("garry_affinity_warning", "garry_warning")
  )
}

# Re-shape the compute pool's affinity for THIS plan. The optimal pool
# shape is workload-dependent: fleets of moderate kernels (medians,
# matmuls) want many narrow daemons (spike B: 10 x 2-CPU ~2x two fat
# ones), while scan stages want few fat ones: each scan chunk is one
# long sequential-in-t kernel whose XLA program parallelises across
# the y/x plane, and a 2-CPU mask just makes both its compile and its
# execution slow while the byte budget keeps most of a wide pool idle
# anyway. Affinity is only sched_setaffinity, so it is re-appliable
# per execution in milliseconds: scan-bearing plans get half-machine
# masks (alternating halves; admission keeps ~2 active), everything
# else keeps the creation-time disjoint narrow masks.
.comp_pool_shape <- function(n_comp, n_scan = 0L) {
  if (is.null(.garry_state$comp_threads)) {
    return(invisible(NULL))
  }
  cores <- .garry_cores()$logical
  pids <- .garry_state$comp_pids
  if (n_scan > 0L && length(pids) > n_scan) {
    # Mixed per-role masks (routed scan plans): the designated scan
    # profiles get half-machine masks (scans are long sequential-in-t
    # kernels whose plane parallelism narrow masks starve), the map
    # profiles keep narrow disjoint slices: the mixed topology spike
    # B's data pointed at, expressible only with daemon identity.
    k_fat <- max(2L, cores %/% 2L)
    k_narrow <- max(2L, cores %/% max(1L, length(pids)))
    .pool_affinity_apply(pids[seq_len(n_scan)], k = k_fat)
    got <- .pool_affinity_apply(pids[-seq_len(n_scan)], k = k_narrow)
    if (!is.null(got)) {
      .garry_state$comp_threads <- got
    }
    # comp_threads alone cannot describe a mixed pool: the next uniform
    # plan must re-mask the scan daemons even when its width matches
    .garry_state$comp_mixed <- TRUE
    return(invisible(NULL))
  }
  k_want <- if (n_scan > 0L) {
    max(2L, cores %/% 2L)
  } else {
    max(2L, cores %/% max(1L, n_comp))
  }
  if (
    identical(.garry_state$comp_threads, k_want) &&
      !isTRUE(.garry_state$comp_mixed)
  ) {
    return(invisible(NULL))
  }
  got <- .pool_affinity_apply(pids, k = k_want)
  if (!is.null(got)) {
    .garry_state$comp_threads <- got
    .garry_state$comp_mixed <- FALSE
  }
  invisible(NULL)
}

#' Set up split mirai daemon pools for distributed execution.
#'
#' Two pools instead of one: `read` daemons execute source/warp read
#' tasks (and any kernels the placement pass fuses onto them), while
#' `compute` daemons run the materialised XLA stages. The resource
#' model is: **pool width is slots, admission is concurrency**. Every
#' daemon is pinned to a bounded, interleaved CPU mask at creation
#' (`garry_opt("pool_affinity")`; masks within a pool are mostly disjoint,
#' while read and compute masks overlap), so an XLA client created
#' anywhere is narrow rather than all-cores; the scheduler's live-RAM byte budgets
#' decide how many tasks are actually in flight; excess daemons idle
#' lean. Called with no arguments it sizes the pools to the CPUs this
#' process may use: `read` = one per CPU (remote fetch is
#' latency-bound, so a wide read pool keeps the network drain full) and
#' `compute` = a third of them, capped at 8 with a floor of 2; on CUDA
#' the compute pool is 2, since concurrent clients share one card. On
#' Linux those CPUs are the process's affinity list, which a container's
#' cpuset, a systemd scope's `AllowedCPUs` or a `taskset` narrows,
#' counted no higher than a cgroup CPU quota such as `docker --cpus`;
#' the masks name only CPUs on that list.
#' `collect(distributed = TRUE)` detects the pools automatically and
#' pre-compiles stage kernels on idle daemons at run start, scan kernels
#' on the `garry_opt("scan_profiles")` designated profiles only.
#'
#' You should not need to tune these. The cases for overriding: a
#' source API that throttles concurrent reads (smaller `read`); one
#' daemon per device on multi-GPU, or one per socket on NUMA
#' (`compute`); a memory-tight box (smaller `compute`, each daemon's
#' base XLA client is ~300 MB once warmed).
#'
#' garry runs its own parallelism through these pools, so run one garry
#' session and let it use the machine. Wrapping garry calls in forked or
#' multi-process workers, such as `parallel::mclapply()` or a parallel
#' `future` plan, is discouraged and at your own risk: GDAL, curl and XLA
#' hold state that does not survive a fork, and each worker's pools would
#' compete for the same cores, memory and `/dev/shm`.
#'
#' It also applies the sensible defaults so a workload script needs no
#' preamble: the glibc `MALLOC_*` thresholds are exported BEFORE the
#' daemons spawn (read at exec, so children inherit them), and
#' [garry_gdal_config()] runs on every read daemon. Neither touches the
#' host's own GDAL config (that would hide local sidecars for the
#' caller's reads); call [garry_gdal_config()] yourself to tune host-side
#' discovery. `MALLOC_*` is only-if-unset, and `gdal_config = FALSE`
#' skips the GDAL settings entirely, on every route. Headers registered
#' with [garry_http_auth()] are applied to the new pools.
#'
#' Pools from an earlier call close first, and only once none of their
#' daemons is running a task, such as a read or a kernel warm-up: a pool
#' closed while a daemon replies can hang R for good, through a race in
#' NNG's IPC transport (fixed in NNG 1.12.5, not yet bundled in nanonext).
#' After three seconds garry names the pools it waits on and the daemons
#' still mid-task. A Ctrl-C, or a minute's wait, stops those daemons and
#' closes the pools; after a Ctrl-C [garry_daemons_set()] is `FALSE` and
#' no pool is started. A pool still mid-task with no daemon garry can
#' identify to stop, as on Windows, fails the close with a
#' `garry_pool_error`.
#'
#' @param read Read-pool daemon count; `NULL` (default) uses one per
#'   CPU this process may use. `0` tears the pool down.
#' @param compute Compute-pool daemon count; `NULL` (default) uses a
#'   third of those CPUs, capped at 8 with a floor of 2 (2 on
#'   CUDA: concurrent clients share one card). Scan tasks run only on
#'   the first `garry_opt("scan_profiles")` daemons, so width adds
#'   neither scan compiles nor scan memory. Larger pools are SAFE at
#'   any width (per-daemon affinity masks and byte admission) and pay
#'   off for fleets of independent non-fusable tasks; they are an
#'   explicit choice, not the default. `0` tears down.
#' @param read_handles Open-handle cache depth on read daemons.
#'   `NULL` (default) uses `garry_opt("read_handles")`. Depth 1 suits
#'   per-slice mosaics that are rarely revisited (every open warped
#'   mosaic pins warper and connection memory); plans revisiting a few
#'   local multi-band files across many windows want a depth covering
#'   the interleaved file count, since closing a dataset discards its
#'   GDAL block cache.
#' @param gdal_config Apply [garry_gdal_config()] on the read daemons
#'   (default `TRUE`). The host session's GDAL config is never changed;
#'   call [garry_gdal_config()] yourself for host-side discovery. Set
#'   `FALSE` to leave the daemons on GDAL's defaults too (e.g. when
#'   mixing local multi-file reads). Either way every daemon's GDAL
#'   block cache is capped at `garry_opt("gdal_cachemax_mb")`: GDAL's
#'   own default is 5% of RAM per process.
#' @return Invisibly, `list(read =, compute =)`.
#' @seealso [garry_daemons_set()], [garry_pool_hygiene()], [collect()]
#' @export
garry_daemons <- function(
  read = NULL,
  compute = NULL,
  read_handles = NULL,
  gdal_config = TRUE
) {
  if (is.null(read) || is.null(compute)) {
    cr <- .garry_cores()
    # Machine-derived defaults (the routed width/K sweep,
    # design/benchmark-history.md):
    # - compute: cores/3 capped at 8 (floor 2). Scan tasks are confined
    #   to the scan_profiles daemons, so width does not multiply scan
    #   compiles or scan memory; the sweep measured the sweet spot at 6
    #   on a 20-core box, with width beyond it flat. CUDA keeps 2:
    #   concurrent clients share one card.
    # - read: one per usable CPU. Remote fetch is LATENCY-bound, and
    #   width = cores keeps ODC parity. A pipeline of LOCAL raw-cube
    #   reads competing with compute for cores pins its own width.
    if (is.null(compute)) {
      compute <- if (identical(garry_opt("device"), "cuda")) {
        2L
      } else {
        max(2L, min(cr$logical %/% 3L, 8L))
      }
    }
    if (is.null(read)) read <- cr$logical
  }
  .garry_opt_check()
  count <- function(v, arg, min = 0) {
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v < min || v != round(v)) {
      cli::cli_abort(
        "{.arg {arg}} must be a single whole number >= {min}, not {.val {v}}.",
        call = rlang::caller_env(2)
      )
    }
    as.integer(v)
  }
  read <- count(read, "read")
  compute <- count(compute, "compute")
  read_handles <- count(read_handles %||% garry_opt("read_handles"), "read_handles", 1)
  # MALLOC_* must be exported BEFORE the daemons spawn (read at exec). The GDAL
  # config is applied on the read daemons below, NOT on the host session:
  # DISABLE_READDIR_ON_OPEN=EMPTY_DIR would hide local sidecars (overviews,
  # world files) for the caller's own reads. Call garry_gdal_config() yourself
  # to tune host-side discovery.
  .garry_env_defaults()
  .garry_state$pools_set <- FALSE
  # Under covr, daemons must not load the INSTRUMENTED garry: covr
  # bakes a trace-file finalizer into the instrumented package, and a
  # daemon hitting the (benign) XLA teardown segfault leaves a
  # truncated trace that aborts covr's merge ("error reading from
  # connection", diagnosed 2026-08-12). Dropping covr's temp library
  # from R_LIBS for the spawn makes daemons run the normally installed
  # garry: identical formals (the ABI token passes), no trace files.
  # Daemon-process execution is therefore uncounted in coverage; the
  # single-process equivalence tests exercise the same logic on the
  # host, where it IS counted.
  restore_libs <- .covr_daemon_libs()
  if (!is.null(restore_libs)) {
    on.exit(restore_libs(), add = TRUE)
  }
  # The previous generation closes first, whole, once none of its daemons
  # can still send a reply (.pools_close()), so generations never mix.
  .pools_close(c("garry_read", .comp_profiles(), "garry_write"))
  .garry_state$comp_profiles <- NULL
  .garry_state$prof_pids <- NULL
  .garry_state$pool_stuck <- NULL
  mirai::daemons(read, .compute = "garry_read")
  # Compute pool: N width-1 direct-connection profiles (no dispatcher
  # processes), giving the scheduler daemon identity: exact per-profile
  # kernel warmth and scan-memory confinement
  # (design/routed-dispatch.md).
  if (compute > 0L) {
    profs <- .glue("garry_comp_{seq_len(compute)}")
    for (p in profs) {
      mirai::daemons(1L, dispatcher = FALSE, .compute = p)
    }
    .garry_state$comp_profiles <- profs
  }
  # ONE writer daemon rides along with the pools: streamed sink chunks
  # write there instead of on the host dispatch thread (GTiff is
  # single-writer, so one daemon serialises file access safely while
  # isolating the write-path conversion transients away from the
  # host). Lean: no anvl, no GDAL session config needed.
  mirai::daemons(
    if (read > 0L || compute > 0L) 1L else 0L,
    .compute = "garry_write"
  )
  pools <- c(
    if (read > 0L) "garry_read",
    if (compute > 0L) .comp_profiles(),
    if (read > 0L || compute > 0L) "garry_write"
  )
  # Fleet pids, recorded once per pool generation and before any other
  # task, so a close can stop a daemon stuck in this setup: the per-daemon
  # RSS poll (refresh_mem_budgets) reads /proc/<pid>/status against them,
  # and the affinity/shaping calls mask them by global index (one pid
  # collection round trip per generation, shared by both).
  .garry_state$comp_pids <- if (compute > 0L) {
    unlist(lapply(.comp_profiles(), .garry_pool_pids))
  } else {
    integer(0)
  }
  p_read <- if (read > 0L) .garry_pool_pids("garry_read") else integer(0)
  p_write <- if (read > 0L || compute > 0L) {
    .garry_pool_pids("garry_write")
  } else {
    integer(0)
  }
  .garry_state$pool_pids <- c(p_read, .garry_state$comp_pids, p_write)
  # by profile: the widths .assert_pools_alive() holds each pool to, and
  # the daemons a close may have to stop mid-task
  .garry_state$prof_pids <- c(
    list(garry_read = p_read, garry_write = p_write),
    stats::setNames(as.list(.garry_state$comp_pids), .comp_profiles())
  )
  # pid -> role, for the task log's per-daemon rss rows
  .garry_state$pid_role <- stats::setNames(
    rep(
      c("read", "comp", "write"),
      c(length(p_read), length(.garry_state$comp_pids), length(p_write))
    ),
    .garry_state$pool_pids
  )
  # GDAL's block cache defaults to 5% of RAM PER PROCESS: ~12 GB on a
  # 240 GB worker for each compute daemon and the writer, which read and
  # write through GDAL but never ran garry_gdal_config(). Cap every pool
  # at garry.gdal_cachemax_mb (.gdal_cache_cap applies it immediately).
  # The option goes with it, first: read slabs and garry_gdal_config()
  # size from it. It is fixed for the pool's life.
  if (length(pools)) {
    .pool_broadcast(
      quote({
        options(garry.gdal_cachemax_mb = mb)
        asNamespace("garry")$.gdal_cache_cap(mb)
      }),
      profiles = pools,
      mb = as.numeric(garry_opt("gdal_cachemax_mb")),
      what = "capping the GDAL block cache"
    )
  }
  if (read > 0L) {
    # Read daemons: the handle-cache depth, and once, for the pool's life,
    # the GDAL config.
    .pool_broadcast(
      quote({
        suppressMessages(library(garry))
        asNamespace("garry")$.gdal_handle_cap(hc)
        if (cfg) {
          garry::garry_gdal_config()
        }
      }),
      profiles = "garry_read",
      hc = read_handles,
      cfg = isTRUE(gdal_config),
      what = "setting up the read pool"
    )
  }
  # Pool CPU affinity (see .pool_affinity_apply): applied at pool
  # creation, BEFORE any kernel jits an XLA client anywhere. The
  # compute pool is skipped on a CUDA device (its daemons drive the
  # GPU; pinning their host threads buys nothing and can starve H2D).
  .garry_state$abi_ok <- NULL # fresh pools: re-check the ABI token
  .garry_state$prof_warm <- NULL # fresh pools hold no compiled programs
  aff <- identical(garry_opt("pool_affinity"), "auto")
  .garry_state$reader_threads <- if (aff && read > 0L) {
    .pool_affinity_apply(p_read)
  }
  .garry_state$comp_threads <- if (
    aff && compute > 0L && !identical(garry_opt("device"), "cuda")
  ) {
    .pool_affinity_apply(.garry_state$comp_pids)
  }
  .garry_state$comp_mixed <- FALSE
  # Credentials registered with garry_http_auth() reach new pools too.
  if (length(.garry_state$http_auth) && (read > 0L || compute > 0L)) {
    .http_auth_push()
  }
  .garry_state$pools_set <- read > 0L && compute > 0L
  invisible(list(read = read, compute = compute))
}

#' Reclaim daemon memory across the pools.
#'
#' Asks every daemon in the pools to release caches and return freed
#' heap pages to the operating system (glibc `malloc_trim`). With
#' `deep = TRUE` the daemons' jit caches are also evicted, forcing
#' recompiles on next use (roughly a second per map kernel, tens of
#' seconds per scan kernel); reserve that for memory pressure. Daemons
#' already collect and trim on their own: during a run once 128 MB of
#' task transients have passed since their last pass (a full collection
#' every 512 MB), and at the start of a scheduler run once 128 MB have
#' passed since their last full one. Call this between pipeline phases
#' when the fleet should idle lean.
#'
#' @param deep Also evict the jit caches?
#' @return Invisibly `NULL`.
#' @seealso [garry_daemons()]
#' @export
garry_pool_hygiene <- function(deep = FALSE) {
  if (isTRUE(deep)) {
    .garry_state$prof_warm <- NULL
  }
  .pool_broadcast(
    quote(asNamespace("garry")$.daemon_hygiene(deep = d)),
    profiles = c("garry_read", .comp_profiles(), "garry_write"),
    d = deep,
    live_only = TRUE
  )
  invisible(NULL)
}

#' Are the garry daemon pools set?
#'
#' `TRUE` from [garry_daemons()] creating read and compute pools until
#' they are torn down. This is the default for the `distributed` argument
#' of [collect()], so `collect(x)` uses the pools when they are set and
#' runs in this R session otherwise. Mirrors `mirai::daemons_set()`: it
#' says the pools were set, not that every daemon is alive, so a pool that
#' lost a daemon stays `TRUE` and the next run fails with a
#' `garry_pool_error`, rather than moving onto the process the pools
#' protect. [garry_daemons()] restarts them.
#'
#' @return A single logical.
#' @export
garry_daemons_set <- function() {
  isTRUE(.garry_state$pools_set)
}

# Whether `lib` holds a garry that covr instrumented. covr's add_hooks()
# writes hooks calling covr into the package's load script, which a plain
# install never names. Any `covr:::` call counts, not one function: covr
# 4.0 dropped `covr:::save_trace` from the hooks, and daemons loaded the
# instrumented garry until this matched more than that one name.
.covr_instrumented <- function(lib) {
  ls_ <- file.path(lib, "garry", "R", "garry")
  file.exists(ls_) &&
    any(grepl(
      "covr:::",
      tryCatch(readLines(ls_, warn = FALSE), error = function(e) {
        character(0)
      }),
      fixed = TRUE
    ))
}

# Coverage-safe daemon library path: when covr is active, scope R_LIBS
# (for the daemon spawn only) to exclude covr's temp install library,
# provided the real garry exists elsewhere on the path. Returns a
# restore closure, or NULL when nothing needs doing. See the call site
# in garry_daemons() for the full rationale.
.covr_daemon_libs <- function() {
  if (!identical(Sys.getenv("R_COVR"), "true")) {
    return(NULL)
  }
  # Identify covr's temp library by CONTENT, not via find.package():
  # under testthat::test_local() the host garry is pkgload-loaded from
  # the SOURCE TREE, so find.package() points there while covr's
  # instrumented install still sits first on the lib path (diagnosed
  # 2026-08-12: daemons resolved the instrumented copy and wrote the
  # corrupt traces).
  libs <- .libPaths()
  bad <- vapply(libs, .covr_instrumented, logical(1))
  clean <- libs[!bad]
  has_garry <- vapply(
    clean,
    function(l) {
      file.exists(file.path(l, "garry", "R", "garry"))
    },
    logical(1)
  )
  if (!any(bad) || !any(has_garry)) {
    return(NULL)
  } # nothing to strip, or no clean garry to fall back to
  old <- Sys.getenv("R_LIBS", unset = NA)
  Sys.setenv(R_LIBS = paste(clean, collapse = .Platform$path.sep))
  function() {
    if (is.na(old)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = old)
  }
}
