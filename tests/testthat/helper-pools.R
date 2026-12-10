# Split-pool boilerplate for tests: spin up the pools, tear them down
# when the calling test exits (withr::defer). Replaces the two-line
# garry_daemons(...) / on.exit(garry_daemons(0, 0, ...)) pattern at
# ~50 sites; tests that kill, rebuild or partially tear down pools
# keep explicit calls.
local_pools <- function(read, compute, ..., gdal_config = FALSE,
                        env = parent.frame()) {
  garry_daemons(read, compute, gdal_config = gdal_config, ...)
  withr::defer(garry_daemons(0, 0, gdal_config = FALSE), envir = env)
}

# Run `code` under a temporary chunk-size target (shared by the
# oracle/scan/chunk-invariance sweeps; was four inline copies).
.with_chunk_px <- function(px, code) {
  old <- options(garry.chunk_target_px = px)
  on.exit(options(old))
  force(code)
}

# An empty kernel cache for one test, restored after it.
.local_kernel_cache <- function(env = parent.frame()) {
  e <- garry:::.daemon_cache
  held <- as.list(e, all.names = TRUE)
  rm(list = ls(e, all.names = TRUE), envir = e)
  withr::defer(
    {
      rm(list = ls(e, all.names = TRUE), envir = e)
      list2env(held, envir = e)
    },
    envir = env
  )
  e
}

# The most tasks of `pool` a task log shows in flight at once: what a gate
# holding a run back leaves to see.
.max_in_flight <- function(tlog, pool = "read") {
  d <- utils::read.csv(tlog)
  keys <- d$key[d$event == "launch" & d$pool == pool]
  d <- d[d$event %in% c("launch", "done") & d$key %in% keys, ]
  max(cumsum(ifelse(d$event == "launch", 1L, -1L)))
}

# A retry's backoff is the jitter times a delay, so at zero jitter retries
# run back to back.
.local_no_backoff <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(runif = function(n, ...) numeric(n), .package = "stats", .env = env)
}

# garry's `name` is `fn` on every daemon of `prof` for the calling test, and
# the real one again after it. A task resolves garry's functions in its
# daemon's namespace, so a mock on the host never reaches one.
.local_daemon_mock <- function(name, fn, prof, env = parent.frame()) {
  garry:::.garry_abi_check(prof) # the guard would refuse a mock that skews
  swap <- function(f) {
    mirai::collect_mirai(mirai::everywhere(
      {
        ns <- asNamespace("garry")
        unlockBinding(name, ns)
        assign(name, f, envir = ns)
      },
      name = name,
      f = f,
      .compute = prof
    ))
  }
  real <- get(name, envir = asNamespace("garry"))
  swap(fn)
  withr::defer(swap(real), envir = env)
}
