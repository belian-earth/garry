#' @include passes.R
#' @keywords internal
NULL

#' Summarise a `garry.task_log` CSV.
#'
#' Summarises the task log CSV the distributed routes write when
#' the `garry.task_log` option is set (see [garry_options()]; schema
#' `time,event,key,pool,slot,mb,store_mb,ready`): per-stage task counts
#' and run/queue-wait quantiles, maximum concurrency, the drain vs
#' host-tail split, and the peak measured (per-daemon anonymous RSS) vs
#' modelled (in-flight + resident) memory, with the fleet peak split by
#' daemon role. Logs that carry them also report the calling process's
#' peak anonymous RSS, the binding memory cgroup's peak usage against
#' its limit and the most clean page cache in that usage, which the
#' kernel gives up on demand, peak `/dev/shm` use, and the tightest
#' compute admission budget. It answers "where did the time and memory go" for a
#' distributed run.
#'
#' @param path Path to a task-log CSV written by a distributed run.
#' @return Invisibly, a list: `events` (event counts), `tasks` (one row
#'   per launch/done pair: key, pool, slot, mb, store_mb, wait_s,
#'   queue_s, run_s, harvest_s), `stages` (per-stage counts, p50/p95 run
#'   and wait seconds, p50 queue and harvest seconds), `pools` (per-pool
#'   task counts, summed and p50 run seconds over every run, and the last
#'   run's daemon count and utilisation, its busy seconds over daemons x
#'   the run's span), `max_concurrency`,
#'   `drain_s`, `host_tail_s`,
#'   `peak_model_mb`, `peak_rss_mb`, `peak_rss_by_role` (named MB),
#'   `peak_host_mb`, `peak_cgroup_mb`, `cgroup_limit_mb`,
#'   `peak_cache_mb`, `peak_shm_mb` and `min_comp_budget_mb` (`NA` when
#'   the log has no such rows).
#'   Printed as a cli summary.
#' @export
garry_task_report <- function(path) {
  if (!file.exists(path)) {
    .garry_error(paste0("no task log at ", path), "garry_report_error")
  }
  df <- utils::read.csv(path, stringsAsFactors = FALSE)
  need <- c("time", "event", "key", "pool", "slot", "mb", "store_mb", "ready")
  if (!all(need %in% names(df))) {
    .garry_error(
      paste0(
        "not a garry task log (expected header time,event,key,pool,slot,",
        "mb,store_mb,ready; logs from before the schema was locked have ",
        "no header)"
      ),
      "garry_report_error"
    )
  }
  df$time <- as.numeric(df$time)
  df <- df[order(df$time), , drop = FALSE]
  # A log holds every run that wrote to it, and task keys restart each
  # run: number the runs at their run_start markers (a log from before
  # the markers is one run) and pair within a run.
  df$run <- cumsum(df$event == "run_start")
  n_runs <- max(1L, length(unique(df$run[df$event != "run_start"])))
  events <- table(df$event[df$event != "run_start"])

  la <- df[
    df$event == "launch",
    c("time", "run", "key", "pool", "slot", "mb", "store_mb", "ready")
  ]
  names(la)[[1L]] <- "t_launch"
  do <- df[df$event == "done", c("time", "run", "key")]
  names(do)[[1L]] <- "t_done"
  sa <- df[df$event == "start", c("time", "run", "key")]
  names(sa)[[1L]] <- "t_start"
  en <- df[df$event == "end", c("time", "run", "key")]
  names(en)[[1L]] <- "t_end"
  # the k-th launch of a key in a run pairs with its k-th done (and
  # start and end)
  nth <- function(x) stats::ave(seq_along(x$key), x$run, x$key, FUN = seq_along)
  la$nth <- nth(la)
  do$nth <- nth(do)
  sa$nth <- nth(sa)
  en$nth <- nth(en)
  tasks <- merge(la, do, by = c("run", "key", "nth"))
  tasks <- merge(tasks, sa, by = c("run", "key", "nth"), all.x = TRUE)
  tasks <- merge(tasks, en, by = c("run", "key", "nth"), all.x = TRUE)
  # With daemon start and end times (logs from garry's timed launches),
  # run time is end - start, queue time (behind the daemon's previous
  # task) is start - launch, and harvest lag (the result's return and
  # the host noticing it) is done - end. Logs with start times only run
  # to done; without either, launch-to-done holds them all.
  started <- !is.na(tasks$t_start)
  ended <- !is.na(tasks$t_end)
  tasks$queue_s <- ifelse(started, tasks$t_start - tasks$t_launch, NA_real_)
  tasks$run_s <- ifelse(ended, tasks$t_end, tasks$t_done) -
    ifelse(started, tasks$t_start, tasks$t_launch)
  tasks$harvest_s <- ifelse(ended, tasks$t_done - tasks$t_end, NA_real_)
  tasks$wait_s <- tasks$t_launch - suppressWarnings(as.numeric(tasks$ready))
  tasks$stage <- sub("^([a-z]+[0-9]+)_.*$", "\\1", tasks$key)

  q <- function(x, p) {
    if (length(x)) {
      round(stats::quantile(x, p, na.rm = TRUE, names = FALSE), 3)
    } else {
      NA_real_
    }
  }
  stages <- do.call(
    rbind,
    c(list(data.frame(
      stage = character(0),
      pool = character(0),
      n = integer(0),
      run_p50 = numeric(0),
      run_p95 = numeric(0),
      wait_p50 = numeric(0),
      wait_p95 = numeric(0),
      queue_p50 = numeric(0),
      harvest_p50 = numeric(0)
    )), lapply(split(tasks, tasks$stage), function(s) {
      data.frame(
        stage = s$stage[[1L]],
        pool = s$pool[[1L]],
        n = nrow(s),
        run_p50 = q(s$run_s, 0.5),
        run_p95 = q(s$run_s, 0.95),
        wait_p50 = q(s$wait_s, 0.5),
        wait_p95 = q(s$wait_s, 0.95),
        queue_p50 = q(s$queue_s, 0.5),
        harvest_p50 = q(s$harvest_s, 0.5)
      )
    }))
  )
  stages <- stages[order(stages$stage), , drop = FALSE]
  row.names(stages) <- NULL
  # Max concurrency: +1 at each launch, -1 at each done, in time order.
  ev <- df[df$event %in% c("launch", "done"), c("time", "event")]
  ev <- ev[order(ev$time), , drop = FALSE]
  delta <- ifelse(ev$event == "launch", 1L, -1L)
  max_conc <- if (nrow(ev)) max(cumsum(delta)) else 0L

  # timings of the last run
  last <- df[df$run == max(df$run), , drop = FALSE] # from its run_start
  t0 <- if (nrow(last)) min(last$time) else NA_real_
  t_drain <- last$time[last$event == "drain_end"]
  t_host <- last$time[last$event == "host_end"]
  drain_s <- if (length(t_drain)) round(max(t_drain) - t0, 3) else NA_real_
  host_tail_s <- if (length(t_drain) && length(t_host)) {
    round(max(t_host) - max(t_drain), 3)
  } else {
    NA_real_
  }

  # Per pool: tasks and busy seconds over every run, and the last run's
  # utilisation, its busy seconds over (daemons x the run's span, start
  # to host end), from the pool rows that give each run's pool widths.
  # The busier pool set the pace (a read-bound write keeps its readers
  # busy and its writer idle).
  span_s <- sum(c(drain_s, host_tail_s), na.rm = TRUE)
  widths <- last[last$event == "pool", , drop = FALSE]
  pools <- do.call(
    rbind,
    c(
      list(data.frame(
        pool = character(0),
        n = integer(0),
        busy_s = numeric(0),
        run_p50 = numeric(0),
        daemons = numeric(0),
        util_last = numeric(0)
      )),
      lapply(split(tasks, tasks$pool), function(s) {
        w <- suppressWarnings(as.numeric(widths$mb[widths$key == s$pool[[1L]]]))
        w <- if (length(w)) w[[length(w)]] else NA_real_
        busy_last <- sum(s$run_s[s$run == max(df$run)], na.rm = TRUE)
        data.frame(
          pool = s$pool[[1L]],
          n = nrow(s),
          busy_s = round(sum(s$run_s, na.rm = TRUE), 3),
          run_p50 = q(s$run_s, 0.5),
          daemons = w,
          util_last = if (is.finite(w) && w > 0 && span_s > 0) {
            round(busy_last / (w * span_s), 3)
          } else {
            NA_real_
          }
        )
      })
    )
  )
  row.names(pools) <- NULL

  model <- df[df$event == "model", ]
  rss <- df[df$event == "rss", ]
  peak_model_mb <- if (nrow(model)) {
    max(
      suppressWarnings(as.numeric(model$mb)) +
        suppressWarnings(as.numeric(model$store_mb)),
      na.rm = TRUE
    )
  } else {
    NA_real_
  }
  peak_rss_mb <- if (nrow(rss)) {
    by_t <- vapply(
      split(suppressWarnings(as.numeric(rss$mb)), rss$time),
      sum,
      numeric(1),
      na.rm = TRUE
    )
    max(by_t)
  } else {
    NA_real_
  }
  # the fleet peak by daemon role (rss rows carry it in `pool`)
  rss_r <- rss[!is.na(rss$pool) & nzchar(rss$pool), , drop = FALSE]
  peak_rss_by_role <- vapply(
    split(rss_r, rss_r$pool),
    function(r) {
      max(vapply(
        split(suppressWarnings(as.numeric(r$mb)), r$time),
        sum,
        numeric(1),
        na.rm = TRUE
      ))
    },
    numeric(1)
  )
  col_max <- function(ev, col = "mb", f = max) {
    v <- suppressWarnings(as.numeric(df[[col]][df$event == ev]))
    v <- v[is.finite(v)]
    if (length(v)) f(v) else NA_real_
  }
  peak_host_mb <- col_max("host")
  peak_cgroup_mb <- col_max("cgroup")
  cgroup_limit_mb <- col_max("cgroup", "store_mb", min)
  peak_cache_mb <- col_max("cache")
  peak_shm_mb <- col_max("shm")
  min_comp_budget_mb <- col_max("budget", "mb", min)

  cli::cli_h1("garry task report: {path}")
  cli::cli_inform(c(
    "*" = paste0(
      "events: ",
      paste(names(events), as.integer(events), sep = "=", collapse = ", ")
    ),
    "*" = "{n_runs} run{?s}; {nrow(tasks)} launch/done pairs, max concurrency {max_conc}",
    "*" = paste0("last run: drain ", drain_s, " s; host tail ", host_tail_s, " s"),
    "*" = if (nrow(pools)) {
      paste0(
        "busy per pool, all runs: ",
        paste0(
          pools$pool,
          " ",
          pools$busy_s,
          " s (n=",
          pools$n,
          ")",
          collapse = ", "
        )
      )
    },
    "*" = if (any(is.finite(pools$util_last))) {
      u <- pools[is.finite(pools$util_last), , drop = FALSE]
      paste0(
        "last run, share of each pool's time busy: ",
        paste0(
          u$pool,
          " ",
          round(100 * u$util_last),
          "% of ",
          u$daemons,
          " daemon",
          ifelse(u$daemons == 1, "", "s"),
          collapse = ", "
        )
      )
    },
    "*" = paste0(
      "peak modelled ",
      round(peak_model_mb),
      " MB; peak fleet ",
      "anon RSS ",
      round(peak_rss_mb),
      " MB",
      if (length(peak_rss_by_role)) {
        paste0(
          " (",
          paste(
            names(peak_rss_by_role),
            round(peak_rss_by_role),
            sep = " ",
            collapse = ", "
          ),
          ")"
        )
      }
    ),
    "*" = if (any(is.finite(c(peak_host_mb, peak_cgroup_mb, peak_shm_mb)))) {
      paste0(
        "peak host anon ",
        round(peak_host_mb),
        " MB; peak cgroup ",
        round(peak_cgroup_mb),
        " of ",
        round(cgroup_limit_mb),
        " MB",
        if (is.finite(peak_cache_mb)) {
          paste0(" (clean page cache up to ", round(peak_cache_mb), " MB)")
        },
        "; peak /dev/shm ",
        round(peak_shm_mb),
        " MB; tightest compute budget ",
        round(min_comp_budget_mb),
        " MB"
      )
    }
  ))
  if (nrow(stages)) {
    cli::cli_h2("per stage (seconds)")
    for (i in seq_len(nrow(stages))) {
      s <- stages[i, ]
      cli::cli_inform(paste0(
        "  ",
        format(s$stage, width = 8),
        " ",
        format(s$pool, width = 5),
        " n=",
        format(s$n, width = 5),
        "  run p50/p95 ",
        s$run_p50,
        "/",
        s$run_p95,
        "  wait p50/p95 ",
        s$wait_p50,
        "/",
        s$wait_p95,
        if (!is.na(s$queue_p50)) paste0("  queue p50 ", s$queue_p50),
        if (!is.na(s$harvest_p50)) paste0("  harvest p50 ", s$harvest_p50)
      ))
    }
  }
  invisible(list(
    events = events,
    tasks = tasks,
    stages = stages,
    pools = pools,
    max_concurrency = max_conc,
    drain_s = drain_s,
    host_tail_s = host_tail_s,
    peak_model_mb = peak_model_mb,
    peak_rss_mb = peak_rss_mb,
    peak_rss_by_role = peak_rss_by_role,
    peak_host_mb = peak_host_mb,
    peak_cgroup_mb = peak_cgroup_mb,
    cgroup_limit_mb = cgroup_limit_mb,
    peak_cache_mb = peak_cache_mb,
    peak_shm_mb = peak_shm_mb,
    min_comp_budget_mb = min_comp_budget_mb
  ))
}
