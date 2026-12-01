# Under covr, daemons must load the plain garry, not the one covr
# instrumented: .covr_daemon_libs() finds covr's library by the hooks covr
# writes into garry's load script, whatever covr's version calls in them.

# A library holding a garry whose load script is `lines`.
.covr_lib <- function(root, name, lines) {
  dir <- file.path(root, name, "garry", "R")
  dir.create(dir, recursive = TRUE)
  writeLines(lines, file.path(dir, "garry"))
  file.path(root, name)
}

.loader <- c(
  "local({",
  "    info <- loadingNamespaceInfo()",
  "    pkg <- info$pkgname",
  "    ns <- .getNamespace(as.name(pkg))",
  "})"
)

test_that("covr's instrumented garry is told apart from a plain one", {
  root <- withr::local_tempdir()
  plain <- .covr_lib(root, "plain", .loader)
  # as covr 3.6 writes its hooks
  v3 <- .covr_lib(root, "v3", c(
    .loader,
    "setHook(packageEvent(pkg, \"onLoad\"), function(...) covr:::trace_environment(ns))",
    "reg.finalizer(ns, function(...) { covr:::save_trace(\"/tmp/lib\") }, onexit = TRUE)"
  ))
  # as covr 4 writes them: no save_trace
  v4 <- .covr_lib(root, "v4", c(
    .loader,
    paste0(
      "setHook(packageEvent(pkg, \"onLoad\"), structure(function(...) ",
      "covr:::register_trace(ns, covr:::trace_dir_setting(\"/tmp/lib\")), ",
      "covr_hook = TRUE))"
    )
  ))
  expect_false(garry:::.covr_instrumented(plain))
  expect_true(garry:::.covr_instrumented(v3))
  expect_true(garry:::.covr_instrumented(v4))
  expect_false(garry:::.covr_instrumented(file.path(root, "none")))
})

test_that("under covr, daemons get a library path without covr's library", {
  root <- withr::local_tempdir()
  plain <- .covr_lib(root, "plain", .loader)
  v4 <- .covr_lib(root, "v4", c(
    .loader,
    "setHook(packageEvent(pkg, \"onLoad\"), structure(function(...) covr:::register_trace(ns, NULL), covr_hook = TRUE))"
  ))
  withr::local_envvar(R_COVR = "true", R_LIBS = "kept")
  withr::local_libpaths(c(v4, plain), action = "prefix")
  restore <- garry:::.covr_daemon_libs()
  expect_type(restore, "closure")
  libs <- strsplit(Sys.getenv("R_LIBS"), .Platform$path.sep, fixed = TRUE)[[1L]]
  expect_false(normalizePath(v4) %in% normalizePath(libs))
  expect_true(normalizePath(plain) %in% normalizePath(libs))
  restore()
  expect_identical(Sys.getenv("R_LIBS"), "kept")
  # outside covr nothing changes
  withr::local_envvar(R_COVR = "")
  expect_null(garry:::.covr_daemon_libs())
})
