# The import makes R load pjrt before garry's DLL, whose init checks pjrt's C
# interface (src/adopt.c).
#' @useDynLib garry, .registration = TRUE
#' @importFrom pjrt pjrt_client
NULL

.onLoad <- function(libname, pkgname) {
  # Required for S7 methods registered on base/external generics
  # (arithmetic Ops, print) to dispatch from an installed package.
  S7::S7_on_load()

  # garry's mosaic layer uses GDAL's GTI (GDAL Tile Index) driver, added in
  # GDAL 3.9. Warn loudly on an older GDAL: lazy_dataset() will
  # fail to open "GTI:" sources otherwise. Fires on any load (incl. `::` use).
  if (gdal_version_num() < 3090000L) {
    cli::cli_inform(c(
      "x" = "garry needs GDAL >= 3.9 for the GTI mosaic driver behind {.fn lazy_dataset}.",
      "i" = "Found {gdal_version_str()}; those readers will fail."
    ))
  }
}

.onUnload <- function(libpath) {
  S7::S7_on_unload()
}

.onAttach <- function(libname, pkgname) {
  msg <- gdal_version_str()
  # cli styling, but through packageStartupMessage so suppressPackageStartupMessages() works.
  packageStartupMessage(cli::format_inline("{.pkg garry}: {msg}"))
}

# `method(print, Cls) <- f` binds `print` in garry's namespace; for a
# generic of another package S7 binds a placeholder, removed here at build.
# Top level and last in Collate, after every method registration.
S7::S7_on_build()
