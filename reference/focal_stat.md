# Moving-window statistic.

The median, mean, sum, minimum, maximum or count of valid cells in a
rectangular window centred on each pixel.

## Usage

``` r
focal_stat(
  x,
  stat = c("median", "mean", "sum", "min", "max", "count"),
  window = 3L,
  nan_rm = TRUE,
  bands = NULL
)
```

## Arguments

- x:

  A `LazyRaster`, or a `LazyDataset`, whose value bands are each
  filtered slice by slice.

- stat:

  The statistic.

- window:

  Window size in pixels, `c(rows, cols)`, or one number for a square.
  Each must be odd.

- nan_rm:

  Skip NaN (nodata)?

- bands:

  `LazyDataset` only: bands to apply to (default: all value bands).

## Value

A `LazyRaster` on the same grid as `x` (a float for an integer `x`, as
in
[`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md)),
or a `LazyDataset` when given one.

## Details

Cells beyond the raster edge are NaN (nodata), as in
[`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md),
so with `nan_rm = TRUE` the window is cut off at the edge, and with
`nan_rm = FALSE` every window that crosses the edge gives NaN.

With `nan_rm = TRUE`, a window with no valid cell gives what
[`reduce_over()`](https://belian-earth.github.io/garry/reference/reduce_over.md)
gives: 0 for the sum and NaN for the median, mean, minimum and maximum.
The count is of valid cells whatever `nan_rm` is.

A median sorts every window, and takes at most 81 cells (9 x 9, or a
column of 81).

## See also

[`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md)
for any other window function.

## Examples

``` r
f <- system.file("extdata", "garry-example.tif", package = "garry")
red <- lazy_source(f, band = 1L)
collect(focal_stat(red, "median", window = 3L))[1:3, 1:3]
#> Error in confirm_plugin_install(platform, url, dir): The "cpu" PJRT plugin needs to be downloaded for pjrt to work.
#> ℹ Automatic downloads are not performed in non-interactive sessions.
#> ℹ Set `PJRT_INSTALL` to "1" to allow the download, or set
#>   `PJRT_PLUGIN_PATH_CPU` to a local plugin file.
# a running median down each column, 5 rows tall
collect(focal_stat(red, "median", window = c(5L, 1L)))[1:3, 1:3]
#> Error in confirm_plugin_install(platform, url, dir): The "cpu" PJRT plugin needs to be downloaded for pjrt to work.
#> ℹ Automatic downloads are not performed in non-interactive sessions.
#> ℹ Set `PJRT_INSTALL` to "1" to allow the download, or set
#>   `PJRT_PLUGIN_PATH_CPU` to a local plugin file.
```
