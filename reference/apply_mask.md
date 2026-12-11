# Mask a dataset from a QA band.

Derive a bad-pixel mask from a named QA band, optionally clean it with
binary morphology, set bad pixels to NaN (nodata) on every value band,
and drop the QA band. The mask is a shared subgraph computed once per
slice and reused across all value bands.

## Usage

``` r
apply_mask(x, from = NULL, where, open = 0L, dilate = 0L, join = "exact")
```

## Arguments

- x:

  A `LazyDataset`.

- from:

  QA band to derive the mask from; defaults to the dataset's
  `mask_asset`.

- where:

  The removal predicate (mask where TRUE). One of:

  - a numeric vector -\> value membership (bad if the pixel value is in
    the set), for categorical QA such as Sentinel-2 SCL, e.g.
    `c(0, 1, 2, 3, 8, 9, 10, 11)`;

  - [`qa_bits()`](https://belian-earth.github.io/garry/reference/qa_bits.md)
    -\> a bitmask test (bad if any listed bit is set), for packed flags
    such as HLS Fmask / Landsat QA_PIXEL, e.g. `qa_bits(0:3)`;

  - a function `\(f) ...` -\> a predicate returning a 0/1 (or logical)
    mask, written in the `g_*` vocabulary. A value above 0.5 counts as
    set, in `open`/`dilate` as at the end; NaN reads as clear.

- open:

  Opening radius (despeckle): erosion then dilation at this radius,
  removing flagged patches too small to hold a disk of that radius. `0`
  skips it.

- dilate:

  Dilation radius (buffer): grows the surviving bad regions outward, a
  safety margin around clouds. `0` skips it. Applied after `open`.

- join:

  How value and mask slices pair when both carry slice names that do not
  fully align: `"exact"` (default) aborts; `"inner"` pairs on the shared
  slice names and reports what dropped.

## Value

A `LazyDataset` with masked value bands.

## Examples

``` r
f <- system.file("extdata", "garry-example.tif", package = "garry")
ds <- lazy_dataset(f)
# QA values 2 and 8 flag bad pixels
masked <- apply_mask(ds, from = "qa", where = c(2, 8))
sum(is.nan(collect(masked$red)))
#> Error in confirm_plugin_install(platform, url, dir): The "cpu" PJRT plugin needs to be downloaded for pjrt to work.
#> ℹ Automatic downloads are not performed in non-interactive sessions.
#> ℹ Set `PJRT_INSTALL` to "1" to allow the download, or set
#>   `PJRT_PLUGIN_PATH_CPU` to a local plugin file.
```
