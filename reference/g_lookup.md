# Look each value up in a table, elementwise.

`x` holds codes: `lo` is the code of `table[[1L]]`, `lo + 1` of
`table[[2L]]`, and so on. The result is `table`'s value at each code, at
`dtype`. A code with no entry (nodata, or one outside the table) gives
`default`, since a compiled kernel cannot raise an error.

## Usage

``` r
g_lookup(x, table, lo = 1L, dtype = "f32", default = NaN)
```

## Arguments

- x:

  Traced array or plain numeric of codes.

- table:

  Numeric vector, one value per code from `lo`.

- lo:

  The code of `table[[1L]]`.

- dtype:

  Output dtype.

- default:

  Value where a code has no entry: `NaN` (nodata), which an integer
  `dtype` cannot hold, so name a value for one.

## Value

Array shaped like `x`.

## Details

The table is any function of an integer-coded band, tabulated: a
calibration curve over the stored codes of a scaled Int16 band, a class
remap, a nonlinear decode. A fractional code is truncated toward zero,
as
[`g_cast()`](https://belian-earth.github.io/garry/reference/g_cast.md)
to an integer does.
