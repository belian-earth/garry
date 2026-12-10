# Daemon task body: rewrite a streamed file as a COG, in place.

One `gdal_translate` to the COG driver into a sibling temporary, its
completeness checked, then moved over `path`. The read pool runs one per
file of a distributed `write_tif(cog = TRUE)`; the host runs it itself
otherwise.

## Usage

``` r
.daemon_cog_finalise(path, cl)
```

## Arguments

- path:

  The streamed GeoTIFF.

- cl:

  `gdal_translate` arguments.

## Value

What failed (GDAL's reports, the first nearest the cause), or an empty
character vector.

## Details

Internal; daemons reach it through `asNamespace("garry")`.
