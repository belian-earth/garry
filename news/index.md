# Changelog

## garry 0.2.0

### Breaking changes

- garry needs anvl 0.6.0, stablehlo 0.6.0, S7 1.0.0 and belian-earth’s
  pjrt build 0.8.0.9101, which is pjrt’s development version with the C
  interface proposed in r-xla/pjrt#329 and `pjrt_buffer_delete()` from
  \#326. garry adopts its reads through that interface, in its own C
  code, on any device; it links to pjrt for the interface’s header. anvl
  0.6.0 needs pjrt 0.7.0, so the 0.6.0.9100 build could no longer be
  installed beside it and the dependency solve failed. stablehlo 0.6.0
  prints f32 constants exactly: a constant that did not round-trip from
  its R double used to land one f32 away, which moved an interpolated
  lookup by one step in 0.006 to 0.3 % of Int16 cells. garry’s test
  suite passes unchanged on this stack.
- [`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  with `scale` quantizes in double precision, so each value is stored as
  its nearest digital number. In single precision 0.021 % of reflectance
  values at `scale = 1e-4` were stored 1 from it, on CPU and CUDA alike;
  those move by 1. The quantize pass takes as long on CPU; on a laptop
  GPU, whose double precision is slow, 3 ms per 4 million cells against
  0.2.
- [`geomedian()`](https://belian-earth.github.io/garry/reference/geomedian.md),
  [`medoid()`](https://belian-earth.github.io/garry/reference/medoid.md)
  and custom reducers declaring `f32` over a band stack of time stacks
  take the direct route, so warped cells move. On small HLS a warped
  geomedian moved by a median of 0.22 DN, p99 12 DN and at most 1,277
  DN, with the same NaN cells. Aligned reads move by rounding only.
- A warp of one file takes GDAL’s default tolerance, 0.125 source
  pixels, in place of the exact transformer, so its cells move and it
  runs about five times faster. A Landsat band warped from UTM to LAEA
  took 1.1 s against 5.7 s, with 68 % of cells moving, p99 17 DN and at
  most 228; a class map read by nearest neighbour took 0.5 s against 5.1
  s, with 0.1 % of cells changing class. Cells still do not depend on
  chunks: a warped VRT reads by fixed blocks.
- `garry.warp_tolerance` replaces `garry.warp_exact`, which is now an
  unknown option and aborts. It is the warper’s error tolerance in
  source pixels (gdalwarp’s `-et`), GDAL’s 0.125 by default, for files
  and windows alike; the `GARRY_WARP_TOLERANCE` environment variable
  sets it too, under the option. STAC bands keep GDAL’s default whatever
  it says. 0 is the exact transformer `garry.warp_exact = TRUE` gave. A
  smaller tolerance gives cells nearer the exact ones and takes longer,
  most on targets that bend rows far, such as a polar grid. On a
  synthetic 64-band mosaic of 10 m tiles across a UTM zone edge, 0.001
  moved 0.03 % of cells from exact against 0.46 %, in about the
  default’s time; 0 took about four times as long.
- A `garry.*` option with no such name aborts with a
  `garry_option_error`, at run start and at
  [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md),
  so a typo or a retired name no longer means the default.
- Arithmetic on an unsigned raster declares the dtype it computes in:
  `u8` as `i16`, `u16` as `i32`, `u32` as `i64`, `u64` as `f64`. A Byte
  cell of 200 `* 2L` collected 400 under a `u8` declaration and wrote
  255, and `-1` wrote 0. It now declares `i16` and writes 400, so a Byte
  raster plus one writes Int16 unless asked otherwise. This covers `+`,
  `-`, `*`, `%%`, unary minus, and a
  [`lazy_map()`](https://belian-earth.github.io/garry/reference/lazy_map.md),
  [`scan_over()`](https://belian-earth.github.io/garry/reference/scan_over.md)
  or custom
  [`reduce_over()`](https://belian-earth.github.io/garry/reference/reduce_over.md)
  that declares no `dtype`. To narrow, say so: `write_tif(dtype = "u8")`
  and `lazy_map(dtype = "u8")` both saturate at the dtype’s ends.
- A window over another kernel finds nodata past the raster, whatever
  that kernel made of those cells, so a chain gives one answer inside a
  stage and across a boundary.
  [`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md),
  [`focal_kernel()`](https://belian-earth.github.io/garry/reference/focal_kernel.md)
  and
  [`lazy_patch()`](https://belian-earth.github.io/garry/reference/lazy_patch.md)
  read real-looking values there before, wherever a NaN-ignoring window,
  a NaN-filling map, an integer cast or a `count` reduction left them:
  two windows in one stage gave no NaN cells on a fixture where the same
  two across a materialised file gave 220. Only cells whose windows
  reach past the raster change. A window over a map that names a float
  dtype over integers now reads NaN there, not 0, in
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  and
  [`lazy_value_and_grad()`](https://belian-earth.github.io/garry/reference/lazy_value_and_grad.md)
  alike.
- `apply_mask(open = , dilate = )` reads a mask as
  [`apply_mask()`](https://belian-earth.github.io/garry/reference/apply_mask.md)
  does, set where it is above 0.5. On integer QA a `where` holding 0 no
  longer flags the ring past the raster on the scheduler. A NaN that a
  `where` function returns reads clear at its own cell: it spread across
  the window and unmasked flagged cells around it, however far from the
  raster’s edge. A `where` function returning fractions now thresholds
  in the morphology as well as at the end.
- `lazy_source(band = )` takes one band number, as documented. A vector
  passed the check and failed at the read with an opaque error;
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  reads several bands of a file.
- These options are gone, and setting one now aborts:
  `garry.compute_inflight`, `garry.compute_ram_fraction`,
  `garry.cost_comp_efficiency`, `garry.cost_gflops_core`,
  `garry.cost_shm_bw_mbs`, `garry.cost_xla_client_mb`,
  `garry.fuse_flops_max`, `garry.fuse_reader_mb`, `garry.fuse_tile_mb`,
  `garry.gd_compute_budget`, `garry.gd_parallel`, `garry.jit_warmup`,
  `garry.scan_strip_px`, `garry.shm_headroom_mb`, `garry.warp_dedup` and
  `garry.window_margin`. Their defaults hold, the figures as named
  constants, and
  [`garry_options()`](https://belian-earth.github.io/garry/reference/garry_options.md)
  has no calibration tier. `garry.ram_budget_mb` now also sets a fused
  kernel’s tile budget, and `garry.exec_ram_fraction` also caps the
  fetch-ordered pipeline.
- [`stac_sign_mpc()`](https://belian-earth.github.io/garry/reference/stac_sign_mpc.md)
  loses `subscription_key`: the key comes from `MPC_TOKEN`, which the
  re-sign of a long run read anyway, so a key passed by argument went
  missing on re-sign.
- `garry.handle_cache_max`, `garry.zarr_handle_mb` and
  `garry.daemon_gc_mb` are gone. No broadcast carried the first two to
  the daemons and the third reached them on one route only, so a host
  setting did nothing where it mattered. `read_handles` still sets the
  read pool’s handle depth.
- `garry.exec_stats` and the `garry_exec_stats` attribute it set are
  gone.
- `garry.read_fail` is gone, with its `"nodata"` holes: nothing used it,
  and on a daemon its warning went nowhere, so a run finished with holes
  and no trace. A failed read or fetch always aborts, as a
  `garry_read_error` on the host and inside the `garry_task_error` of a
  daemon task, naming the file and GDAL’s cause. A signed URL’s query
  string stays out of the message.
- These arguments are gone: `focal_map(boundary)`,
  `focal_kernel(boundary)` and the `FocalNode` property of that name,
  `coarsen(fun)`, `fill_gaps(over)`, `apply_mask(drop)`,
  `lazy_dataset(lon, sort_field)`, `grid_from_bbox(ellps, dtype)`,
  `grid_from_src(ellps, dtype)`, `grid_equal(tol)`, `grid_diff(tol)`,
  `stac_query(limit)`, `stage_raw_cube(slab_rows)`, `geomedian(eps)`,
  `medoid(eps)`, `kalman_llt(kappa)`, `g_scan(length)`,
  `garry_explain_placement(mode)` and `garry_daemons(...)`. Each behaves
  as its default did. Positional calls shift: `bands` is now
  [`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md)’s
  fourth argument, and in
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  `nodata` follows `granularity`, then `resampling`.
  [`g_scan()`](https://belian-earth.github.io/garry/reference/g_scan.md)
  requires `xs`. `.g_has_raw_upload()` is no longer exported.
- `lazy_map(dtype = )` holds inside a stage as it does across one, so a
  map’s consumers read the cast value wherever the planner splits them.
  A kernel that narrowed to an integer dtype and fed a map in its own
  stage saw the uncast float before; those values change.
- Invalid arguments abort where they are given.
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  refuses `bands` that are not whole positions, each once, and on files
  it refuses `granularity` and more than one `mask_asset`.
  [`lazy_source()`](https://belian-earth.github.io/garry/reference/lazy_source.md)
  refuses a `band` that is not a whole number from 1, and
  [`stac_time_slices()`](https://belian-earth.github.io/garry/reference/stac_time_slices.md)
  refuses `lon` without `"solar_day"`. `reduce_over(nan_rm = )` must be
  `TRUE` or `FALSE`; `shrink_footprint(radius = )`,
  `apply_mask(open = , dilate = )` and `garry.gd_strips` must be whole
  numbers; a write’s `band_names` must match its bands.
- [`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  takes `cog` as `TRUE` or `FALSE` alone, and refuses
  `overview_resampling` without `cog = TRUE`.
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  takes `distributed` as `TRUE` or `FALSE` alone.

### New features

- [`focal_stat()`](https://belian-earth.github.io/garry/reference/focal_stat.md)
  gives the median, mean, sum, minimum, maximum or count of valid cells
  in a moving window of `c(rows, cols)` pixels. The window may be a
  rectangle, such as a running median down each column, and is cut off
  at the raster edge when `nan_rm = TRUE`. A median takes at most 81
  cells (9 x 9): it is a sorting network that XLA compiles into one
  vectorised pass up to that size.

- `focal_map(offsets = )` names the shifts `fn` receives, as (dy, dx)
  rows, for a window smaller than the full square. A column 21 rows tall
  builds 21 shifts instead of 441.

- [`g_lookup()`](https://belian-earth.github.io/garry/reference/g_lookup.md)
  reads a table by code inside a kernel: `g_lookup(x, table, lo)` gives
  `table`’s value at each code of `x`, `lo` being the code of its first
  entry. Any function of an integer-coded band becomes one gather: a
  calibration curve over the stored codes of a scaled Int16 band, a
  class remap, a nonlinear decode. Until now a curve of 512 knots was
  written as 511 clamp terms. Nodata and a code outside the table give
  `default` (`NaN`), since a compiled kernel cannot raise an error. At
  `dtype = "f64"` the result is the table’s own doubles.

- [`plan_reads()`](https://belian-earth.github.io/garry/reference/plan_reads.md)
  lists where a plan reads its sources, without reading a pixel: each
  read window of each read stage, the source pixels behind it (the box
  of its footprint, padded for the kernel, for a warp) and the source
  tiles it touches. `tiles = TRUE` gives one row per tile with its byte
  offset and length in the file, from its TIFF metadata, ready to join
  to a table of byte references. For ten days of MUR SST warped onto a
  polar grid it gives the windows that were rebuilt by hand from
  [`chunk_iter()`](https://belian-earth.github.io/garry/reference/chunk_iter.md)
  and `transform_bounds()`, 70 tiles and about 2 MB a day. A classic VRT
  of one file a band resolves to its files; reads of several files, GTI
  mosaics, Zarr arrays and coarsened warps list their windows with no
  source window. A read onto a coarse grid lists the overview it reads,
  the level gdalwarp picked for a warp or the one RasterIO takes for a
  decimating read, with that overview’s pixels and tiles.

- `coarsen(x, factor)` maps a read onto the grid `factor` times coarser
  by block means of its valid values. Its read assembles each window’s
  finer cells from the sources as their nearest-neighbour read does
  (direct window reads of the sources on those cells’ pixels, a warp of
  each other source alone, later sources winning where they hold data),
  decodes them if the dataset decodes, and averages each block in one
  pass.
  `stack_bands(coarsen(lazy_dataset(tiles, grid10, resampling = "near", decode = dequantize_aef), 3L))`
  builds a 30 m embedding cube straight from the tiles, identical to
  writing the 10 m codes and then averaging their decoded values: an AEF
  box-year (four south-up tiles, 64 bands, 4488 x 5727 codes) in 8.5 s
  instead of 14 s through the codes (about 36 s before this release), an
  OlmoEarth window (128 bands, through a false-origin shift) in 6.8 s
  instead of 9.7 s. Cells warped from a reprojected source match the 10
  m read’s to the warper’s tolerance (`garry.warp_tolerance`).

- `lazy_dataset(decode = )` takes several sources and Zarr arrays, one
  lookup-table VRT each.

- `lazy_dataset(decode = )` decodes a file’s 8-bit codes before any
  resampling: each code goes through a table made by evaluating the
  decode (for example
  [`dequantize_aef()`](https://belian-earth.github.io/garry/reference/dequantize_aef.md))
  on every code, the nodata code becoming NaN, and
  `resampling = "average"` then takes the mean of the valid decoded
  values. This replaces the lookup-table VRT a caller built to average
  decoded embeddings. Every read takes the codes at full resolution,
  never an overview’s resampled codes. Aligned reads, south-up files
  included, decode the codes themselves: a 30 m cube of a 64-band AEF
  box-year (codes 4488 x 5727 px) wrote in 4.0 s instead of 19 s through
  the lookup-table VRT, and a 128-band OlmoEarth one in 2.4 s instead of
  12.6 s. The two agree to f32 rounding: 0.6% of OlmoEarth cells differ,
  by at most 6e-8 (GDAL averages in an order garry does not reproduce).
  A `mask_asset` band is read as stored, and bands must share one nodata
  code.

- [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  reads N-D arrays such as a `(time, band, y, x)` Zarr array
  (`ZARR:"<store>":/<array>`) as dataset bands by time slice, using the
  dimension tags GDAL puts on each band; `bands` indexes the band
  dimension. A bare `ZARR:"https://..."` store is read over `/vsicurl/`.

- [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  over several Zarr arrays (one per UTM zone, as OlmoEarth stores them)
  mosaics them onto the target grid: each window warps every zone and
  every band of a slice in one pass, the later source winning where
  zones overlap. The arrays must agree on their bands and dimension
  coordinates.

- [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  reads a Zarr store from its root: given the store (a `.zarr` path or
  URL, or `ZARR:"<root>"`) and a grid, it reads the store’s arrays whose
  extents overlap the grid, as it reads a list of them, and says which.
  The store must carry consolidated metadata. From a Zarr v3 store’s,
  garry lists the arrays and takes each one’s CRS and extent from the
  zarr-conventions `proj:` and `spatial:` attributes where GDAL 3.13
  reads them, on the array or its parent group: the extent is an affine,
  north-up `spatial:transform` over the array’s own shape, as GDAL
  ignores `spatial:shape`. GDAL places arrays by these attributes from
  3.13 on; with older GDAL a declared array fails the placement check
  below, which names the GDAL version. An array whose declared extent
  misses the grid is not opened. GDAL lists a Zarr v2 store’s arrays
  from its `.zmetadata`, and places the arrays that declare nothing. A
  store without consolidated metadata reads as any other source, as
  before. GDAL must place each array read where the store declares it,
  or the call aborts; so does a declared CRS that PROJ cannot resolve,
  and so do `spatial:dimensions` that an array lacks, on which GDAL 3.13
  crashes. Arrays in the grid’s CRS go last, so their own pixels win
  where they hold data; the others keep the order of their paths.
  `array` names the array to read in each group when the arrays carry
  more than one name. In a vector of sources, a store of one array reads
  as that array, as before, and a store of several aborts with a classed
  error: give it alone.

- Building the Jasper dataset of the OlmoEarth vignette from the store
  took 18 requests to source.coop against 8 for zone 11’s array named by
  hand, and 13 to 18 s against 7 to 12 s at about 0.75 s a request;
  Greenwich took 14 requests and 12 to 20 s against 12 requests and 9 to
  11 s, over two sets of runs. A remote store’s listing is kept for the
  session, and a second build made no request. garry opens an array
  through its group, as OlmoEarth’s are read, when the declarations are
  the array’s own or the group’s zarr.json consolidates it; otherwise
  through the store’s root, the only way GDAL 3.13 takes up a group’s
  declarations when only the root consolidates, as zarr-python writes by
  default. From the root, GDAL looks for the coordinate arrays of every
  array in the store, and every process that opens the array, each read
  daemon included, pays that again: on a local server, opening one array
  of a test store of 60, each with a `band` dimension, took 188 requests
  and 7 s, against 11 requests and 0.2 s through its group.

- [`band_sel()`](https://belian-earth.github.io/garry/reference/band_sel.md),
  [`time_sel()`](https://belian-earth.github.io/garry/reference/time_sel.md)
  and per-slice operations work on a stack after it has been collected
  (the planner rewrites collected stacks in place).

- [`time_sel()`](https://belian-earth.github.io/garry/reference/time_sel.md)
  takes a dataset and keeps the matching slices of every band.

- `lazy_dataset(time = )` builds only the selected time slices of an N-D
  source, selected as
  [`time_sel()`](https://belian-earth.github.io/garry/reference/time_sel.md)
  selects them. A 9-year, 128-band OlmoEarth store built 1152 band reads
  (about 2 s) before
  [`time_sel()`](https://belian-earth.github.io/garry/reference/time_sel.md)
  kept 128; with `time = "2024"` it builds those 128 (0.25 s).

- [`dequantize_signed_power()`](https://belian-earth.github.io/garry/reference/dequantize_signed_power.md)
  decodes signed-power Int8 embeddings, and
  [`dequantize_olmoearth()`](https://belian-earth.github.io/garry/reference/dequantize_olmoearth.md)
  decodes the OlmoEarth v1.3 embeddings (the same scheme as
  [`dequantize_aef()`](https://belian-earth.github.io/garry/reference/dequantize_aef.md)).

- [`extract_points()`](https://belian-earth.github.io/garry/reference/extract_points.md)
  reads a materialised `(band, y, x)` cube, one column per band.

- New vignette: OlmoEarth embeddings from Zarr.

### Performance

- A quantized write
  ([`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  with `scale`) hands the writer each chunk of a sink as raw digital
  numbers, which it writes a band at a time in one C pass. A sink a
  compute or reduce stage made came as an R integer array, which the
  single writer sliced and converted in R. On medium HLS the writer’s
  busy time fell from 2.3 to 0.3 s for a 3-band median composite and
  from 4.7 to 1.0 s for a 6-band stack. Three 14-band 4750 x 3876
  rasters, whose writer was the bottleneck, took 36 s against 58 s, with
  the next entry, at a peak of 13 GB against 17 GB. Cells do not change.

- A distributed `write_tif(cog = TRUE)` of several files, a named list
  of sinks or the groups of
  [`group_by_time()`](https://belian-earth.github.io/garry/reference/group_by_time.md),
  runs their COG passes at once on the read pool, which the host ran one
  after another. The pool’s CPU masks lift for the passes, so each
  compresses on every CPU, and return after them. Twelve 3-band 3660 x
  3660 COGs took 9 s against 16 s, three 14-band 4750 x 3876 ones 9 s
  against 13 s and sixteen 1024 x 1024 ones 0.4 s against 1.1 s, the
  same bytes. One file, or a pool of one reader, keeps the host’s pass.

- A map that two or more maps, band stacks or exports of one stage read
  is computed once a chunk. XLA’s CPU compiler fused such a map’s
  arithmetic into every reader and kept the costly operations beneath it
  (gathers, exponentials, divisions) in buffers of their own, which
  every reader then read again. A stage of 14 yearly means of five table
  lookups, each read three ways, held 70 lookups apart. A barrier now
  keeps the map in one buffer, as a stage boundary would without the
  trip through the store: that stage’s kernels ran 3 times faster and
  its write took 28 s against 38 s, with the same cells. A map that a
  reduction reads takes no barrier: XLA fuses it into the reduction’s
  own pass, and a barrier there cost a composite 5 %. Readers of a map
  now round as they would across a stage boundary, where XLA’s fused
  multiply-adds moved some by one unit in the last place.

- A compute task is priced at what its daemon holds: its inputs, two
  copies of its widest member, and every export twice, as the kernel’s
  output and as the copy downloaded for the store, each at the dtype the
  kernel holds it in. The chunking pass and the scheduler now use this
  one figure. The old price counted the inputs and the widest member at
  8 bytes a value and left out the exports, and the scheduler halved it.
  A stage writing three six-band f64 rasters from table lookups was
  priced at 80 MiB a chunk against the 584 MiB it held, and a six-band
  stack median at 356 MiB against 540 MiB. Under a 12 GB limit with
  eight compute daemons, that lookup stage was killed for memory twice
  and now completes. Under 16 GB the run-time RSS correction had cut the
  compute budget to one task; the run now takes 54 s against 60 s. On
  medium HLS under 8 GB, the stack median peaked at 5.7 GB against 7.2
  GB in the same time. A run whose compute budget does not bind admits
  as before.

- A warp of one remote file, or of a local VRT of remote files, fetches
  a window’s source tiles in a few batched reads where its blocks would
  fetch them piecemeal. Each 512 x 128 block of the warped VRT was a
  source read of its own, a round trip for the tiles it was first to
  touch: a day of MUR SST onto a 1000 x 1000 polar grid took 36 requests
  in 7 trips. The window is now warped whole first, in strips, and the
  values dropped, so its tiles sit in the block cache when the blocks
  read, and the cells are the blocks’ as before. It does so where the
  trips saved outweigh the second warp, the tiles fit half the block
  cache and every sampled point of a strip lies on the source. On two
  CPUs, ten days of MUR SST took 15 s on two readers against 38 s, 7 s
  against 14 s on eight, 18 s against 37 s at 500 m, and 43 s against 64
  s as one classic VRT. A Copernicus DEM tile onto UTM took 1.5 s
  against 1.9 s, its nine large tiles now fetched in one batch.

- A mask or band task of the direct route’s pipeline reads its batch or
  strip into C memory that XLA takes, where a read in R’s heap needs a
  full pass to go. On the CPU XLA takes it with no copy and the task
  frees it on exit; on a CUDA device it is copied to the device once and
  goes as soon as that copy lands. Either way no gc is needed, and cells
  do not change. Reads stay in R for a one-band composite on the direct
  route, and on the scheduler.

- The direct route translates a slice that needs no warp: one item on
  the grid’s own pixels goes straight to its plane file, in about 40 %
  of a warp’s time. Aligned medium HLS fell from 23.2 to 19.4 s for a
  median, 18.5 to 15.0 s for NDVI and 49.2 to 40.8 s for a geomedian,
  same cells. A warp of one integer file on its own pixels by bilinear,
  cubic, lanczos, average or mode is a plain read too. `cubicspline` and
  `rms` move cells there, so they keep the warper, and so does a float
  source with a sentinel on the direct route.

- A plan that only reads now grows a single-band file’s chunks to one
  read task: the whole file where it fits `garry.read_target_px`,
  otherwise chunks near that size, ending on source tiles unless the
  read warps. A stack used to be cut as a kernel’s inputs, a window of
  every layer held at once, though no kernel holds them, and chunks
  fetched the source tiles they shared again: 144 warped Sentinel-2
  files took 2.7 times the bytes in `us-west-2`. Multi-band, mosaic,
  Zarr, decoded and coarsened reads keep their planned chunks.

- [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  of a read-only plan copies chunks into the result on four threads
  where R has OpenMP, on huge pages where the kernel grants them, and a
  task log writes its rows without `glue`. 120 layers of 3660 x 3660
  from local files fell from 8.3 to 6.5 s on 16 readers.

- A partial-width read of a raw cube slices its rows in C, in place of
  an R index of 32 B a cell.

- A read-only pool write stays inside the read budget while writes
  queue. Reads used to go on past it whenever none was in flight, up to
  two regions a reader.

- [`geomedian()`](https://belian-earth.github.io/garry/reference/geomedian.md),
  [`medoid()`](https://belian-earth.github.io/garry/reference/medoid.md)
  and any custom reducer declaring `f32` over a band stack of time
  stacks take the direct route. Medium HLS, 55 dates of 3660 x 3660 in
  six bands, ran out of memory at 16 GB and now takes 50 s at an 8.3 GB
  peak. A cube runs in blocks of full-width rows, fetched, masked,
  reduced in strips and freed. `garry.read_budget_mb` bounds a block
  only down to 512 rows, and all of a block’s cubes sit on `/dev/shm`
  together, so one that does not fit stops before its first fetch with a
  `garry_memory_error`. `garry.composite_direct = FALSE` runs such a
  plan on the scheduler. Blocks and strips take their heights from the
  plan and `garry.read_budget_mb` and `garry.ram_budget_mb`, never free
  RAM, so one input gives one set of bytes.

- [`geomedian()`](https://belian-earth.github.io/garry/reference/geomedian.md)
  and
  [`medoid()`](https://belian-earth.github.io/garry/reference/medoid.md)
  solve by a scan over dates, one plane per band, in place of whole-cube
  reductions. That is 14 times faster on one core, holds a quarter of
  the memory, and no cell depends on chunks or strips any more. A real
  tile moved by 0.0024 DN at most. The starting mean now takes whole
  dates only, as the solver does, so a date with one band NaN adds
  nothing to it.

- The direct route’s fetches ran a full
  [`gc()`](https://rdrr.io/r/base/gc.html) each, through
  [`system.time()`](https://rdrr.io/r/base/system.time.html), which cost
  more than the read on a small tile. A fetch now holds its plane
  outside R’s heap and frees it as it writes, so none is needed. Small
  HLS median fell from 7.0 to 5.2 s and medium from 39 to 33 s, its peak
  from 14.4 to 13.5 GB.

- Writing a local file out whole as a GeoTIFF, cells and type as they
  are, goes straight through GDAL. A 1 GB 64-band file took 2.3 s where
  it took 5.1, at a 4 GB peak where it took 7, same cells. The output
  now keeps the file’s own metadata.

- A median over 48 or more dates no longer falls off a cliff, and up to
  81 dates sort by network, where it was 64. The middle value was picked
  with one choice per possible count of valid dates; at some lengths (48
  with a mask, 56 to 62, 64) XLA could not fuse them all, and each one
  left over sorted the dates again. It is now picked on the bits of the
  count. The kernel took 12 ns/px against 500 at 64 dates, with 1.1 GB
  less memory for a one-megapixel chunk. On a laptop, a masked composite
  of a local 3072 x 3072 stack took 6.6 s against 12.9 at 48 dates, 8.8
  against 15.5 at 64 and 12.5 against 31.0 at 80, with the same cells.

- A median over up to 64 dates sorts by network, where it took `top_k`
  past 32: 55 dates cost a third of the time per pixel, for about 1 s
  more compile. Direct-route strips all take one height, so a run
  compiles one kernel where it compiled two, which pays for that. Medium
  HLS median fell from 33 to 23 s cold and 30 to 21 s warm, and small
  from 3.8 to 3.0 s warm, same cells.

- A median network counts valid dates by adding planes. A reduce there
  drew in XLA’s YNN fusion, so
  [`hampel_smooth()`](https://belian-earth.github.io/garry/reference/hampel_smooth.md)
  over the medium annual stack took 4.5 s and now takes 2.3, same cells.

- A run starts with a full collection on its daemons only if enough has
  passed through them to pay for one, and the host’s own after dropping
  store regions likewise. Together these were half of a small run’s
  floor: a focal task on a small tile fell from 0.8 to 0.5 s warm.

- A masked composite stays inside its RAM budget. Medium HLS median and
  NDVI, 55 dates of 3660 x 3660 under 16 GB, ran out of memory on every
  run and now finish, same cells, about 2 GB under the cap. Three things
  were outside the budget. The warm-up compiled each kernel by running
  it on a dummy strip, on every compute daemon at once, and now compiles
  without running. The mask took the whole QA cube in one task, and now
  takes a batch of slices to a daemon. Read cubes sat on `/dev/shm` to
  the end of the run, and now go as their strips land, with later bands
  waiting for room and strips shrinking when the budget is short. With
  budget to spare a run opens every band and cuts a strip per daemon as
  before. Small data gains too: the same median took 7.0 s against 9.0
  s.

- A stack of remote files warped to another grid no longer stops at the
  host to open them.
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  opened each file twice, one at a time, and built its warped VRT twice.
  Now a file takes the VRT of the first file of its product, with the
  source renamed, and is not opened until a daemon reads it. 141 files
  through 20 daemons at 15 ms went from 15.9 s to 4.5 s, same sums.
  Files sharing a grid, stored type, row order, band, nodata, scale and
  offset count as one product. Only a file
  [`lazy_source()`](https://belian-earth.github.io/garry/reference/lazy_source.md)
  or
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  has opened can show those, so a
  [`lazy_source()`](https://belian-earth.github.io/garry/reference/lazy_source.md)
  given its `grid` builds a VRT of its own. An alpha band is not
  counted, so give a file that has one its `grid`.

- Compute kernels reach daemons as StableHLO programs: the host traces
  each kernel once per input shape, a daemon compiles the text, and no R
  closure crosses a process. Compute stages on one chunk fold into one
  program where the task overhead saved beats the compile. A fixture of
  hutan’s SI tail, 3,225 tasks, went from 34.6 s cold and 44.7 s warm,
  peaking at 7,117 MB, to 18.1 s and 11.9 s at 5,360 MB, with every
  output hash matching. The composite and reduce routes send programs to
  their daemons too, so a kernel there that cannot be traced fails on
  the host at run start. The GPU device keeps closures, and so do the
  kernels the host runs itself, which cross nothing.
  `garry.kernel_wire = "closure"`, on these routes too, and
  `garry.stage_merge = "guarded"` are the switches back. A kernel that
  meets inputs its plan did not list fails with a
  `garry_no_program_error`.

- A program set holds each constant once, as raw bytes, and a daemon
  keeps one device buffer per constant and drops its R copy. Warm-up
  compiles a kernel’s modal shape only; other shapes compile where a
  task first meets them. A stage’s signature is computed once a run.

- One `fn` over a dataset’s bands or groups traces once. A GTI sidecar
  is read once until it changes.

- Every kernel goes through one cache at one cap, on the daemons and on
  the host. The host kernels of the composite and reduce routes now
  reuse their compile from run to run, as the single-process route’s do,
  and a band kernel’s key no longer changes with a function’s source
  reference or byte code, which recompiled it on every rebuilt plan and
  split leaf reduces sharing a mask into separate pipelines.

- A nearest-neighbour read of several sources no mosaic VRT can hold
  (south-up tiles, tiles in a neighbouring projection, one Zarr array
  per UTM zone) goes source by source: a direct window read of each
  source that lies on the target grid’s pixels, and a warp of each other
  source alone, laid over the window in order with later sources winning
  where they hold data, the cells the warper gives them all together.
  Only the sources off the target’s pixels pay for warping. Masked
  sources, and float sources whose nodata is not NaN where they overlap,
  keep the warper. A single south-up file read onto a subset of its own
  pixels is a direct read too, and south-up rows flip in C. One box-year
  of four south-up 64-band tiles (4488 x 5727 px) fetched to Int8 in 10
  s instead of 17 s with 8 readers, identical to gdalwarp’s result; two
  4-band tiles in neighbouring UTM zones, one on the target’s pixels, in
  1.05 s instead of 1.13 s.

- Scan stages run faster. On hutan’s SI tail at 5.76 M cells, with the
  daemon changes below, the robust Kalman smoother stage went from 0.66
  s to 0.41 s a chunk and the drain from 44 s to 38 s with two compute
  daemons (34 s to 30 s with six); the products are identical. Three
  changes:

  - [`g_median()`](https://belian-earth.github.io/garry/reference/g-reductions.md)
    takes a median over one short axis (up to 32 values) with a sorting
    network, a fixed sequence of elementwise minima and maxima, instead
    of anvl’s transpose and per-pixel sort: 6x faster for 13 values,
    with identical results.
    [`kalman_llt()`](https://belian-earth.github.io/garry/reference/kalman_llt.md)’s
    robust passes,
    [`hampel_smooth()`](https://belian-earth.github.io/garry/reference/hampel_smooth.md)
    and `reduce_over(x, "median")` use it.
  - A compute stage holding a scan runs its kernel over row strips of
    about 4,000 cells inside one XLA program. XLA runs each scan step as
    passes over whole f64 planes, so on a full chunk the kernel was
    bound by memory bandwidth (six cores ran it 2.1x faster than one); a
    strip’s planes stay in cache. The smoother stage took 0.28 s a 480 x
    480 chunk in strips on one core, against 0.71 s whole on one core
    and 0.34 s on six.
  - [`kalman_llt()`](https://belian-earth.github.io/garry/reference/kalman_llt.md)’s
    backward pass recomputes the predicted state from the filtered one
    rather than storing five more f64 cubes.

- Edge chunks run their stage’s modal kernel. A grid that is not a
  multiple of the chunk size has right, bottom and corner chunks of
  three more shapes, and XLA compiles a kernel for each: every compute
  daemon compiled each stage for each edge shape it met, about 2.5 s a
  shape for the robust Kalman smoother and half the compute time of
  hutan’s SI tail at 5.76 M cells. An edge chunk’s inputs now grow to
  the modal shape with nodata, as beyond the raster’s edge, run the
  kernel compiled for that shape and have the padding cropped from the
  outputs (`garry.pad_edge_chunks`). This holds for compute stages on
  daemons, in a single process, and fused onto reads; spatial reductions
  and model (patch) stages keep their own shapes. The tail’s drain went
  from 40 s to 30 s with two compute daemons and from 31 s to 23 s with
  six, with identical products; a single-process robust smoother over
  four chunk shapes went from 3.7 s to 2.6 s.

- Reads with a fused kernel no longer run a full garbage collection
  after every window; the daemon’s deferred pass collects them.

- Compute daemons clean up after a task with a minor garbage collection,
  and a full one once 512 MB of task data has passed since the last. A
  full collection walks every kernel the daemon has compiled and took a
  fifth of the SI tail’s compute time.

- Write quantization on a daemon runs as one jitted kernel rather than
  seven passes over the output.

- A full read store no longer serialises the compute pool. When the
  resident read regions exceeded their budget, only one compute task
  could run at a time, and compute tasks are what free those regions, so
  the store stayed full. Now one compute task per compute daemon may
  run. On hutan’s SI tail at 5.76 M cells with two compute daemons, the
  second daemon went from 36 of 650 compute tasks to 335, and the drain
  from 56.9 s to 43.5 s, for about 0.3 GB more shared memory at peak.

- The bands of one file collapse into a single read per window when the
  file’s bands share storage (a Zarr array, a pixel-interleaved file),
  also through a warp onto a target grid and through
  [`lazy_map()`](https://belian-earth.github.io/garry/reference/lazy_map.md)
  applied per band. A pooled read of a 128-band OlmoEarth window fetched
  11 times its bytes before (102 s for 1024 x 1024 pixels) and fetches
  them once now (14 s). Band-interleaved files keep their per-band
  reads.

- A Zarr dataset handle is closed once it has read 256 MB, and daemons
  close their Zarr handles between runs, since GDAL keeps every chunk it
  decodes for the life of the handle.

- A Zarr store on a reprojected grid warps window by window from its
  cached handle rather than through a warped VRT, which reopened the
  store inside GDAL for every read.

- [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md)
  loads garry on every pool at once, not one mirai profile at a time. A
  start at 2 readers and 1 compute daemon went from 2.8 s to 1.3 s, and
  at 4 and 8 from 9.2 s to 3.0 s. Run-start broadcasts gain the same
  way.

- [`lazy_value_and_grad()`](https://belian-earth.github.io/garry/reference/lazy_value_and_grad.md)
  keeps its kernels by content, as stages do, so a loop passing new
  `weights` compiles once: 170 steps on an 80 x 60 raster went from 53 s
  to 1.6 s, with identical results.

### Bug fixes

- In a container, a `systemd` scope or a SLURM step, garry counts all of
  the clean page cache as available memory, less a margin of 2 GiB (or
  half the cache, if that is smaller). It counted only the kernel’s
  inactive list, and pages read twice move to the active list. A run in
  a 240 GiB container that had read about 210 GB of cubes twice saw
  about 2 GB of compute budget and cut its resident reads from 4,096 to
  1,613 MB, with about 210 GB there to reclaim. Dirty pages and
  `/dev/shm` still count as used.

- A quantized write of an `f64` raster quantizes its doubles. A chunk
  that reached the host as an R array went back to the device as `f32`
  before `scale` and `offset` were applied, so a plan declared `f64` was
  written from narrowed values where a daemon quantized the same plan
  from the doubles: of 3,500 values up to 50,000 written as `i32` at
  `scale = 0.1`, 29 landed one step away. The host now uploads at the
  float dtype that holds the sink’s, `f64` for `f64`, `i32` and wider. A
  daemon quantizing an integer sink did its arithmetic in `f32` too, so
  an `i32` value past 2^24 lost its low bits on every route; the
  quantizer now works in that same float, so host and pools write the
  same, exact digital numbers.

- garry works with S7 1.0.0 and needs it. Under S7 1.0.0,
  `method(op, sig) <- f` rebinds `op` to a placeholder when the generic
  is another package’s, so the second and third methods each operator
  loop registered called the placeholder: 238 of 11,120 test
  expectations failed with `could not find function "op"`. Between a
  raster and a number or logical scalar, either way round, `*`, `/`,
  `^`, `%%` and the comparisons failed (`+` and `-` are S3 methods and
  held), and so did a dataset’s arithmetic with a number. Those methods
  are now registered by a call. S7 1.0.0 also keeps an object’s class
  behind a reference, which the srcref stripping below did not follow: a
  `GridSpec` sent to a daemon with garry’s source kept weighed 4.7 MB
  again, and now weighs 24 kB. `.onLoad()` calls `S7_on_load()`,
  `.onUnload()` calls `S7_on_unload()`, and `S7_on_build()` drops the
  placeholders from garry’s namespace.

- Under covr 4, daemons load the plain garry again, not covr’s
  instrumented copy. garry told covr’s library apart by the
  `covr:::save_trace` hook covr 3 wrote into the package’s load script.
  covr 4.0 dropped that call, so daemons loaded the instrumented garry,
  and under covr 4.1.0 a pool-quiesce timing test failed 2 of 4 runs, as
  on CI. Any `covr:::` hook now marks the library.

- garry sizes and pins its pools to the CPUs this process may use, not
  the whole machine. On Linux these are the process’s affinity list,
  which a container’s cpuset, a systemd scope’s `AllowedCPUs` or a
  `taskset` narrows, counted no higher than a cgroup CPU quota such as
  `docker --cpus`. `detectCores()` counts every CPU on the host: in
  `docker --cpuset-cpus=16-19` on a 20-CPU host,
  [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md)
  started 20 readers and 6 compute daemons and spread their masks over
  CPUs 0-19. Most masks fell outside 16-19 and failed, so garry warned
  and treated both pools as unpinned. Under a `taskset`, the masks moved
  daemons onto CPUs the run was never given. The placement pass’s widths
  follow the same count.

- Work sent to daemons no longer carries package source text. A srcref
  holds its package’s whole source, and where garry’s source is kept
  (`devtools::load_all()`, covr, `R_KEEP_PKG_SOURCE=yes`) a `{` quoted
  from garry’s code, a closure it wrote and every S7 object carried one,
  21.6 MB each. Every S7 object also carries S7’s own base class, which
  holds S7’s source wherever S7 was installed from source keeping it, as
  on CI’s R-devel: 4 to 21 MB per object there, with garry itself
  installed plain. A small distributed collect sent 688 MB against 0.9
  MB, and the test suite took 1403 s against 214 s. Tasks and broadcasts
  now cross without srcrefs; a value without any crosses as it is.

- `stage_merge = "auto"` no longer folds a stage that could run on its
  read’s tasks, and exports fewer planes than it reads, into its
  consumer. A predict per year, stacked along time, had become one
  compute stage holding every year’s raw read until it ran. A production
  index’s predict took 539 s against 293 s on 0.1.0, with the read
  budget full for most of the run. On 13 years of 17-band rasters at 64
  chunks the stack took 19 s cold against 28 s, with identical results.
  A stage that keeps its read’s width, such as a one-band map, still
  folds, and under `garry.placement = "rules"` every such stage folds as
  before.

- An in-process
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  of a warped 32-bit integer band no longer prints gdalraster’s Int64
  alert and warning. A warp widens such a band to Int64 so its empty
  cells have a value, and a double holds every value the band can, so
  the note was untrue. Opening any other Int64 file still gives it.

- A tile across the antimeridian no longer reads as empty. A nearest
  read of several sources onto a longitude-latitude grid took the tile’s
  bounds as an inverted box, so its cells stayed NaN with no error. Such
  sources now warp together.

- A south-up tile fetched through the tile index gets the rows of its
  window. A window 9 to 15 rows tall fetched too few and came back
  partly NaN.

- A decoded Zarr read counts against its handle’s budget. A long decoded
  read kept every chunk it decoded: 16 windows of 1024 x 1024 x 64 grew
  a reader by 1.4 GB, and now by 350 MB, as a plain read does.

- A read daemon’s remote open takes what the run’s files need in its
  first request, 32 KB unless the host has opened a many-band header,
  not 4 MB. The pool read 1,576 MB of a 525 MB fixture, and read 2.5
  times slower over a 1 Gbit link and 4.9 times slower over a poor one
  with a plain reader set the same way. On files small enough for 4 MB
  to hold them whole, a far link loses that whole-file read: 2.5 s to
  2.9 s on 1.6 MB files at 100 ms.

- Every write builds in a hidden `.garry-write-XXXX` directory beside
  its target and moves into place only when the whole run has succeeded,
  on every route and in every form:
  [`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md),
  `cog = TRUE`, lists, groups and
  [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md).
  `write_tif(lazy_source(p) + 1, p, distributed = TRUE)` read the empty
  output the host had just created, a sum of 600 where 180900 is right,
  with no error. A plan may now read its own target and gets the old
  values. A failed run leaves every target as it was, where it used to
  replace the file and delete what it had written: a previous file
  survives byte for byte, an absent one stays absent, and `overwrite` no
  longer deletes up front. The filesystem must hold both files until the
  move, so the target’s directory must be writable, and a symlink at the
  target is replaced, not followed. A failure during the moves is an
  error naming what is in place, what is not, and any `.vrt` and `.bin`
  pair left mixed. A session killed during a run leaves its hidden
  directory behind, holding partial files, and the targets as they were.
  [`stage_raw_cube()`](https://belian-earth.github.io/garry/reference/stage_raw_cube.md)
  writes the same way, so a cube staged onto itself survives.

- A sink’s temporary path is absolute, so a relative target lands in the
  session’s working directory, not a daemon’s, and any write creates
  missing directories on the way to its target, as `cog = TRUE`,
  `{group}` paths and
  [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md)
  did. A failure names the target, not the temporary path.

- A target that can never be written is refused before the run: a
  directory, a path under a file, a `.` or `..` below a missing
  directory, and a URL, which became local directories named `s3:`. So
  are two sinks with one target by any spelling, where one sink’s output
  was lost with no error.

- A local
  [`lazy_source()`](https://belian-earth.github.io/garry/reference/lazy_source.md)
  path is absolute from the moment it is opened, so a relative source,
  and a raster
  [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md)
  returns, read the session’s file on a pool started in another
  directory. They read the daemon’s file of that name, or failed, and a
  write could then replace the target with values from the wrong file.

- A write that replaces a file closes the read handles on every process
  before the move, so a VRT or tile index over the target reads its new
  pixels on the pools, as a direct read did. A read also passes a handle
  a user holds open.

- A `/vsi` target builds in the session’s temporary directory and is
  copied at the end, so `cog = TRUE` and the pools now reach it. They
  failed before.
  [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md)
  refuses one that exists unless `overwrite = TRUE`.

- `x * x` on one source no longer aborts on the pools under the default
  placement. A kernel with two inputs from one read cannot run on that
  read’s task, so it runs on the compute pool.

- `^` on an integer raster computes in the float it declares. `x^2L` ran
  at the integer dtype and wrapped (30000^2L gave -5888), and `x^-1L`
  truncated to 0.

- A GDAL option garry changes around a remote open or a threaded read no
  longer stays set when it came from an environment variable. Restoring
  it wrote the value back as a config option, so
  `GDAL_DISABLE_READDIR_ON_OPEN=EMPTY_DIR` outlived the variable, and
  later local reads lost their `.ovr` overviews and other sidecar files.

- A fused integer kernel comes back as integers: under the pools its
  export was read as floats, and an `Int16` chain aborted.

- An integer stage’s ring beyond the raster is 0 at every width: `i64`
  and `u32` values took NaN and failed the next stage.

- A kernel that reads an array inside a classed list or an environment
  no longer shares a program with another that holds different values,
  and a kernel that calls itself has an identity. Editing a global a
  kernel only shadows no longer recompiles it.

- A stage with very many inputs no longer aborts on R’s symbol limit.

- A failed task reports its daemon’s whole error, GDAL’s cause and the
  next step included, under the daemon’s own class. A signed URL’s query
  string stays out of GDAL’s text, and out of what GDAL reports to the
  session on the way to the failure. A daemon lost under a broadcast
  reports what the broadcast was for, under its class.

- A source that cannot be opened when it is planned or by
  [`extract_points()`](https://belian-earth.github.io/garry/reference/extract_points.md)
  retries as a read does, and fails as a `garry_read_error` naming the
  source and GDAL’s cause, where these stopped at “open raster failed”.

- An integer file refused for NaN with no sentinel is a
  `garry_write_error` on every route.

- A pool short of any daemon it started with fails every run, at its
  start or within a second of a wait, with a `garry_pool_error` naming
  the pool and how many daemons it has left, until
  [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md)
  restarts it. One surviving reader used to pass the check. A reader
  lost with a broadcast task queued for it, such as a store drop
  mid-run, then stopped mirai’s dispatcher handing out any task, and the
  wait hung. A dispatcher that stops handing out tasks with every daemon
  connected fails the same way, in about two seconds, as a pool that
  “takes no more tasks”. garry sends each broadcast whole and never
  cancels a broadcast’s task, the two ways a dispatcher gets there. No
  pool is closed from inside a wait.

- [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md)
  closes a pool only once none of its daemons is running a task, such as
  a read or a kernel warm-up: a pool closed while a daemon replies can
  hang R for good, read pools and compute pools alike, through a race in
  NNG’s IPC transport (fixed in NNG 1.12.5, not yet in nanonext). After
  three seconds it names each pool still mid-task and the pids of its
  daemons still mid-task. A Ctrl-C, or a minute’s wait, stops those
  daemons and closes the pools; after a Ctrl-C no pool is started and
  [`garry_daemons_set()`](https://belian-earth.github.io/garry/reference/garry_daemons_set.md)
  is `FALSE`. A pid counts only while its process still runs that pool’s
  daemon, so a daemon lost earlier is neither named nor stopped. A pool
  still mid-task with no daemon garry can identify, as on Windows, fails
  the close with a `garry_pool_error` naming it.

- A run waits for the store drops it sends and the clear at its end
  before it returns, and sends them only to the pools that ran its
  tasks, so it never waits on a kernel warm-up of a compute daemon it
  gave no task. A store drop that fails mid-run, such as one whose
  reader is lost, fails the run with a `garry_pool_error` naming the
  pool, where it was ignored. The wait costs a small scheduler run 6 ms,
  154 to 160 ms at the median of 240 runs; a small composite is
  unchanged at 103 ms. Over ten interleaved rounds of the small
  benchmark tasks, cold and warm, medians moved by -5 to +5 % with no
  consistent sign, and every output was identical.

- A failed run cancels the reads it left queued, on every route, and the
  caller receives the run’s own error whatever `options(warn)` is: what
  fails in its cleanup is said once, as a message. A cancelled read that
  has started runs to its end: interrupting one inside cli’s message
  code broke cli on that daemon for every later task.

- A failed or interrupted run no longer takes compute daemons down with
  it. A daemon exits when it receives a task whose input a clear has
  already freed, and a compute task’s inputs live on the readers and on
  other compute daemons. A run’s clears now go out only once every
  compute daemon has received the tasks queued for it. Interrupted
  mid-run, a map plan lost a compute daemon in 14 of 20 runs, and a plan
  whose compute tasks read each other’s outputs in 8 of 8; now neither
  does, in 20 runs each. A Ctrl-C or a failed run therefore returns once
  the tasks already running have ended: a read on each reader, and on a
  compute daemon its running task, the tasks queued behind it and any
  kernel warm-up queued there, which can take tens of seconds behind a
  scan compile. With reads and compute tasks of 0.4 to 0.9 s, a Ctrl-C
  returned a median 1.2 s after the interrupt, at most 1.7 s, where it
  returned at once and left them running.

- An in-process read-only collect no longer needs `withr`, which garry
  only suggests, and a token refresh during a run says so when `httr2`
  is missing.

- A read-only write whose writer dies between writes fails, where it
  hung. An auth error holding `{` keeps its text, and its previous
  header.

- A tile off the grid fetches its corner pixel, where the run aborted.

- A failed Zarr warp reports GDAL’s cause.

- [`stac_filter_assets()`](https://belian-earth.github.io/garry/reference/stac_filter_assets.md)
  on a table and
  [`stac_sources()`](https://belian-earth.github.io/garry/reference/stac_sources.md)
  warn of a missing asset. A token or weights cache that cannot be
  written warns, and the run goes on.

- [`preview()`](https://belian-earth.github.io/garry/reference/preview.md)
  says when it must read at full resolution.

- [`g_ifelse()`](https://belian-earth.github.io/garry/reference/g_ifelse.md)
  takes a stored 0/1 mask: nonzero is true, as in
  [`ifelse()`](https://rdrr.io/r/base/ifelse.html).

- A streamed write of a plan that only reads holds its read budget as
  the scheduler does: priced from launch, and inside what RAM,
  `/dev/shm` and the cgroup allow now, re-read every 5 s. The writer
  also releases its shared-memory mappings as it goes, so a region the
  readers have dropped frees at once.

- A write GDAL could not finish fails the run with a `garry_write_error`
  naming the file. gdalraster’s
  [`close()`](https://rdrr.io/r/base/connections.html) raises nothing,
  and threaded GTiff compression returns success for a tile the disk
  refused, so a full disk could end in a returned path and an incomplete
  file. A window write now listens to GDAL’s error handler, an output
  flushes before it closes, and a closed GTiff’s directory is checked
  against its size, which catches the last bytes GDAL loses with every
  status clean. A writer daemon that dies under the close fails the
  write, and `write_tif(cog = TRUE)` reports why a finalise failed.

- A pool that lost its daemons fails the next run with a
  `garry_pool_error`.
  [`garry_daemons_set()`](https://belian-earth.github.io/garry/reference/garry_daemons_set.md)
  now says the pools were set, as
  [`mirai::daemons_set()`](https://mirai.r-lib.org/reference/daemons_set.html)
  does, not that a daemon is alive: it read `FALSE` once every compute
  or read daemon had died, and the job moved onto the host with no
  message. A dead writer fails a write the same way, where it used to
  run on the host’s dispatch thread, and only a run that writes needs
  it.

- A setup broadcast that fails on a daemon aborts, naming the cause.
  Failures of
  [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md),
  of a run’s start and of the pid query came back as values nobody read,
  leaving stale policy, no CPU masks or no memory measurement. The read
  policy now reaches every daemon the same way on every route.

- `garry_daemons(gdal_config = FALSE)` holds on every route: the
  gdal-direct routes applied the GDAL config anyway. It no longer drops
  the `MALLOC_*` defaults, and `gdal_cachemax_mb` reaches every daemon.

- A cgroup limit file that cannot be read or parsed fails with a
  `garry_memory_error`. It meant “unlimited”, so the budget ignored the
  limit. Unknown RAM, which opens every memory budget, warns once.

- A CPU mask that cannot be set warns on Linux, naming why, where the
  pool used to run uncapped with no message.

- A source that fails to open while a plan is made fails the plan with a
  `garry_read_error` naming it, after `garry.read_retry` retries. A
  transient failure used to choose a slower read: the warper for a
  session on a multi-source read, or per-band reads of a Zarr store.

- A failed kernel warm-up warns and leaves a `warm_fail` task-log row,
  and the kernel compiles in its first task. A warm-up failed silently
  before.

- A Planetary Computer token that cannot be refreshed warns while the
  signed URL lasts and aborts once it has expired, where the old URL
  went on to a 403 that said nothing of the refresh.

- A header push a daemon refuses fails the run, and the next run pushes
  again: the refused value used to count as delivered.

- `scale = TRUE` on a band with no scale metadata warns, classed
  `garry_scale_warning`, where it informed. The band reads raw, since
  GDAL cannot tell a declared identity from no scale at all.

- Dataset arithmetic needs the same value bands on both sides. `a + b`
  dropped the bands only one side held. Select them first:
  `a[bands] + b[bands]`.

- [`kalman_llt()`](https://belian-earth.github.io/garry/reference/kalman_llt.md)
  and
  [`kalman_smooth()`](https://belian-earth.github.io/garry/reference/kalman_smooth.md)
  keep NaN in the sd where the variance is NaN. A broken covariance
  reported an sd of 0, perfect certainty, beside a NaN mean. Other
  values are unchanged.

- No wait on a daemon outlives it: broadcasts, the ABI check and the
  writer’s closes and cleanup check liveness, so a daemon killed under
  any of them fails the run in seconds where it used to hang the host.

- [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  refuses a per-band argument it cannot place, with a
  `garry_source_error`. In `nodata`, `scale`, `offset` and `resampling`,
  a key that names no band or asset of the source aborts, where a typo
  used to leave the band on its file metadata with its sentinels in the
  data. So do several unnamed values, which read as the first, a blank,
  repeated or `NA` name, and an empty value.

- A non-finite `scale` or `offset` in
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  or
  [`lazy_source()`](https://belian-earth.github.io/garry/reference/lazy_source.md)
  aborts with a `garry_source_error`.

- The file form of
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  keys a named `scale` and `offset` by band: `scale = c(nir = 0.5)` used
  to halve every band. In both forms an offset keyed to a band with no
  scale applies at scale 1, where it was dropped.

- [`stac_drop_duplicates()`](https://belian-earth.github.io/garry/reference/stac_drop_duplicates.md)
  dates a range-only item by its `start_datetime`, as
  [`stac_sources()`](https://belian-earth.github.io/garry/reference/stac_sources.md)
  does. On a `doc_items`, items with a null `datetime` on one footprint
  collapsed to the first, so an annual product kept one year.

- [`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  and
  [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md)
  check `nodata` against the dtype they write, the plan’s own when
  `dtype` is not given, and abort with a `garry_write_error`.
  `nodata = -1` on a u8 plan stored holes as valid 0 under a band
  declaring -1. `NA` and a value beyond f32 range abort too.

- [`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  refuses, with a `garry_write_error`, a creation option that is not
  `KEY=VALUE` or `KEY:VALUE` and a block size that is not a positive
  whole number. GDAL read `BLOCKSIZE=abc` as 0, and the COG driver then
  allocated without bound (54 GB in 45 s).

- A
  [`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  refused before it starts leaves an existing file at `path` in place. A
  bad `nodata` or `distributed = TRUE` with no pools used to delete it.

- A raster’s dtype is now what its kernel returns.
  [`lazy_map()`](https://belian-earth.github.io/garry/reference/lazy_map.md),
  [`scan_over()`](https://belian-earth.github.io/garry/reference/scan_over.md)
  and a custom
  [`reduce_over()`](https://belian-earth.github.io/garry/reference/reduce_over.md)
  trace `fn` on abstract inputs when the raster is built, unless `dtype`
  names it, and a kernel’s output leaves its stage at the declared
  dtype. `lazy_map(int_raster, fn = function(v) v / 2)` is f32 on every
  route: it used to give 1.5, 1 or 2 depending on the route, and write
  Int16. A `fn` that cannot trace fails where the raster is built, with
  a `garry_kernel_error`.

- Integer sums no longer wrap.
  `reduce_over(x, "sum" or "mean", c("x", "y"))` over an integer raster
  accumulates in f64 (a 1000 x 1000 Int16 raster of 3000 averaged
  -1295), a spatial integer sum declares i64, and 32-bit integers sum in
  i64 along a stack.

- `write_tif(scale = )` quantizes an integer plan as it does a float
  one. The in-process route stored its values unscaled under valid
  metadata.

- A kernel output of a 64-bit integer dtype, and so any computed u32
  raster, reaches R as doubles. Across chunks it used to arrive as
  denormal garbage.

- An integer source reads at the float that holds it when it needs NaN
  (nodata, a scale, a focal window or a patch): f32 up to 16 bits, f64
  above, where Int32 and wider used to round to f32 above 2^24. Window
  warps and the warp-on-read routes keep Float64, Int32 and wider
  sources exact too, and
  [`stage_raw_cube()`](https://belian-earth.github.io/garry/reference/stage_raw_cube.md)
  writes such sources to a Float64 cube.

- A missing cell in an integer raster fails.
  [`g_upload()`](https://belian-earth.github.io/garry/reference/g_upload.md)
  turned NaN into 0, so a cell no tile reaches read as a valid 0. It now
  raises a `garry_nodata_error`: declare `nodata` on the source.

- Focal windows see NaN past the raster edge over anything built on an
  integer source: a map, a warp, a stack, a reduction. The edge read 0
  there.

- [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  takes each band’s dtype from that band, not band 1.

- A fractional or NaN scalar meeting an integer array in
  [`g_ifelse()`](https://belian-earth.github.io/garry/reference/g_ifelse.md)
  or
  [`g_pad()`](https://belian-earth.github.io/garry/reference/g_pad.md)
  fails with a `garry_kernel_error`. It used to truncate.

- [`apply_mask()`](https://belian-earth.github.io/garry/reference/apply_mask.md)
  and `shrink_footprint(boundary = "keep")` work on integer bands, which
  they promote to a float, and
  [`apply_mask()`](https://belian-earth.github.io/garry/reference/apply_mask.md)
  keeps an f64 band at f64 on every route.

- Computing on a spatial reduction,
  `reduce_over(x, "mean", c("x", "y")) + 1`, fails at plan time with a
  `garry_reduce_unsupported_error`. It failed mid-run with an error from
  pjrt.

- A multi-band warp of several sources or a Zarr array masks each band’s
  nodata alone. GDAL’s default (`UNIFIED_SRC_NODATA=PARTIAL`) masked a
  pixel only when every band held nodata, so one band’s sentinel came
  through as a value and, from a later source of a mosaic, overwrote an
  earlier source’s data.

- A direct (unwarped) read declines a source whose band has a mask or
  alpha band, which the warper honours and a plain read did not.

- Read daemons can open Zarr stores: the vsicurl allowlist admits Zarr
  v3 and v2 metadata and chunk keys.

- Reads that touch a Zarr store no longer turn on GDAL’s worker threads.
  GDAL reports from those threads, and gdalraster’s message handler then
  calls into R off the main thread, which aborted the R session.

- [`garry_gdal_config()`](https://belian-earth.github.io/garry/reference/garry_gdal_config.md)
  no longer sets `GDAL_HTTP_RETRY_CODES`. GDAL matches that list by
  substring, so `"500"` made every curl failure (DNS included) retry
  with backoff for minutes; GDAL’s default set is the same codes plus
  timeouts and resets.

- [`g_mean()`](https://belian-earth.github.io/garry/reference/g-reductions.md)
  averages integer input at f32, in custom reducers and
  [`lazy_map()`](https://belian-earth.github.io/garry/reference/lazy_map.md)
  functions alike. anvl 0.5.1 summed an integer input in its own dtype,
  so a mean of Int8 or Int16 values wrapped (100 and 120 gave -4.5).

- Memory budgets respect a container’s limit. Inside a container with
  its own cgroup namespace (Docker’s default on cgroup v2) and on cgroup
  v1, garry found no limit and budgeted against the host’s RAM.

- [`garry_daemons()`](https://belian-earth.github.io/garry/reference/garry_daemons.md)
  caps the GDAL block cache of every daemon at
  `garry_opt("gdal_cachemax_mb")`, not only the read daemons’. The
  compute daemons and the writer were on GDAL’s default of 5% of RAM
  each, about 12 GB apiece on a 240 GB machine.

- What identifies a source now survives every read.
  [`align_to()`](https://belian-earth.github.io/garry/reference/align_to.md)
  of a source opened with options (a GTI slice) read the unfiltered
  index, so the wrong time slice arrived without an error; the warped
  VRT and window warps now carry the options.
  [`extract_points()`](https://belian-earth.github.io/garry/reference/extract_points.md)
  refuses such a source and asks for
  [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md).
  [`lazy_source()`](https://belian-earth.github.io/garry/reference/lazy_source.md)
  refuses `open_options` with several paths or `decode`, with a
  `garry_source_error`.

- `lazy_source(nodata = )` and the file form of
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  now replace the file’s sentinel on every read. A plain read masked
  both, so the same cell was NaN by direct read and data through the
  warper. A tile index or a source opened with options cannot replace
  its own sentinel: reads mask both, as before, and
  [`align_to()`](https://belian-earth.github.io/garry/reference/align_to.md)
  refuses at plan time instead of taking its gaps as data.
  `lazy_source(grid = )` never opens the file, so it keeps the split:
  pass the file’s own sentinel there.

- `lazy_dataset(paths)` no longer mosaics tiles off one pixel lattice,
  which averaged their resolution or moved pixels: they need `grid` and
  then warp onto it. Tiles kept apart must agree on dtype, on any nodata
  they declare and, with `scale = TRUE`, on their affine, each otherwise
  a `garry_source_error`; a sentinel of a later tile used to enter as
  data. Tiles with gaps and no sentinel stay apart, so a gap is missing,
  not 0.

- A warp of an integer source with no nodata marks cells past its
  footprint as missing instead of 0:
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  shows NaN, and a compute stage or integer write fails and asks for
  `nodata`. A warp of an integer band under a window, or with a sentinel
  the band cannot hold, had GDAL clamp the destination nodata: the first
  turned source 0s into 1s, the second could abort the process.

- Numbers cross to GDAL through one 17-digit formatter. A fractional
  `-srcnodata` kept 7 digits and stopped matching, and a composite’s
  target grid kept 10, up to about 5 mm off at 1e7 coordinates.

- Per-band GTI `resampling` shared one wrapper file, so the last method
  applied to every non-nearest band of an asset; a warp of a GTI source
  also dropped the source’s own resampling. Several sources on their
  planning grid now read by `resampling`, which `grid = NULL` ignored,
  and
  [`coarsen()`](https://belian-earth.github.io/garry/reference/coarsen.md)
  refuses a source read by anything but nearest neighbour.

- `print(ocm_model())` prints the model’s one-line summary, not the raw
  list.

- [`plan_draw()`](https://belian-earth.github.io/garry/reference/plan_draw.md)
  labels
  [`apply_mask()`](https://belian-earth.github.io/garry/reference/apply_mask.md)’s
  nodes `mask`, not `node`.

- [`stack_bands()`](https://belian-earth.github.io/garry/reference/stack_bands.md)
  on a time series fails with a `garry_plan_error` that names
  `lazy_stack(along = "band")` for a (band, t, y, x) cube, where it said
  this was unsupported.

- [`graph_toposort()`](https://belian-earth.github.io/garry/reference/graph_toposort.md)
  works without stats attached (for example under
  `R_DEFAULT_PACKAGES=NULL`); it called
  [`setNames()`](https://rdrr.io/r/stats/setNames.html) unqualified.

- `.Rbuildignore` drops `.git`, a file in a worktree, from the built
  package.

### Observability

- Warnings carry the parent class `garry_warning` and a class of their
  own (`garry_memory_warning`, `garry_cores_warning`,
  `garry_affinity_warning`, `garry_warmup_warning`,
  `garry_read_warning`, `garry_cache_warning`, `garry_scale_warning`,
  `garry_stac_warning`), so a caller can handle them by class. A read
  retry on a daemon warns there: it reaches the task log’s `retry` rows,
  not a handler on the host.

- The task log gains `retry` rows (a task’s read retries, which a daemon
  cannot otherwise report), `resend` rows (a kernel sent again to a
  daemon that lacked it) and `warm_fail` rows.

- The task log (`garry.task_log`) tags each daemon’s memory sample with
  its role (read, comp or write), and samples the calling process’s
  memory, the container (cgroup) usage against its limit, `/dev/shm` use
  and the compute and read admission budgets.
  [`garry_task_report()`](https://belian-earth.github.io/garry/reference/garry_task_report.md)
  summarises them. Sampling and the memory guard now run every 5 s
  during a drain, including while every daemon is busy with a long task.

- The task log records when a daemon starts each task (`start` rows),
  and
  [`garry_task_report()`](https://belian-earth.github.io/garry/reference/garry_task_report.md)
  splits the time a task queued behind its daemon’s previous task from
  its run time. Launch-to-done alone held both, so a busy daemon’s tasks
  read about twice as slow as they ran.

- The task log also records when a daemon finishes each task (`end`
  rows), and
  [`garry_task_report()`](https://belian-earth.github.io/garry/reference/garry_task_report.md)
  splits the harvest lag (the result’s return and the host noticing it)
  from the run time.

- A plan that only reads now logs its tasks too, written
  ([`write_tif()`](https://belian-earth.github.io/garry/reference/write_tif.md)
  of a dataset, say) or collected with daemons: each read on the read
  pool and each write on the writer daemon, with start and end times,
  and memory samples every 5 s. Before, such runs left no rows in the
  log. Every run also logs its pool widths, and
  [`garry_task_report()`](https://belian-earth.github.io/garry/reference/garry_task_report.md)
  adds each pool’s busy seconds and the last run’s share of each pool’s
  time busy, which shows whether the readers or the writer set the pace.

- The task log now covers the composite and reduce routes (fetches, the
  mask, band strips and warm-ups, with memory samples) and the
  scheduler’s writes and kernel warm-ups, each with start and end times.
  Without `garry.task_log` none of this costs anything.

- The task log’s memory samples gain `cache` rows: the page cache within
  the container’s usage, clean (`mb`) and dirty or in writeback
  (`store_mb`).
  [`garry_task_report()`](https://belian-earth.github.io/garry/reference/garry_task_report.md)
  prints its peak and returns it as `peak_cache_mb`.

## garry 0.1.0

The first stable-track release. The API below is the one garry intends
to keep; it remains marked experimental while it settles.

### Installation

- garry’s XLA stack (anvl \>= 0.5.1, pjrt, stablehlo, xlamisc) is
  installed from the r-xla r-universe, and gdalraster from CRAN (\>=
  2.7.0). Point pak at the universe first:
  `options(repos = c(rxla = "https://r-xla.r-universe.dev", getOption("repos")))`.
- R \>= 4.4 is required, as anvl and pjrt require it.

### Breaking changes

- Verbs that shared names with terra and raster generics are renamed:
  `align()` is
  [`align_to()`](https://belian-earth.github.io/garry/reference/align_to.md),
  `mask()` is
  [`apply_mask()`](https://belian-earth.github.io/garry/reference/apply_mask.md),
  `focal()` is
  [`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md)
  and `draw()` is
  [`plan_draw()`](https://belian-earth.github.io/garry/reference/plan_draw.md).
  The grid accessors `xmin()`, `ymin()`, `xmax()`, `ymax()` and `res()`
  are replaced by
  [`grid_bbox()`](https://belian-earth.github.io/garry/reference/grid-accessors.md)
  and
  [`grid_res()`](https://belian-earth.github.io/garry/reference/grid-accessors.md),
  joined by
  [`grid_crs()`](https://belian-earth.github.io/garry/reference/grid-accessors.md).
- [`align_to()`](https://belian-earth.github.io/garry/reference/align_to.md)
  defaults to `resampling = "near"` (was `"bilinear"`), as the readers
  do, so categorical and QA rasters keep their values. Pass `"bilinear"`
  or `"average"` for continuous data.
- [`kalman_llt()`](https://belian-earth.github.io/garry/reference/kalman_llt.md)
  takes `dtype` (was `out_dtype`), like
  [`kalman_smooth()`](https://belian-earth.github.io/garry/reference/kalman_smooth.md);
  [`extract_points()`](https://belian-earth.github.io/garry/reference/extract_points.md)
  takes `x` (was `raster`) as its first argument.
- [`reduce_over()`](https://belian-earth.github.io/garry/reference/reduce_over.md)
  accepts only the reducers that execute: `"sum"`, `"mean"`, `"min"`,
  `"max"`, `"median"` and `"count"`. `"prod"`, `"quantile"`, `"sd"`,
  `"var"`, `"any"` and `"all"` were documented but failed at
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md);
  they now fail when the node is built (tracked in \#32).
- `lazy_stac_stack()` is removed;
  [`lazy_dataset()`](https://belian-earth.github.io/garry/reference/lazy_dataset.md)
  builds the same stacks.
- Engine internals are no longer exported: the daemon task bodies, the
  low-level GDAL adapter
  ([`gdal_read_window()`](https://belian-earth.github.io/garry/reference/gdal_read_window.md),
  [`gdal_write_window()`](https://belian-earth.github.io/garry/reference/gdal_write_window.md),
  [`gdal_create_output()`](https://belian-earth.github.io/garry/reference/gdal_create_output.md),
  [`gdal_warp_vrt()`](https://belian-earth.github.io/garry/reference/gdal_warp_vrt.md)),
  bridge plumbing
  ([`g_jit()`](https://belian-earth.github.io/garry/reference/g_jit.md),
  [`g_quantize()`](https://belian-earth.github.io/garry/reference/g_quantize.md),
  raw transport), `as_vaster_extent()`, and the unused `fusable()`,
  `is_barrier()`, `FusedNode` and `cross_grid_window()`.
- Declared dtypes follow what the kernels compute. A double scalar makes
  an integer raster f32 (`x * 0.5`, `x - 100`); an integer scalar (`2L`)
  keeps it. Sums of 8- and 16-bit integers accumulate in i32 (u32 in
  i64), where they previously wrapped.
- Comparisons return `NaN` where an operand is nodata, not a valid 0, so
  a `nan_rm` reduction of a mask skips nodata.
- [`focal_map()`](https://belian-earth.github.io/garry/reference/focal_map.md),
  [`focal_kernel()`](https://belian-earth.github.io/garry/reference/focal_kernel.md)
  and
  [`lazy_patch()`](https://belian-earth.github.io/garry/reference/lazy_patch.md)
  read integer input as f32, so cells beyond the raster edge are `NaN`;
  their output is f32.
- A band reduction (`reduce_over(ds, op, "band")`) and a dataset scan
  default to the value bands, leaving the QA band out.
- With regime boundaries, the Kalman smoother returns `NaN` for a regime
  with no observation instead of the previous regime’s extrapolation.

### New features

- Base accessors for lazy objects:
  [`dim()`](https://rdrr.io/r/base/dim.html),
  [`names()`](https://rdrr.io/r/base/names.html),
  [`length()`](https://rdrr.io/r/base/length.html), `$` and `$<-`, and
  [`time_labels()`](https://belian-earth.github.io/garry/reference/time_labels.md).
- Unary `-` and `+`, `!`, `&` and `|` (on 0/1 masks), logical scalars,
  and `round(x, digits)` on lazy rasters. `sum(x)` and other summaries
  point at
  [`reduce_over()`](https://belian-earth.github.io/garry/reference/reduce_over.md).
- [`g_round()`](https://belian-earth.github.io/garry/reference/g_round.md)
  and
  [`g_clamp()`](https://belian-earth.github.io/garry/reference/g_clamp.md)
  join the documented `g_*` vocabulary.
- [`kalman_smooth()`](https://belian-earth.github.io/garry/reference/kalman_smooth.md)
  gains `bands` for datasets.
- Collected results record their band names, which
  [`as_terra()`](https://belian-earth.github.io/garry/reference/as_terra.md)
  uses.
- A small example raster ships in `inst/extdata`; the core verbs have
  runnable examples.

### Performance

Small local jobs no longer pay for the engine built for large remote
ones. On the kadyb/raster-benchmark Landsat scene (10 bands of 7771 x
7871 UInt16), single-threaded:

- Plans that only read (sources, warps of them, and band or time stacks)
  take a new `"read_only"` route: each chunk is copied from GDAL
  straight into the result, or into the output file. In-process, local
  files decode on every core. With pools running, the read pool reads
  the chunks in parallel; collected chunks are copied into place as they
  land, and written ones pass through shared memory to the writer
  daemon, so compression overlaps the reads. Loading the scene drops
  from 30.5 s to 5.1 s, a crop from 5.6 s to 1.3 s, a 3x downsample from
  6.7 s to 1.9 s and a write from 40.1 s to 6.4 s (3.8 s with pools).
  Values and files are identical to the compute path;
  `options(garry.read_only = FALSE)` turns the route off.
- User `creation_options` keep multi-threaded compression unless they
  set `NUM_THREADS`.
- Window reads finish in C (nodata, scale and offset, and the transpose
  to R’s column order), with the same double values: an NDVI drops from
  3.8 s to 1.9 s.

### Bug fixes

Wrong results:

- Two reads of one file that differed in scale, offset or resampling
  were merged into one.
- [`materialise()`](https://belian-earth.github.io/garry/reference/materialise.md)
  kept only band 1 of a band or time stack, and refused integer plans.
- South-up rasters (AEF embeddings) were read upside down on unwarped
  paths.
- A nodata value declared by the user, not the file, leaked into warps.
- Re-reading a rewritten file returned the old pixels from a cached
  handle.
- The composite fast path computed every band with band 1’s function and
  mask chain.
- [`extract_points()`](https://belian-earth.github.io/garry/reference/extract_points.md)
  ignored band selection, nodata and scale/offset.
- `ds[[name]] <-` with band math broke multi-slice datasets.
- [`align_to()`](https://belian-earth.github.io/garry/reference/align_to.md)
  onto a stacked target declared a grid it did not produce.
- [`stac_query()`](https://belian-earth.github.io/garry/reference/stac_query.md)
  excluded the last day of the search range.
- [`stac_sign_mpc()`](https://belian-earth.github.io/garry/reference/stac_sign_mpc.md)
  signed every item with the first collection’s token.
- [`preview()`](https://belian-earth.github.io/garry/reference/preview.md)
  swapped explicitly chosen bands and dropped scale/offset.
- [`qa_bits()`](https://belian-earth.github.io/garry/reference/qa_bits.md)
  let a repeated bit carry into the next one.
- [`time_sel()`](https://belian-earth.github.io/garry/reference/time_sel.md)
  ignored prefix selectors when any selector matched exactly.
- Integer focal edges were computed from zeros instead of nodata.
- Gradients skipped NaN only at stage inputs and read sources
  nearest-neighbour regardless of their resampling.
- Quantized writes to unsigned dtypes failed, and saturated values could
  collide with nodata.
- Building the OmniCloudMask EdgeNeXt weights from scratch failed.

Failures and hangs:

- A dead compute daemon made every later
  [`collect()`](https://belian-earth.github.io/garry/reference/collect.md)
  hang; runs now fail fast with a `garry_pool_error`.
- A failed writer close (a full disk at the final flush) reported
  success.
- A failed write left a half-written file at the destination.
- `write_tif(cog = TRUE)` on grouped datasets overwrote files and leaked
  temporaries; `{group}` in a directory component failed.
- Integer overflows in the composite route and the chunk-snapping LCM
  aborted large plans.
- [`plan_draw()`](https://belian-earth.github.io/garry/reference/plan_draw.md)
  was exponential in shared subgraphs.
- Distributed runs drew their run id from the user’s RNG stream.
- The cgroup memory probe ignored ancestor limits and counted page cache
  as used, throttling confined runs to one task at a time.
