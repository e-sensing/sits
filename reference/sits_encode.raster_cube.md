# Encode a regular raster cube

Encodes a regular raster data cube using a pre-trained deep learning
encoder returned by
[`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md).
This method is dispatched when `data` is a tibble of class
`"raster_cube"`.

The output is an embeddings cube with the same tiling as the input cube.
Each tile is written as a multiband raster, where each band corresponds
to one embedding dimension produced by the encoder.

## Usage

``` r
# S3 method for class 'raster_cube'
sits_encode(
  data,
  encoder,
  ...,
  roi = NULL,
  impute_fn = impute_linear(),
  start_date = NULL,
  end_date = NULL,
  memsize = 8L,
  multicores = 2L,
  threads = NULL,
  gpu_memory = 4L,
  batch_size = 1000L * gpu_memory,
  block_size = NULL,
  output_dir,
  verbose = FALSE,
  progress = TRUE
)
```

## Arguments

- data:

  Regular raster data cube to be encoded (tibble of class
  `"raster_cube"`).

- encoder:

  Encoder closure returned by
  [`sits_pre_train`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  (class `"sits_encoder"`).

- ...:

  Additional arguments passed to lower-level encoding routines.

- roi:

  Optional region of interest used to restrict processing. It may be
  provided as: (1) a path to a polygon shapefile; (2) an `sf` object
  with `POLYGON` or `MULTIPOLYGON` geometry; (3) a named bounding box
  vector in WGS84 with `xmin`, `xmax`, `ymin`, `ymax`; or (4) a named
  lon/lat bounding box vector with `lon_min`, `lon_max`, `lat_min`,
  `lat_max`.

- impute_fn:

  Imputation function used to interpolate missing values in each pixel
  time series (default:
  [`impute_linear`](https://e-sensing.github.io/sits/reference/impute_linear.md)).

- start_date:

  Optional start date for temporal filtering (YYYY-MM-DD). Defaults to
  the cube start date.

- end_date:

  Optional end date for temporal filtering (YYYY-MM-DD). Defaults to the
  cube end date.

- memsize:

  Integer. Memory available for processing in GB (minimum 1).

- multicores:

  Integer. Number of CPU cores used for processing (minimum 1).

- threads:

  Integer, or NULL. Number of torch threads in this process (NULL uses
  the available CPUs). Ignored when torch has no OpenMP (macOS).

- gpu_memory:

  Integer. GPU memory available for encoding in GB (minimum 1).

- batch_size:

  Integer. Batch size used when encoding on GPU.

- block_size:

  Integer. Size of the block read and written by each worker. An named
  vector with `c(nrows, ncols)`. Default is `NULL`, which computes an
  optimal block size from `memsize`, `multicores` and the internal block
  size of the raster files.

- output_dir:

  Directory where output files will be written.

- verbose:

  Logical. If `TRUE`, print processing time information.

- progress:

  Logical. If `TRUE`, show a progress bar.

## Value

An embeddings cube (tibble of class `"embeddings_cube"`) written to
`output_dir`, with one multiband raster per tile date.

## Note

The `roi` parameter restricts processing to a spatial subset of the
cube. If provided, tiles are spatially filtered and blocks outside the
ROI are skipped.

The `impute_fn` parameter defines a one-dimensional function used to
interpolate missing values. By default,
[`impute_linear`](https://e-sensing.github.io/sits/reference/impute_linear.md)
is used, but custom functions may be provided.

The `memsize` and `multicores` parameters are used to determine an
optimal block size and safe parallelism level. When GPU encoding is
available and supported by the encoder, `gpu_memory` and `batch_size`
influence how predictor matrices are partitioned for GPU execution.

Parameter `block_size` overrides the block partitioning that `sits`
computes automatically. It is intended for experienced users. The
default `NULL` is appropriate in nearly all cases.

The parameter `batch_size` defines the size of the matrix (measured in
number of rows) which is sent to the GPU in each forward pass. This is
what bounds the GPU memory used: a data cube block is read and written
as a whole, but is sent to the model in slices of `batch_size` rows, so
that only the activations of one slice are held in the graphics card at
a time.

Do not confuse this parameter with the `batch_size` used to train a
model, which is much smaller. Values in the order of `2^15` are a good
starting point; larger values increase throughput at the cost of GPU
memory. If the requested value does not fit, `sits` splits it and
retries, reporting a warning.

It is recommended to leave at least 1 GB of free GPU memory to
accommodate model and runtime overhead. On systems with unified CPU/GPU
memory (e.g., Apple M-series), conservative settings for `gpu_memory`
and `batch_size` may be required to avoid memory contention.

## Author

Alexandre Assuncao, <alexcarssuncao@gmail.com>

Rolf Simoes, <rolfsimoes@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    # Create a regular cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )

    # Pre-train an encoder and encode a cube
    enc <- sits_pre_train(
        samples = samples_modis_ndvi,
        rl_method = sits_ssl_mae(mask_ratio = 0.5)
    )
    emb_cube <- sits_encode(
        data = cube,
        encoder = enc,
        output_dir = tempdir(),
    )
    plot(emb_cube)
}
```
