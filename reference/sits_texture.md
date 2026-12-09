# Apply a set of texture measures on a data cube.

A set of texture measures based on the Grey Level Co-occurrence Matrix
(GLCM) described by Haralick. Our implementation follows the guidelines
and equations described by Hall-Beyer (both are referenced below).

With a GPU that torch can use (CUDA or MPS), each block runs with torch
on the GPU; otherwise it runs with the C++ code. Set the environment
variable `SITS_FORCE_CPU=TRUE` to use the C++ code on a GPU machine.

The GPU computes in single precision (float32). Where a window is nearly
uniform and its values are far from the mean of the block,
`glcm_variance`, `glcm_std` and `glcm_correlation` can differ by a few
percent from the C++ code, which computes in double precision; set
`SITS_FORCE_CPU=TRUE` when these values must be exact.

## Usage

``` r
sits_texture(cube, ...)

# S3 method for class 'raster_cube'
sits_texture(
  cube,
  ...,
  window_size = 3L,
  angles = 0,
  memsize = 8L,
  multicores = NULL,
  gpu_memsize = 4L,
  block_size = NULL,
  min_value = -1,
  max_value = 1,
  output_dir,
  progress = TRUE
)

# S3 method for class 'derived_cube'
sits_texture(cube, ...)

# Default S3 method
sits_texture(cube, ...)
```

## Arguments

- cube:

  Valid sits cube

- ...:

  GLCM function (see details).

- window_size:

  An odd number representing the size of the sliding window (at least
  3).

- angles:

  The direction angles in radians related to the central pixel and its
  neighbor (See details). Default is 0.

- memsize:

  Memory available for processing in GB (integer, min = 1, max = 16384,
  default = 8).

- multicores:

  Number of workers (integer, min = 1, max = 2048, or NULL to use the
  open cluster; see details).

- gpu_memsize:

  Memory available in GPU in GB (default = 4).

- block_size:

  Size of the block read and written by each worker, a named vector with
  `c(nrows, ncols)`. Default is `NULL`, which computes the block size
  from the memory (see details).

- min_value:

  Value of the lowest grey level (default = -1).

- max_value:

  Value of the highest grey level (default = 1).

- output_dir:

  Directory where files will be saved.

- progress:

  Show progress bar?

## Value

A sits cube with new bands, produced according to the requested measure.
The bands are written as `FLT4S`, with the measure computed on grey
levels from 0 to 1000.

## Details

The spatial relation between the central pixel and its neighbor is
expressed in radians values, where: \#'

- `0`: corresponds to the neighbor on right-side

- `pi/4`: corresponds to the neighbor on the top-right diagonals

- `pi/2`: corresponds to the neighbor on above

- `3*pi/4`: corresponds to the neighbor on the top-left diagonals

Our implementation relies on a symmetric co-occurrence matrix, which
considers the opposite directions of an angle. For example, the neighbor
pixels based on `0` angle rely on the left and right direction; the
neighbor pixels of `pi/2` are above and below the central pixel, and so
on. If more than one angle is provided, we compute their average.

`memsize` and, on the GPU, `gpu_memsize` limit the workers and the block
size; the call itself takes about 2 GB of `memsize`. A warning tells
when they allow fewer workers than asked. An open cluster is limited to
`multicores` workers, never enlarged; `multicores = NULL` uses the open
cluster, or 2 workers.

The argument of each GLCM function is binned to grey levels between
`min_value` and `max_value`, and values outside are cut to them. Use the
same range in every call whose textures are compared, as those of the
training samples and of the cube to classify.

## Available texture functions

- `glcm_contrast()`: measures the contrast or the amount of local
  variations present in an image. Low contrast values indicate regions
  with low spatial frequency.

- `glcm_homogeneity()`: also known as the Inverse Difference Moment, it
  measures image homogeneity by assuming larger values for smaller gray
  tone differences in pair elements.

- `glcm_asm()`: the Angular Second Moment (ASM) measures textural
  uniformity. High ASM values indicate a constant or a periodic form in
  the window values.

- `glcm_energy()`: measures textural uniformity. Energy is defined as
  the square root of the ASM.

- `glcm_mean()`: measures the mean of the probability of co-occurrence
  of specific pixel values within the neighborhood.

- `glcm_variance()`: measures the heterogeneity and is strongly
  correlated to first order statistical variables such as standard
  deviation. Variance values increase as the gray-level values deviate
  from their mean.

- `glcm_std()`: measures the heterogeneity and is strongly correlated to
  first order statistical variables such as standard deviation. STD is
  defined as the square root of the variance.

- `glcm_correlation()`: measures the gray-tone linear dependencies of
  the image. Low correlation values indicate homogeneous region edges.

## References

Robert M. Haralick, K. Shanmugam, Its'Hak Dinstein, "Textural Features
for Image Classification", IEEE Transactions on Systems, Man, and
Cybernetics, SMC-3, 6, 610-621, 1973,
[doi:10.1109/TSMC.1973.4309314](https://doi.org/10.1109/TSMC.1973.4309314)
.

Hall-Beyer, M., "GLCM Texture Tutorial", 2007,
[doi:10.13140/RG.2.2.12424.21767](https://doi.org/10.13140/RG.2.2.12424.21767)
.

Hall-Beyer, M., "Practical guidelines for choosing GLCM textures to use
in landscape classification tasks over a range of moderate spatial
scales", International Journal of Remote Sensing, 38, 1312–1338, 2017,
[doi:10.1080/01431161.2016.1278314](https://doi.org/10.1080/01431161.2016.1278314)
.

A. Baraldi and F. Panniggiani, "An investigation of the textural
characteristics associated with gray level co-occurrence matrix
statistical parameters," IEEE Transactions on Geoscience and Remote
Sensing, 33, 2, 293-304, 1995,
[doi:10.1109/TGRS.1995.8746010](https://doi.org/10.1109/TGRS.1995.8746010)
.

Shokr, M. E., "Evaluation of second-order texture parameters for sea ice
classification from radar images", J. Geophys. Res., 96, 10625–10640,
1991, [doi:10.1029/91JC00693](https://doi.org/10.1029/91JC00693) .

Peng Gong, Danielle J. Marceau, Philip J. Howarth, "A comparison of
spatial feature extraction algorithms for land-use classification with
SPOT HRV data", Remote Sensing of Environment, 40, 2, 1992, 137-151,
[doi:10.1016/0034-4257(92)90011-8](https://doi.org/10.1016/0034-4257%2892%2990011-8)
.

## See also

Other data cube transformation:
[`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md),
[`sits_mixture_model()`](https://e-sensing.github.io/sits/reference/sits_mixture_model.md),
[`sits_reduce()`](https://e-sensing.github.io/sits/reference/sits_reduce.md),
[`sits_select()`](https://e-sensing.github.io/sits/reference/sits_select.md)

## Author

Felipe Carvalho, <felipe.carvalho@inpe.br>

Felipe Carlos, <efelipecarlos@gmail.com>

Rolf Simoes, <rolf.simoes@inpe.br>

Gilberto Camara, <gilberto.camara@inpe.br>

Alexandre Assuncao, <alexcarssuncao@gmail.com>

## Examples

``` r
if (sits_run_examples()) {
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )

    # Compute the NDVI variance
    cube_texture <- sits_texture(
        cube = cube,
        NDVIVAR = glcm_variance(NDVI),
        window_size = 5,
        output_dir = tempdir()
    )
}
```
