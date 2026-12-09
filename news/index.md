# Changelog

## What’s new in SITS version 2.0.0

CRAN release: 2026-12-07

Version 2.0.0 is a major release. It introduces self-supervised learning
and embeddings for satellite image time series, a GPU-accelerated
`torch` classification and encoding pipeline, a raster-first
object-based (OBIA) workflow, new data sources and collections, and a
set of breaking changes that remove deprecated functions. The highlights
below are grouped by theme.

#### Self-supervised learning and embeddings

- Add
  [`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  to run self-supervised pre-training of deep learning encoders for
  Earth observation data
- Add
  [`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md)
  to encode time series or raster data cubes into embeddings using a
  pre-trained encoder
- Add
  [`sits_ssl_vicreg()`](https://e-sensing.github.io/sits/reference/sits_ssl_vicreg.md):
  self-supervised VICReg pre-training with time-warping augmentation
- Add
  [`sits_ssl_mae()`](https://e-sensing.github.io/sits/reference/sits_ssl_mae.md):
  self-supervised pre-training with a Masked Autoencoder (MAE)
- Add
  [`sits_ssl_lejepa()`](https://e-sensing.github.io/sits/reference/sits_ssl_lejepa.md):
  self-supervised LeJEPA (Lean Joint-Embedding Predictive Architecture)
  pre-training with resampling augmentation
- Add
  [`sits_ssl_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_ssl_barlow_twins.md):
  self-supervised Barlow Twins pre-training with resampling augmentation
- Add
  [`sits_barlow_twins()`](https://e-sensing.github.io/sits/reference/sits_barlow_twins.md):
  encoder for image time series trained with the Barlow Twins loss
- Add
  [`sits_contrastive_learning()`](https://e-sensing.github.io/sits/reference/sits_contrastive_learning.md):
  supervised contrastive (SupCon) pre-training of `sits` encoders
- Add
  [`plot.embeddings()`](https://e-sensing.github.io/sits/reference/plot.embeddings.md)
  method with PCA and t-SNE visualization modes
- Add support for embeddings in SOM (self-organizing maps)
- Add `embeddings_examples` demo demonstrating the embedding algorithms

#### GPU acceleration and parallel processing

- Add a `torch` dataset/dataloader GPU pipeline for
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  and
  [`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md)
  raster workflows, with substantial performance gains.
- Classify all tiles of a cube on the GPU with one `torch` dataloader,
  so its workers start once per
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  call, and merge each tile as soon as its last block is written.
- Use `torch` by default in
  [`sits_smooth()`](https://e-sensing.github.io/sits/reference/sits_smooth.md),
  with automatic C++ fallback
- Add `SITS_FORCE_CPU` environment flag to run training, classification
  and other pipelines on the CPU
- Add `SITS_DEBUG` environment flag to run every function in the main
  process
- Add
  [`sits_parallel()`](https://e-sensing.github.io/sits/reference/sits_parallel.md)
  to start, restart, stop, or query a persistent parallel cluster, for
  large-scale operational use
- Improve parallel error reporting
- Skip NA pixels during ML inference in `.classify_tile` for better
  performance
- Limit the `torch` threads to the CPUs of the process cgroup, or to the
  new `threads` argument of
  [`sits_train()`](https://e-sensing.github.io/sits/reference/sits_train.md),
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  and
  [`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md);
  not on macOS, where `torch` has no OpenMP and keeps its first thread
  count
- Unify the normalization of the CPU and GPU pipelines; a few GPU
  probabilities change in the fourth decimal place
- Run
  [`sits_texture()`](https://e-sensing.github.io/sits/reference/sits_texture.md)
  on a CUDA or MPS GPU, with C++ on the CPU
- Size the workers and blocks of
  [`sits_texture()`](https://e-sensing.github.io/sits/reference/sits_texture.md)
  by `memsize` and the new `gpu_memsize`, or set the block with the new
  `block_size`

#### New classification model

- Add
  [`sits_lstm_fcn()`](https://e-sensing.github.io/sits/reference/sits_lstm_fcn.md),
  a Long Short-Term Memory Fully Convolutional Network model

#### Object-based (OBIA) and vector-cube processing

- Implement a raster-based segment classification workflow for OBIA
- Update
  [`sits_label_classification()`](https://e-sensing.github.io/sits/reference/sits_label_classification.md)
  to comply with the new OBIA workflow, including the parameter
  `label_method` to select a method for finding the class of a segment.
- Add segment-based Bayesian smoothing for OBIA processing
- Add segment-based
  [`sits_variance()`](https://e-sensing.github.io/sits/reference/sits_variance.md)
  and
  [`sits_uncertainty()`](https://e-sensing.github.io/sits/reference/sits_uncertainty.md)
  for vector cubes, with
  [`plot()`](https://e-sensing.github.io/sits/reference/plot.md) and
  [`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)
  methods

#### Reclassification

- Extend
  [`sits_reclassify()`](https://e-sensing.github.io/sits/reference/sits_reclassify.md)
  to support probability cubes (`probs_cube`)
- Add support for multiple masked tiles in
  [`sits_reclassify()`](https://e-sensing.github.io/sits/reference/sits_reclassify.md)
- Add a `resampling` argument to
  [`sits_reclassify()`](https://e-sensing.github.io/sits/reference/sits_reclassify.md)
  and warp with the exact transformation in `.gdal_merge_into()`

#### Visualization

- Add
  [`sits_sankey()`](https://e-sensing.github.io/sits/reference/sits_sankey.md)
  to plot pixel-wise class trajectories from multi-temporal classified
  cubes as a Sankey (alluvial) diagram

#### New data sources and collections

- Add AlphaEarth (AEF) as a data source
- Add
  [`sits_from_hf()`](https://e-sensing.github.io/sits/reference/sits_from_hf.md)
  to read data cubes, samples and models shared on HuggingFace
- Add
  [`sits_to_hf()`](https://e-sensing.github.io/sits/reference/sits_to_hf.md)
  and
  [`sits_config_to_hf()`](https://e-sensing.github.io/sits/reference/sits_config_to_hf.md)
  to prepare collection definition for HuggingFace
- Add support for the Amazonia-1 and GLAD image collections in the
  Brazil Data Cube (BDC)
- Add support for the `SENTINEL-1-GRD` collection in CDSE
- Add support for a specific regularization strategy for the BDC
  `LANDSAT-2M` cube

#### Sampling

- Add
  [`sits_sample()`](https://e-sensing.github.io/sits/reference/sits_sample.md)
  for sampling from EO data cubes
- Add `min_samples_class` parameter to
  [`sits_sample()`](https://e-sensing.github.io/sits/reference/sits_sample.md)
  to set a minimum number of samples per class, overriding `frac` when
  it yields fewer samples
- Add `seed` parameter to
  [`sits_sample()`](https://e-sensing.github.io/sits/reference/sits_sample.md)
  for reproducible samples
- Add point-in-polygon sampling using `terra` and `sf` spatial indexing
- Add
  [`sits_sf_to_tibble()`](https://e-sensing.github.io/sits/reference/sits_sf_to_tibble.md)
  to convert `sf` objects to `sits` tibbles
- Improve
  [`sits_stratified_sampling()`](https://e-sensing.github.io/sits/reference/sits_stratified_sampling.md),
  including vector-cube sampling and label handling
- Add class weights support in the Random Forest model

#### `sits_merge()` improvements

- Add duplicate band/date conflict detection in
  [`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md)
- Refactor the merge timeline strategy to enforce symmetric interleaving
- Restrict support to irregular cubes
- Fix file ids of merged local cubes
- Make
  [`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md)
  give one result in any order
- Pair interleaved dates by the earlier date
- Keep the common tiles, with a warning

#### Random numbers

- Make an integer `seed` give the same result as `set.seed(seed)` before
  the call
- Draw random numbers from a L’Ecuyer-CMRG stream per call and a
  substream per parallel job, so results repeat with `seed` or
  [`set.seed()`](https://rdrr.io/r/base/Random.html) whatever
  `multicores` and `memsize`
- Fix
  [`sits_stratified_sampling()`](https://e-sensing.github.io/sits/reference/sits_stratified_sampling.md):
  every chunk of a tile drew the same cell offsets; each chunk now gets
  its own seed
- [`sits_stratified_sampling()`](https://e-sensing.github.io/sits/reference/sits_stratified_sampling.md)
  cuts the tiles in chunks of whole file blocks about 1024 pixels on a
  side, so its result does not depend on `multicores` and `memsize`

#### Breaking changes and removals

- Remove the time-series filter functions (`sits_filters()`, Whittaker
  and Savitzky-Golay)
- Remove the deprecated `sits_impute()`, `sits_mgrs_to_roi()`, and
  `sits_roi_to_mgrs()` functions
- Deprecate `distance = "dtw"` in
  [`sits_som_map()`](https://e-sensing.github.io/sits/reference/sits_som_map.md);
  the default distance is now `"euclidean"`
- Add deprecation messages for vector-cube-specific
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md),
  labeling, and reclassify S3 methods
- Remove the `CDSE-OS` source, its `SENTINEL-1-RTC` collection, and the
  OData API used to access it. Sentinel-1 is now available from `CDSE`
  through the `SENTINEL-1-GRD` collection. `SENTINEL-1-RTC` remains
  available in `MPC` and `DEAFRICA`

#### Bug fixes and other improvements

- Fix layer name handling in `sits_summary()`
- Fix the GDAL version check
- Add fault tolerance to
  [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
- Fix
  [`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md)
  download for Sentinel-1 imagery
- Fix the `hls_cube` class for HLS cubes from MPC
- Fix token generation and renewal in
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
- Replace `Rf_error` with `Rcpp::stop` in C++ code
- Fix stack call error without `.check_set_caller()`
- Fix
  [`sits_formula_linear()`](https://e-sensing.github.io/sits/reference/sits_formula_linear.md)
  and
  [`sits_formula_logref()`](https://e-sensing.github.io/sits/reference/sits_formula_logref.md),
  so that an SVM model no longer keeps its training samples
- Fix flooded STAC requests to CDSE
- Fix stale MPC SAS token reaching `gdalwarp` in long-running
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  jobs on Sentinel-1 (SAR) cubes
- Fix
  [`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md)
  for BDC: the personal token comes from `BDC_ACCESS_KEY`; without it, a
  message is shown until 2027-01-04 and an error from that date
- Fix the recovery of a dead parallel worker, so that its job runs again
  on a new worker with the same setup
- Fix the grid of
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md):
  gdalcubes and `gdalwarp` now use cells on multiples of `res`
- Reduce the size of trained models, which no longer grows with the
  number of training samples
- Fix the extent of the files that
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  and
  [`sits_encode()`](https://e-sensing.github.io/sits/reference/sits_encode.md)
  write on a GPU
- Fix
  [`sits_model_export()`](https://e-sensing.github.io/sits/reference/sits_model_export.md)
  for LightGBM models
- Stop
  [`sits_pre_train()`](https://e-sensing.github.io/sits/reference/sits_pre_train.md)
  when the training set is smaller than `batch_size`
- Fix
  [`sits_confidence_sampling()`](https://e-sensing.github.io/sits/reference/sits_confidence_sampling.md):
  every label took its samples from the probabilities of the first label
- Fix the warning of
  [`sits_confidence_sampling()`](https://e-sensing.github.io/sits/reference/sits_confidence_sampling.md),
  which showed `%s` in place of its values
- Fix
  [`sits_cluster_clean()`](https://e-sensing.github.io/sits/reference/sits_cluster_clean.md),
  which paired clusters with the wrong label when the samples were not
  sorted
- Fix
  [`sits_tuning()`](https://e-sensing.github.io/sits/reference/sits_tuning.md),
  whose result with a seed changed with `multicores`
- Make the C++
  [`sits_texture()`](https://e-sensing.github.io/sits/reference/sits_texture.md)
  faster and fix its failure for the angle `3*pi/4`
- Keep
  [`sits_texture()`](https://e-sensing.github.io/sits/reference/sits_texture.md)
  inside `memsize`
- Mirror the tile border of the C++
  [`sits_smooth()`](https://e-sensing.github.io/sits/reference/sits_smooth.md)
  as the `torch` one does, so both give the same border pixels
- Write the bands of
  [`sits_texture()`](https://e-sensing.github.io/sits/reference/sits_texture.md)
  with their values, which were read back times 0.0001, and add
  `min_value` and `max_value` to set its grey levels
- Show the recovery message of
  [`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md)
  once per call, also when it runs on more than one worker
- Close the connection that the file check of a remote cube kept, which
  made R scripts end with status 1 (SIGPIPE), and open again a remote
  image that failed once

## What’s new in SITS version 1.5

#### New features in SITS version 1.5.4

- Fix bug in `sits_summary()` in obtaining the variance summary with
  multiple tiles
- Add new plot type in
  [`sits_accuracy()`](https://e-sensing.github.io/sits/reference/sits_accuracy.md)
  function (`"confusion_matrix"`)
- Add new `type` parameter in
  [`sits_accuracy()`](https://e-sensing.github.io/sits/reference/sits_accuracy.md)
  function for selecting plot type
- Improve `plot.som_evaluate_cluster` function to include a `legend`
  parameter
- Add new `sits_snic` segmentation function based on the
  [snic](https://cran.r-project.org/package=snic) package
- Add `pkgdown` [documentation
  website](https://e-sensing.github.io/sits/) for the `sits` package
- Add new imputation functions:
  [`impute_mean()`](https://e-sensing.github.io/sits/reference/impute_mean.md),
  [`impute_median()`](https://e-sensing.github.io/sits/reference/impute_median.md),
  and
  [`impute_mean_window()`](https://e-sensing.github.io/sits/reference/impute_mean_window.md)
- Improve validation messages in the
  [`sits_accuracy()`](https://e-sensing.github.io/sits/reference/sits_accuracy.md)
  function
- Add `sits_labels<-` support for `probs_vector_cube` and
  `probs_class_cube`
- Extend the
  [`sits_colors_qgis()`](https://e-sensing.github.io/sits/reference/sits_colors_qgis.md)
  function to export `sits` color palettes to QGIS for vector cubes
- Fix area calculations in `sits_summary()`
- Add `res` parameter to the
  [`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md)
  function to allow generating mosaics at different resolutions

#### Hotfix version 1.5.3-1

- Replace `arma::is_finite` with `std::isfinite`

#### Hotfix version 1.5.3-1

- Improve documentation for `sits_labels`
- Improve documentation for `sits_train`
- Improve documentation of `roi` parameter in `sits_mosaic` and
  `sits_plot`
- Improve `sits_accuracy` messages when results are empty
- Update `TAE` implementation to make better use of embeddings
- Fix MPC token management in `sits_cube_copy`
- Fix error in message for missing colors
- Fix division by zero error in `sits_texture`
- Add `res` parameter in `sits_mosaic`

#### New features in SITS version 1.5.3

- Introduce a Python API for SITS (pysits)
- New version of the documentation on code and sitsbook
- Implement SAR texture measures based on co-occurrence matrices
- Refactor MPC token generation
- Introduce `sits_roi_to_tiles` function
- Add support for HLS collection from MPC
- Support for TERRASCOPE products WORLD COVER and WORLD CEREAL
- Support for Open Geo Hub Harmonized Landsat collection
- Review
  [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
  implementation
- Improvements in
  [`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md)
- Fix
  [`sits_clean()`](https://e-sensing.github.io/sits/reference/sits_clean.md)
  multicores operations
- Add WebGL as default engine in
  [`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)
  using `leafgl`
- Review CDSE implementation to support OpenSearch and STAC endpoints
- Improve speed in `sits_summary()` and `sits_stratified sampling`
- Fix problems in
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
- Include label parameter on
  [`sits_select()`](https://e-sensing.github.io/sits/reference/sits_select.md)
- General bug fixes

#### New features in SITS version 1.5.2

- Include `exclusion_mask` parameter in
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  and
  [`sits_smooth()`](https://e-sensing.github.io/sits/reference/sits_smooth.md)
- Support classification data cubes with NA values
- Support for multiple tiling system in
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md),
  including MGRS and Brazil Data Cube grids
- Review
  [`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md)
  implementation to better handle multiple scenario cases
- Support `roi` when plotting data cubes
- Refactor
  [`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md)
  to improve timeout handling and efficiency
- Include filtering by tiles in regularization operation
- Include start and end dates for each collection in
  [`sits_list_collections()`](https://e-sensing.github.io/sits/reference/sits_list_collections.md)
- Add support to `SpatExtent` object from terra as `roi` in
  [`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md)
- Update `crs` usage in
  [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
  to support WKT
- Implement Sakoe-Chiba approximation for DTW algorithm
- Support for tmap version 4.0
- Enhance performance and usability in visualization functions
- Enhance
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  performance with segments classification
- Support for interactive visualization with SOM samples
- General bug fixes

#### New features in SITS version 1.5.1

- Support for ESA World Cover map
- Support for Digital Earth Australia products
- Support for Digital Earth Africa geomedian products
- Support for PLANET Mosaic products
- Improve .netrc access to Harmonized Landsat-Sentinel cubes
- Use ROI to cut data cube after mosaic operation
- Support for raster and vector classification using DEM as base cubes
- Convert from ‘httr’ package to ‘httr2’ package
- Remove deprecated class to purrr::map_dfc, purrr::map_dfr and similar
- Fix tuning for torch models
- Add geometry validation when extracting time series
- Add multicores processing support for active learning sampling methods
- Remove tapply from `.reg_cube_split_assets()` for R 4.X compatibility
- Fix
  [`sits_merge()`](https://e-sensing.github.io/sits/reference/sits_merge.md)
  function that was not merging `SAR` and `OPTICAL` cubes
- Rename n_input_pixels back to input_pixels for compatibility with
  models trained in old versions of the package
- Fix torch usage in Apple M3
- Fix date parameter usage in
  [`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)
- Improve [`plot()`](https://e-sensing.github.io/sits/reference/plot.md)
  performance using raster overviews

#### New features in SITS version 1.5.0

- Support for SENTINEL-1-RTC and SENTINEL-2-L2A in CDSE
- Include support for DEA products SENTINEL-1-RTC, LS5-SR, LS7-SR,
  LS9-SR, ALOS-PALSAR-MOSAIC, NDVI ANOMALY, DAILY CHIRPS, MONTHLY CHIRPS
  and DEM-30
- Support for Sentinel-1 GRD and RTC collections from Planetary Computer
- Include parameter tile to select data from Sentinel-1 (MPC)
- Include parameter tile to select data from Sentinel-1 and Sentinel-2
  (DEAFRICA)
- Include parameter tile to select data from HLS collections
- Improved support for GPU-based classification of deep learning models
- Support for non-normalized derived indexes
- Support for shapefiles as ROI in
  [`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md)
- Fix inconsistencies in HLS scale factors
- New function to obtain ROI based on MGRS tiles
- Add support for uncertainty cubes in
  [`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md)
- Improve performance of
  [`sits_segment()`](https://e-sensing.github.io/sits/reference/sits_segment.md)
  using chunk parallelization
- Include uncertainty measures for vector probability cubes
- New
  [`sits_clean()`](https://e-sensing.github.io/sits/reference/sits_clean.md)
  function to improve classified maps
- New functions
  [`sits_sampling_design()`](https://e-sensing.github.io/sits/reference/sits_sampling_design.md)
  and
  [`sits_stratified_sampling()`](https://e-sensing.github.io/sits/reference/sits_stratified_sampling.md)
- New
  [`sits_reduce()`](https://e-sensing.github.io/sits/reference/sits_reduce.md)
  function
- Include `dtw` distance when building SOM maps

## What’s new in SITS version 1.4

#### Hotfix version 1.4.2-3

- Fix font download in package initialization

#### Hotfix version 1.4.2-2

- Fix integer overflow bug in
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  segments

#### Hotfix version 1.4.2-1

- Fix crs bug in
  [`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md)
- Update file name in clean feature
- Fix time series extraction bug with segments
- Fix examples

#### New features in SITS version 1.4.2

- Support for vector data cubes, including visualisation
- Object-based time series analysis using spatio-temporal segmentation
- Improved support for GPU usage when running deep learning algorithms
- New function to clean values by modal filter in classified images
- Added experimental support for Sentinel-1 images available on MPC
- Summary function now includes cloud cover information
- General bug fixes

#### New features in SITS version 1.4.1

- Updated access to collections in Brazil Data Cube, HLS, and AWS
- Corrected errors in labelling of classified cubes
- Created a factory of functions for segmentation

#### New features in SITS version 1.4.0

- New function for image segmentation based on `supercells` package
- New version of
  [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
  to extract average values of time series based on segments
- Support for Harmonized Landsat Sentinel (HLS) collections from NASA
- Support for probability cubes and uncertainty cubes in
  [`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)
- New [`summary()`](https://rdrr.io/r/base/summary.html) function to
  show details of data cubes and time series tibbles
- General big fixes

## What’s new in SITS version 1.3

#### New features in SITS version 1.3.0

- Remove NOTES and WARNINGS pointed out by CRAN
- New
  [`sits_mosaic()`](https://e-sensing.github.io/sits/reference/sits_mosaic.md)
  function for improving visualization of large data sets
- Add support to cubes with no cloud coverage information in
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
- Improve
  [`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md)
  for downloading data from the internet
- Tested and validated GPU support for deep learning models in `sits`
- Added multithread support for deep learning models in
  [`sits_train()`](https://e-sensing.github.io/sits/reference/sits_train.md)
- Improve
  [`sits_combine_predictions()`](https://e-sensing.github.io/sits/reference/sits_combine_predictions.md)
- Remove dependencies on `data.table` package
- Organize and clean internal APIs
- General bug fixes

## What’s new in SITS version 1.2

#### Hotfix version 1.2.0-4

- Fix `.raster_file_blocksize.terra()` bug (issue
  [\#918](https://github.com/e-sensing/sits/issues/918))

#### Hotfix version 1.2.0-3

- Fix `stars` proxy bug (issue
  [\#902](https://github.com/e-sensing/sits/issues/902))
- Fix `purrr` cross deprecation
- Fix `ggplot2` aes_string deprecation

#### Hotfix version 1.2.0-2

- Fix `tibble` subsetting bug (issue
  [\#893](https://github.com/e-sensing/sits/issues/893))

#### Hotfix version 1.2.0-1

- Fix
  [`sits_som_clean_samples()`](https://e-sensing.github.io/sits/reference/sits_som_clean_samples.md)
  bug (issue [\#890](https://github.com/e-sensing/sits/issues/890))

#### New features in SITS version 1.2.0

- [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
  can be used to retrieve samples in classified cube
- Support for mixture models
  ([`sits_mixture_model()`](https://e-sensing.github.io/sits/reference/sits_mixture_model.md))
- Joining cubes in a mosaic (`sits_mosaic_cubes()`)
- Extract the trained ML model (`sits_model()`)
- Downloading and copying data cubes
  ([`sits_cube_copy()`](https://e-sensing.github.io/sits/reference/sits_cube_copy.md))
- Combine prediction by average and entropy
  ([`sits_combine_predictions()`](https://e-sensing.github.io/sits/reference/sits_combine_predictions.md))
- Significant performance improvement when working with COG files
- Allow plot of confusion matrix (`sits_plot`)
- Support for operations on CLOUD band in
  [`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md)
- Bug fixes and internal re-engineering for better code maintenance

## What’s new in SITS version 1.1

#### Hotfix version 1.1.0-8

- Fix support to BDC cubes in
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  (issue [\#848](https://github.com/e-sensing/sits/issues/848))
- Fix support to classified_image cubes in `sits_labels()<-` (issue
  [\#846](https://github.com/e-sensing/sits/issues/846))

#### Hotfix version 1.1.0-7

- Fix out of memory error in
  [`sits_label_classification()`](https://e-sensing.github.io/sits/reference/sits_label_classification.md)
  and
  [`sits_smooth()`](https://e-sensing.github.io/sits/reference/sits_smooth.md)
  (issue [\#850](https://github.com/e-sensing/sits/issues/850))

#### Hotfix version 1.1.0-6

- Fix resume feature in
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  on BDC cubes (issue
  [\#844](https://github.com/e-sensing/sits/issues/844))

#### Hotfix version 1.1.0-5

- Fix bound box issue in image blocks produced by
  [`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md)

#### Hotfix version 1.1.0-4

- Fix MPC cube time expiration bug

#### Hotfix version 1.1.0-3

- Fix bound box issue in image blocks produced by
  [`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md)

#### Hotfix version 1.1.0-2

- Improve sits_values() function (issue
  [\#810](https://github.com/e-sensing/sits/issues/810))
- Fix sits_reduce_imbalance() function (issue
  [\#809](https://github.com/e-sensing/sits/issues/809))

#### Hotfix version 1.1.0-1

- Fix sits_accuracy() function (issue
  [\#807](https://github.com/e-sensing/sits/issues/807))

#### New features in SITS version 1.1.0

- Introduced support to kernel functions in `sits_apply`
- Introduced new function `sits_mixture_model` for spectral mixture
  analysis
- Support for the Swiss Data Cube
- Support for mosaic visualization in `sits_view`
- Introduced new function `sits_as_sf` to convert sits objects to sf
- Export images as COG in `sits_regularize`
- Add `roi` parameter in `sits_regularize` function
- Add `crs` parameter in `sits_get_data`
- Change Microsoft Planetary Computer source name to `"MPC"`
- Fix several bugs and improve performance

## What’s new in SITS version 1.0

#### New features in SITS version 1.0.0

- Available on CRAN.
- Hotfix to improve `sits_whittaker()` function to process cube.
- Update documentation to match CRAN standards

## What’s new in SITS version 0.17

#### New features in SITS version 0.17.0

- Introduced new classifier model
  [`sits_lighttae()`](https://e-sensing.github.io/sits/reference/sits_lighttae.md)
  (Lightweight Temporal Self-Attention)
- Introduced
  [`sits_uncertainty_sampling()`](https://e-sensing.github.io/sits/reference/sits_uncertainty_sampling.md)
  for active learning
- Introduced `sits_confidence_samples()` for semi-supervised learning
- Introduced
  [`sits_geo_dist()`](https://e-sensing.github.io/sits/reference/sits_geo_dist.md)
  to generate samples-samples and samples-predicted plot
- Introduced
  [`sits_tuning()`](https://e-sensing.github.io/sits/reference/sits_tuning.md)
  for random search of machine learning parameters
- Introduced
  [`sits_reduce_imbalance()`](https://e-sensing.github.io/sits/reference/sits_reduce_imbalance.md)
  function to balance class samples
- Introduced
  [`sits_as_sf()`](https://e-sensing.github.io/sits/reference/sits_as_sf.md)
  to convert a sits tibble to a sf object
- Support to `torchopt` deep learning optimizer package
- New types of
  [`sits_uncertainty()`](https://e-sensing.github.io/sits/reference/sits_uncertainty.md):
  `least` confidence and `margin` of confidence

#### Improvements in SITS version 0.17.0

- Implement parallel processing for
  [`sits_kfold_validate()`](https://e-sensing.github.io/sits/reference/sits_kfold_validate.md)
- Change `data` to `samples` in sits machine learning classifiers (NOTE:
  models trained in previous versions is no longer supported)
- Change deep learning functions to snake case
- Remove `file` parameter in
  [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
  function
- Update documentation
- Improve several internal functions performances
- Fix several bugs

## What’s new in SITS version 0.16

#### New features in SITS version 0.16.3

- reimplemented all deep learning functions using `torch` package and
  remove `keras` dependence
- Introduced `sits_TAE()` classification model
- Introduced
  [`sits_lightgbm()`](https://e-sensing.github.io/sits/reference/sits_lightgbm.md)
  classification model
- Simplified
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  parameters
- Improve
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  to reach production level quality
- Improve
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  to use C++ internal functions
- Include improved version of gdalcubes
- Improve
  [`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md)
  to open results cube
- Update [`plot()`](https://e-sensing.github.io/sits/reference/plot.md)
  parameters on raster cubes
- Support multi-tile for classified cube in
  [`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)

#### New features in SITS version 0.16.2

- Improve
  [`sits_get_data()`](https://e-sensing.github.io/sits/reference/sits_get_data.md)
  to accept tibbles
- Remove multiples progress bar from
  [`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md)
- Improve
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  to process in parallel by tiles, bands, and dates
- Improve
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  to check malformed files

#### New features in SITS version 0.16.1

- Update `AWS_NO_SIGN_REQUEST` environment variable
- Solved bug in `.gc_get_valid_interval()` function.
- Now `sits_regularize` has a fault tolerance system, so that if there
  is a processing error the function will delete the malformed files and
  create them again.
- `sits_regularize` function has a new parameter called `multithreads`.
- `sits_cube` function for `local cubes` has a new parameter called
  `multicores`.
- Print `F1 score` in `sits_kfold_validate` with more than 2 labels.

#### New features in SITS version 0.16.0-1

- hotfix
  [`sits_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.md)
  function to tolerate malformed paths from STAC service;

#### New features in SITS version 0.16.0

- Include
  [`sits_apply()`](https://e-sensing.github.io/sits/reference/sits_apply.md)
  function to generate new bands from existing ones;
- Improve
  [`sits_accuracy()`](https://e-sensing.github.io/sits/reference/sits_accuracy.md)
  function to work with multiple cubes;
- Add band parameter to
  [`sits_view()`](https://e-sensing.github.io/sits/reference/sits_view.md)
- Introduce
  [`sits_uncertainty()`](https://e-sensing.github.io/sits/reference/sits_uncertainty.md)
  function to provide uncertainty measure to probability maps;
- Improve
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  by taking least cloud cover by default method to compose images
- Bug fixes;

## What’s new in SITS version 0.15

#### New features in SITS version 0.15.1-1

- Fix bug in `sits_regularize` that generated images with artifacts
- Fix wrong *bbox* in `sits_cube` from STAC AWS Sentinel-2

#### New features in SITS version 0.15.1

- Update README.Rmd
- Support
  [`sits_timeline()`](https://e-sensing.github.io/sits/reference/sits_timeline.md)
  to sits model objects
- Update drone image
- Simplify `config_colors.yml` by removing palette names
- Temporary python files are being generated in the check
- Organize color handling in SITS
- Organize configuration files
- Improve preconditions in
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
- Compress external data with bzip2
- Update gdalcubes format files
- Update rstac version
- Check provided parameters in sits_regularize function
- Use default palette for SOM colors
- Remove `start_date` and `end_date` from validation csv file
- Use a default brewer palette to plot classified cube
- Improve package help pages
- Remove unused data sets
- Remove rarely used functions
- [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  is producing *Float64* images as output
- Full support for Microsoft Planetary Computing

#### New features in SITS version 0.15.0-4

- Change `gdalcubes_chunk_size` in “config.yml” to improve
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md).

#### New features in SITS version 0.15.0-3

- Fix bug in `.source_collection_access_test` to pass ellipsis to
  [`rstac::post_request`](https://brazil-data-cube.github.io/rstac/reference/request.html)
  function.

#### New features in SITS version 0.15.0-2

- Fix bug in `.source_collection_access_test` to pass ellipsis to
  [`rstac::post_request`](https://brazil-data-cube.github.io/rstac/reference/request.html)
  function.
- Update drone version

#### New features in SITS version 0.15.0-1

- Fix bug in `sits_plot`
- Fix bug in `sits_timeline` for cubes that do not have the same
  temporal extent.

#### New features in SITS version 0.15.0

- Support for regularization of collections in DEAFRICA and USGS
  improvement
- Collection `S2_10_16D_STK-1` removed from BDC source in config file
- Add a color for `NoClass` label improvement
- Change `mapview` to `leaflet` package
- Standardize cube creation parameters
- Remove `CLASSIFIED` and `PROBS` sources from config file
- Change minimal version requirement of `terra` package to 1.4-11
- Update
  [`sits_list_collections()`](https://e-sensing.github.io/sits/reference/sits_list_collections.md)
  to indicate open data collection
- Geographical visualization of samples
- Remove dependencies on packages `ptw`, `signal` and `MASS`
- Add support to `open_data` collections in config file
- Change default `output_dir` parameter
- Remove `sits_cube_clone()` function
- Plot RGB images from raster cubes
- Fixed error in
  [`sits_select()`](https://e-sensing.github.io/sits/reference/sits_select.md)
  for bands in raster cube
- Update examples in demo
- Support open data collections of DEAFRICA and AWS
- Support USGS STAC Landsat 8 catalog
- User can provide resampling method to
  [`sits_regularize()`](https://e-sensing.github.io/sits/reference/sits_regularize.md)
  function
- Add support to open data collections on ‘AWS’ source
- Remove `OPENDATA` source
- Update documentation
- Resolve ambiguity in “bands” parameter for data cubes
- Remove “sits_bands” assignment function
- Include “labels” information only on probs and labelled data cubes
- Remove `S2_10-1` BDC collection from config
- Other bug fixes

## What’s new in SITS version 0.14

#### New features in SITS version 0.14.1-1

- Bug in cube generated by sits_regularize() cannot have “CLOUD” band

#### New features in SITS version 0.14.1

- Implement new function
  [`sits_list_collections()`](https://e-sensing.github.io/sits/reference/sits_list_collections.md)
- Update gdalcubes parameters
- Implement `.source_bands_resampling()`
- Remove name from demo file
- Improve
  [`sits_som_clean_samples()`](https://e-sensing.github.io/sits/reference/sits_som_clean_samples.md)
  function
- Improve `sits_bands<-()` function
- Improve
  [`sits_select()`](https://e-sensing.github.io/sits/reference/sits_select.md)
  function
- Error in cloud band of CBERS4 data example
- Include a function to list collections available in cloud services
- sits_cube_copy() does not include information on the tile
- Get spatial resolution from config file
- Fix partial merge configuration file
- Change bbox to roi in sits

#### New features in SITS version 0.14.0-2

- fix
  [`sits_bbox()`](https://e-sensing.github.io/sits/reference/sits_bbox.md)
  function

#### New features in SITS version 0.14.0-1

- fix duplicate link in AWS STAC

#### New features in SITS version 0.14.0

- Now the plot of a classified cube requires a legend or a palette if
  the labels are not in the default sits palette.
- Support for `S2-SEN2COR_10_16D_STK-1` BDC collection
- Remove function name from msg in `check` function
- Add `satellite` and `sensor` info in config file
- Remove `imager`, `ranger`, `proto`, and `future` packages from sits
- Support for different providers to LOCAL sources
- LOCAL source is dynamically built
- Remove
  [`sits_cube.local_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.local_cube.md)
  function parameters `satellite` and `sensor`
- Add parameters `origin` and `collection` to
  [`sits_cube.local_cube()`](https://e-sensing.github.io/sits/reference/sits_cube.local_cube.md)
  function
- Fix LOCAL source examples and tests

## What’s new in SITS version 0.13

#### New features in SITS version 0.13.1

- Update and add more tests in CI
- Implement new check functions
- Change error and warning messages
- fix deprecated warnings in keras package
- bug fixes

#### New features in SITS version 0.13.0-3

- Update documentation in Machine Learning methods
- Hotfix bug in neuron labelling

#### New features in SITS version 0.13.0-2

- Bug fixes in BDC MODIS cube

#### New features in SITS version 0.13.0-1

- Bug fixes in check STAC bands
- Change Landsat-8 (LC8_30-1) product metadata for BDC source

#### New features in SITS version 0.13.0

- Create API for source cube
- Update auxiliary functions of the config file
- Update config file
- Add support to others bands values in config file
- Add support to bit mask in USGS cube
- Support to multiples directories in local cubes
- Support for MODIS cloud bands
- Dealing with invalid areas in SITS
- Support for WTSS

## What’s new in SITS version 0.12

#### New features in SITS version 0.12.1

- Update README
- Change docker image to new sits build
- Adjust CMASK bands values in BDC cubes
- Support for sits_config_sensor_bands accept more than one sensor
- sits cube selection by shapefile
- Problem - sits classify

#### New features in SITS version 0.12.0

- Bugs fixed
- Documentation updated
- Support for multiple tile in local cubes
- Improve selection using `roi` parameter in
  [`sits_classify()`](https://e-sensing.github.io/sits/reference/sits_classify.md)
  function

## What’s new in SITS version 0.11

#### New features in SITS version 0.11.2

- Added keras serialisation to TempCNN and ResNet models

#### New features in SITS version 0.11.1

- Removed LSTM and FCN deep learning models

#### New features in SITS version 0.11.0

- Important improvements in classification performance
- Updated version of deep learning methods
- Support for STAC access to Brazil Data Cube, AWS and DE Africa
- Improved sits validation

## What’s new in SITS version 0.10

#### New features in SITS version 0.10.0

- Version update 0.10.0
- Continuous Integration (drone.io)
- Bayesian smoothing improvement
- Introduces Snow multiprocessing architecture
- cube plot allow region of interest (roi)
- Support for multiple tiles
- Update documentation
- Bugs fix

## What’s new in SITS version 0.9

#### New features in SITS version 0.9.8

- Access to Sentinel-2 level-2A images in AWS
- Access to the Brazil Data Cube using STAC
- Improved raster API
- Code revision with lintr and good practices packages
- Improvement of assertions and code coverage
- Examples and tests generate output in tempdir()

#### New features in SITS version 0.9.7

- Image classification using region of interest (ROI)

#### New features in SITS version 0.9.6

- Access and processing of tiles of the Brazil Data Cube
- Plotting of data cube and probability images
- Examples of using SITS with SENTINEL-2 and CBERS-4 images

#### New features in SITS version 0.9.5

- Time series tibbles and data cube metadata can now be saved and read
  in SQLite
- Code coverage increased to 95%
- Vignettes have been moved to “sits-docs” to reduce building time

#### New features in SITS version 0.9.4

- Filtering can be applied to classified images
- Band suffix in filtering is now set to “”
- Improvement in code coverage: most of the code has more than 90%
  coverage

#### New features in SITS version 0.9.3

- Improvements in reading shapefiles: using sampling to retrieve time
  series inside polygons
- Improvement is plotting: uses overloading to the “plot” function

#### New features in SITS version 0.9.2

- Raster classification results can now have versions: a new parameter
  “version” has been included in the `sits_classify` function.

- Corrections to `sits_kohonen` and to the documentation.

#### New Features in version 0.9.1

- New deep learning models for time series: 1D convolutional neural
  networks (`sits_FCN`), combining 1D CNN and multi-layer perceptron
  networks (`sits_TempCNN`), 1D version of ResNet (`sits_ResNet`), and
  combination of long-short term memory (LSTM) and 1D CNN
  (`sits_LSTM_FCN`).

- New version of area accuracy measures that include Olofsson metrics ()

## What’s new in SITS version 0.8

#### New Features

- From version 0.8 onwards, the package has been designed to work with
  data cubes. All references to “coverage” have been replaced by
  references to “cubes”.

- The classification of raster images using `sits_classify` now produces
  images with the information on the probability of each class for each
  pixel. This allows more flexibility in the options for labeling the
  resulting probability raster files.

- The function `sits_label_classification` has been introduced to
  generate a labelled image from the class probability files, with
  optional smoothing. The choices are `smoothing = none` (default),
  `smoothing = bayesian` (for bayesian smoothing) and
  `smoothing = majority` (for majority smoothing).

- To better define a cube, the metadata tibble associated to a cube
  requires four parameters to define the cube: (a) the web service that
  provides time series or cubes; (b) the URL of the web service; (c) the
  name of the satellite; (d) the name of the satellite sensor. If not
  provided, these parameters are inferred for the `sits` configuration
  file.

- The functions that do data transformations, such as
  `sits_tasseled_cap` and `sits_savi` now require a `sensor` parameter
  (“MODIS” is the default)

- Functions `sits_bands` and `sits_labels` now work for both tibbles
  with time series and data cubes.

#### Configuration file

- The SITS configuration file has been improved to include information
  about web service providers, satellites and sensor parameters. Please
  use `sits_show_config()` to see the default contents. Users can
  override these parameters or add their own by creating a `config.yml`
  file in their home directory.

#### Examples and Demos

- Examples and demos that include classification of raster files now use
  the `inSitu` R package, available using
  `devtools::install_github(e-sensing/inSitu)`.

- All examples have been tested and checked for correctness.

#### Functions removed

- `sits_coverage` has been replaced by `sits_cube`.

- `sits_raster_classification` has been removed. Please use
  `sits_classify`.

- In `sits_classify`, the parameter `out_prefix` has been changed to
  `output_dir`, to allow better control of the directory on which to
  write.

- `sits_bayes_smooth` has been removed. Please use
  `sits_label_classification` with `smoothing = bayesian`.

- To define a cube based on local files, `service = RASTER` has been
  replaced by `service = LOCALHOST`.

#### Improvements and fixes

- For programmers only: The `sits_cube.R` file now includes many
  convenience functions to avoid using cumbersome indexes to files and
  vector: `.sits_raster_params`, `.sits_cube_all_robjs`,
  `.sits_class_band_name`, `.sits_cube_bands`, `.sits_cube_service`,
  `.sits_cube_file`, `.sits_cube_files`, `.sits_cube_labels`,
  `.sits_cube_timeline`, `.sits_cube_robj`, `.sits_cube_all_robjs`,
  `.sits_cube_missing_values`, `.sits_cube_minimum_values`,
  `.sits_cube_maximum_values`, `.sits_cube_scale_factors`,
  `.sits_files_robj`. Please look at the documentation provided in the
  `sits_cube.R` file.

- For programmers only: The metadata that describes the data cube no
  longer stores the raster objects associated to the files associated
  with the cube.
