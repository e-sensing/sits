#' @title Sample a time series
#' @name sits_sample
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @description Takes samples from a sits tibble
#'              returns a new tibble. For a given field as a group criterion,
#'              this new tibble contains a percentage
#'              of the total number of samples per group.
#'              If frac > 1 , all sampling will be done with replacement.
#'              The parameter \code{min_samples_class} sets a lower bound
#'              on the number of samples per class. For each class, the
#'              number of samples is the maximum of
#'              \code{floor(frac * n_class)} and \code{min_samples_class}.
#'
#' @param  data       Sits time series tibble
#' @param  frac       Percentage of samples to extract
#'                    (range: 0.0 to 2.0, default = 0.2)
#' @param  oversample Logical: oversample classes with small number of samples?
#'                    (TRUE/FALSE)
#' @param  min_samples_class Minimum number of samples per class
#'                    (integer, default = 0). Overrides the number of samples
#'                    obtained by \code{frac} when the latter is smaller.
#'                    If \code{oversample} is FALSE, classes with fewer
#'                    samples than \code{min_samples_class} return all
#'                    their samples.
#' @param  seed       Integer seed for the random numbers. The same seed gives
#'                    the same result.
#' @return            A sits tibble with a fixed quantity of samples.
#' @examples
#' # Retrieve a set of time series with 2 classes
#' data(cerrado_2classes)
#' # Print the labels of the resulting tibble
#' summary(cerrado_2classes)
#' # Sample by fraction
#' data_02 <- sits_sample(cerrado_2classes, frac = 0.2)
#' # Print the labels
#' summary(data_02)
#' # Sample by fraction, with at least 50 samples per class
#' data_min <- sits_sample(cerrado_2classes, frac = 0.05,
#'                         min_samples_class = 50)
#' summary(data_min)
#' # The same seed gives the same samples
#' data_seed <- sits_sample(cerrado_2classes, frac = 0.2, seed = 42L)
#' # The same samples as set.seed(42L) before the call without a seed
#' set.seed(42L)
#' data_set <- sits_sample(cerrado_2classes, frac = 0.2)
#' identical(data_seed, data_set)
#' @family training data
#' @export
sits_sample <- function(data,
                        frac = 0.2,
                        oversample = TRUE,
                        min_samples_class = 0L,
                        seed = NULL) {
    # set caller to show in errors
    .check_set_caller("sits_sample")
    # verify if data and frac are valid
    .check_samples_ts(data)
    # check frac parameter
    .check_num_parameter(frac, min = 0.0, max = 2.0)
    # check oversample
    .check_lgl_parameter(oversample)
    # check minimum number of samples per class
    .check_int_parameter(min_samples_class, min = 0L, len_max = 1L)
    # Draw from the stream of this call
    rng_exit <- .rng_enter(seed)
    on.exit(rng_exit(), add = TRUE)
    # group the data by label
    groups <- by(data, data[["label"]], list)
    # for each group of samples, obtain the required subset
    .map_dfr(groups, function(class_samples) {
        # number of samples given by frac, bounded below by the minimum
        n_samples <- max(
            floor(frac * nrow(class_samples)),
            min_samples_class
        )
        dplyr::slice_sample(
            class_samples,
            n = n_samples,
            replace = oversample
        )
    })
}
#' @title Sampling random points in a data cube
#' @name sits_random_sampling
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#'
#' @description
#' Takes a random sample of locations in a data cube
#'
#' @param  cube                 Data cube
#' @param  n_samples            Number of points to be sampled
#' @param  multicores           Number of cores that will be used to
#'                              sample the images in parallel.
#' @param  memsize              Memory available for sampling.
#' @param  progress             Show progress bar? Default is TRUE.
#' @return samples              sf objects with sample locations
#'
#' @examples
#' if (sits_run_examples()) {
#'     # create a data cube from local files
#'     data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
#'     cube <- sits_cube(
#'         source = "BDC",
#'         collection = "MOD13Q1-6.1",
#'         data_dir = data_dir
#'     )
#'     # sample for data cube
#'     samples <- sits_random_sampling(
#'         cube = cube,
#'         n_samples = 100
#'     )
#' }
#' @family training data
#' @export
sits_random_sampling <- function(cube,
                                 n_samples = 10000,
                                 multicores = 2L,
                                 memsize = 2L,
                                 progress = TRUE) {
    .check_set_caller("sits_sample")
    # check the cube is valid
    .check_raster_cube_files(cube)
    .check_cube_is_regular(cube)
    .check_int_parameter(n_samples, min = 1L)
    .check_int_parameter(memsize, min = 1L)
    .check_int_parameter(multicores, min = 1L)

    # The following functions define optimal parameters for parallel processing
    # Get block size
    block <- .raster_file_blocksize(.raster_open_rast(.tile_path(cube)))
    # Check minimum memory needed to process one block
    job_block_memsize <- .jobs_block_memsize(
        block_size = .block_size(block = block, overlap = 0L),
        npaths = 1,
        nbytes = 8L,
        proc_bloat = .conf("processing_bloat")
    )
    # Update multicores parameter based on size of a single block
    multicores <- .jobs_max_multicores(
        job_block_memsize = job_block_memsize,
        memsize = memsize,
        multicores = multicores
    )
    # Update block parameter based on the size of memory and number of cores
    block <- .jobs_optimal_block(
        job_block_memsize = job_block_memsize,
        block = block,
        image_size = .tile_size(.tile(cube)),
        memsize = memsize,
        multicores = multicores
    )
    # Prepare parallel processing
    started <- .parallel_start(workers = multicores)
    on.exit(.parallel_stop(started), add = TRUE)
    # get number of points per tile
    n_points_tile <- ceiling(n_samples / nrow(cube))

    df_samples <- .jobs_map_sequential_dfr(cube, function(tile) {
        # open raster image
        rast <- .raster_open_rast(.tile_path(tile))
        # retrieve number of cells
        n_cells <- .raster_ncell(rast)
        if (n_points_tile > n_cells && !replace) {
            stop(.conf("messages", ".samples_npoints"))
        }
        # sample locations
        idx <- sample(n_cells, size = n_points_tile, replace = TRUE)
        # extract coordinates
        xy <- .raster_xy_from_cell(rast, idx)
        # reproject to WGS84
        ll <- as.data.frame(
            .raster_project_xy(xy, from = .raster_crs(rast), to = "EPSG:4326")
        )
        colnames(ll) <- c("longitude", "latitude")
        ll
    })
    sf::st_as_sf(df_samples,
        coords = c("longitude", "latitude"),
        crs = "EPSG:4326"
    )
}

#' @title Suggest high confidence samples to increase the training set.
#'
#' @name sits_confidence_sampling
#'
#' @author Alber Sanchez, \email{alber.ipia@@inpe.br}
#' @author Rolf Simoes, \email{rolfsimoes@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @description
#' Suggest points for increasing the training set. These points are labelled
#' with high confidence so they can be added to the training set.
#' They need to have a satisfactory margin of confidence to be selected.
#' The input is a probability cube. For each label, the algorithm finds out
#' location where the machine learning model has high confidence in choosing
#' this label compared to all others. The algorithm also considers a
#' minimum distance between new labels, to minimize spatial autocorrelation
#' effects.
#' This function is best used in the following context:
#' \enumerate{
#' \item{Select an initial set of samples.}
#' \item{Train a machine learning model.}
#' \item{Build a data cube and classify it using the model.}
#' \item{Run a Bayesian smoothing in the resulting probability cube.}
#' \item{Perform confidence sampling.}
#' }
#'
#' The Bayesian smoothing procedure will reduce the classification outliers
#' and thus increase the likelihood that the resulting pixels with provide
#' good quality samples for each class.
#'
#' @param probs_cube      A smoothed probability cube.
#'                        See \code{\link[sits]{sits_classify}} and
#'                        \code{\link[sits]{sits_smooth}}.
#' @param n               Number of suggested points per class.
#' @param min_margin      Minimum margin of confidence to select a sample
#' @param sampling_window Window size for collecting points (in pixels).
#'                        The minimum window size is 10.
#' @param multicores      Number of workers for parallel processing
#'                        (integer, min = 1, max = 2048).
#' @param memsize         Maximum overall memory (in GB) to run the
#'                        function. The tiles are cut in chunks of about
#'                        1024 pixels on a side, so the result does not
#'                        depend on \code{memsize}; a large
#'                        \code{sampling_window} needs more memory.
#' @param progress       Show progress bar?
#'
#' @return
#' A tibble with longitude and latitude in WGS84 with locations
#' which have high uncertainty and meet the minimum distance
#' criteria.
#'
#'
#' @examples
#' if (sits_run_examples()) {
#'     # create a data cube
#'     data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
#'     cube <- sits_cube(
#'         source = "BDC",
#'         collection = "MOD13Q1-6.1",
#'         data_dir = data_dir
#'     )
#'     # build a random forest model
#'     rfor_model <- sits_train(samples_modis_ndvi, ml_method = sits_rfor())
#'     # classify the cube
#'     probs_cube <- sits_classify(
#'         data = cube, ml_model = rfor_model, output_dir = tempdir()
#'     )
#'     # obtain a new set of samples for active learning
#'     # the samples are located in uncertain places
#'     new_samples <- sits_confidence_sampling(probs_cube)
#' }
#' @family training data
#' @export
sits_confidence_sampling <- function(probs_cube,
                                     n = 20L,
                                     min_margin = 0.50,
                                     sampling_window = 10L,
                                     multicores = 2L,
                                     memsize = 4L,
                                     progress = TRUE) {
    .check_set_caller("sits_confidence_sampling")
    # Pre-conditions
    .check_is_probs_cube(probs_cube)
    .check_int_parameter(n, min = 20L)
    .check_num_parameter(min_margin, min = 0.01, max = 1.0)
    .check_int_parameter(sampling_window, min = 10L)
    .check_int_parameter(multicores, min = 1L, max = 2048L)
    .check_int_parameter(memsize, min = 1L, max = 16384L)
    progress <- .message_progress(progress)

    # get labels
    labels <- .cube_labels(probs_cube)

    # The following functions define optimal parameters for parallel processing
    #
    # Get block size
    block <- .raster_file_blocksize(.raster_open_rast(.tile_path(probs_cube)))
    # The selection is made per chunk: chunks sized by memsize and
    # multicores would change the result
    block <- .jobs_draw_block(block, .tile_size(.tile(probs_cube)))
    # Overlapping pixels
    overlap <- ceiling(sampling_window / 2L) - 1L
    # Check minimum memory needed to process one block
    job_block_memsize <- .jobs_block_memsize(
        block_size = .block_size(block = block, overlap = overlap),
        npaths = sampling_window,
        nbytes = 8L,
        proc_bloat = .conf("processing_bloat_cpu")
    )
    # Update multicores parameter
    multicores <- .jobs_max_multicores(
        job_block_memsize = job_block_memsize,
        memsize = memsize,
        multicores = multicores
    )
    # Prepare parallel processing
    started <- .parallel_start(workers = multicores)
    on.exit(.parallel_stop(started), add = TRUE)
    # Slide on cube tiles
    samples_tb <- slider::slide_dfr(probs_cube, function(tile) {
        # Create chunks as jobs
        chunks <- .tile_chunks_create(
            tile = tile,
            overlap = overlap,
            block = block
        )
        # Tile path
        tile_path <- .tile_path(tile)
        # Get a list of values of high uncertainty
        # Process jobs in parallel
        .jobs_map_parallel_dfr(chunks, function(chunk) {
            # Get samples for each label
            purrr::map2_dfr(
                labels, seq_along(labels),
                function(lab, i) {
                    # Get a list of values of high confidence & apply threshold
                    top_values <- .raster_open_rast(tile_path) |>
                        .raster_get_top_values(
                            block = .block(chunk),
                            band = i,
                            n = n,
                            sampling_window = sampling_window
                        ) |>
                        dplyr::mutate(
                            value = .data[["value"]] *
                                .conf("probs_cube_scale_factor")
                        ) |>
                        dplyr::filter(
                            .data[["value"]] >= min_margin
                        ) |>
                        dplyr::select(dplyr::matches(
                            c("longitude", "latitude", "value")
                        )) |>
                        tibble::as_tibble()

                    # All the cube's uncertainty images have the same start &
                    # end dates.
                    top_values[["start_date"]] <- .tile_start_date(tile)
                    top_values[["end_date"]] <- .tile_end_date(tile)
                    top_values[["label"]] <- lab
                    top_values
                }
            )
        }, progress = progress)
    })
    # Slice result samples
    result_tb <- samples_tb |>
        dplyr::group_by(.data[["label"]]) |>
        dplyr::slice_max(
            order_by = .data[["value"]], n = n,
            with_ties = FALSE
        ) |>
        dplyr::ungroup() |>
        dplyr::transmute(
            longitude = .data[["longitude"]],
            latitude = .data[["latitude"]],
            start_date = .data[["start_date"]],
            end_date = .data[["end_date"]],
            label = .data[["label"]],
            confidence = .data[["value"]]
        )

    # Warn if it cannot suggest all required samples
    incomplete_labels <- result_tb |>
        dplyr::count(.data[["label"]]) |>
        dplyr::filter(.data[["n"]] < !!n) |>
        dplyr::pull("label")

    if (.has(incomplete_labels)) {
        warning(
            sprintf(
                .conf("messages", "sits_confidence_sampling_window"),
                n, toString(incomplete_labels)
            ),
            call. = FALSE
        )
    }

    class(result_tb) <- c("sits_confidence", "sits", class(result_tb))
    result_tb
}

#' @title Allocation of sample size to strata
#' @name sits_sampling_design
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#'
#' @description
#' Takes a class cube with different labels and allocates a number of
#' sample sizes per strata to obtain suitable values of error-adjusted area,
#' providing five allocation strategies.
#'
#' @param  cube                 Classified cube
#' @param  expected_ua          Expected values of user's accuracy
#' @param  alloc_options        Fixed sample allocation for rare classes
#' @param  std_err              Standard error we would like to achieve
#' @param  rare_class_prop      Proportional area limit for rare classes
#' @param  min_samples           Minimum samples from each class for Neyman allocation
#' @param  max_samples           Maximum samples from each class for Neyman allocation
#'
#'
#' @return A matrix with options to decide allocation
#' of sample size to each class. This matrix uses the same format as
#' Table 5 of Olofsson et al.(2014).
#'
#' @references
#' [1] Olofsson, P., Foody, G.M., Stehman, S.V., Woodcock, C.E. (2013).
#' Making better use of accuracy data in land change studies: Estimating
#' accuracy and area and quantifying uncertainty using stratified estimation.
#' Remote Sensing of Environment, 129, pp.122-131.
#'
#' @references
#' [2] Olofsson, P., Foody G.M., Herold M., Stehman, S.V.,
#' Woodcock, C.E., Wulder, M.A. (2014)
#' Good practices for estimating area and assessing accuracy of land change.
#' Remote Sensing of Environment, 148, pp. 42-57.
#'
#' @examples
#' if (sits_run_examples()) {
#'     # create a random forest model
#'     rfor_model <- sits_train(samples_modis_ndvi, sits_rfor())
#'     # create a data cube from local files
#'     data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
#'     cube <- sits_cube(
#'         source = "BDC",
#'         collection = "MOD13Q1-6.1",
#'         data_dir = data_dir
#'     )
#'     # classify a data cube
#'     probs_cube <- sits_classify(
#'         data = cube, ml_model = rfor_model, output_dir = tempdir()
#'     )
#'     # label the probability cube
#'     label_cube <- sits_label_classification(
#'         probs_cube,
#'         output_dir = tempdir()
#'     )
#'     # estimated UA for classes
#'     expected_ua <- c(
#'         Cerrado = 0.75, Forest = 0.9,
#'         Pasture = 0.8, Soy_Corn = 0.8
#'     )
#'     sampling_design <- sits_sampling_design(label_cube, expected_ua)
#' }
#' @family training data
#' @export
sits_sampling_design <- function(cube,
                                 expected_ua = 0.75,
                                 alloc_options = c(100L, 75L, 50L),
                                 std_err = 0.01,
                                 rare_class_prop = 0.1,
                                 min_samples = NULL,
                                 max_samples = NULL) {
    .check_set_caller("sits_sampling_design")
    # check the cube is valid
    .check_that(inherits(cube, "class_cube") ||
        inherits(cube, "class_vector_cube"))
    # get the labels
    labels <- .cube_labels(cube)
    n_labels <- length(labels)
    if (length(expected_ua) == 1L) {
        expected_ua <- rep(expected_ua, n_labels)
        names(expected_ua) <- labels
    }
    # check names of labels
    .check_that(all(names(expected_ua) %in% labels))
    # get cube class areas
    class_areas <- .cube_class_areas(cube)
    # define which classes from the selected ones are available in the cube.
    available_classes <- intersect(names(expected_ua), names(class_areas))
    # inform user about the available classes
    if (!all(names(expected_ua) %in% available_classes)) {
        message(.conf("messages", "sits_sampling_design_available_labels"))
    }
    # use only the available classes
    class_areas <- class_areas[available_classes]
    expected_ua <- expected_ua[available_classes]
    # check that names of class areas are contained in the labels
    .check_that(all(names(class_areas) %in% labels),
        msg = .conf("messages", "sits_sampling_design_labels")
    )
    # calculate proportion of class areas
    prop <- class_areas / sum(class_areas)
    # standard deviation of the stratum
    std_dev <- signif(sqrt(expected_ua * (1.0 - expected_ua)), 3L)
    # calculate sample size
    sample_size <- round((sum(prop * std_dev) / std_err)^2L)
    # determine "equal" allocation
    n_classes <- length(class_areas)
    equal <- rep(round(sample_size / n_classes), n_classes)
    names(equal) <- names(class_areas)
    # find out the classes which are rare
    rare_classes <- prop[prop <= rare_class_prop]
    #  Given each allocation for rare classes (e.g, 100 samples)
    #  allocate the rest of the sample size proportionally
    #  to the other more frequent classes
    alloc_options_lst <- purrr::map(alloc_options, function(al) {
        # determine the number of samples to be allocated
        # to more frequent classes
        samples_rare_classes <- al * length(rare_classes)
        remaining_samples <- sample_size - samples_rare_classes
        # allocate samples per class
        # rare classes are given a fixed value (e.g., 100, 75, 50)
        # other classes are allocated proportionally to area
        alloc_class_lst <- purrr::map_dbl(prop, function(p) {
            if (p <= rare_class_prop) {
                choice <- al
            } else {
                choice_prop <- p / (1.0 - sum(rare_classes))
                choice <- round(choice_prop * remaining_samples)
            }
            choice
        })
        alloc_class <- cbind(alloc_class_lst)
        colnames(alloc_class) <- paste0("alloc_", al)
        alloc_class
    })
    # get the three allocation options
    alloc_options <- do.call(cbind, alloc_options_lst)
    # final option is the proportional allocation
    alloc_prop <- round(prop * sample_size)

    # CONSTRAINED NEYMAN ALLOCATION
    .neyman_constrained <- function(prop,
                                    std_dev,
                                    sample_size,
                                    min_samples = 1L,
                                    max_samples = Inf) {
        labels <- names(prop)
        # check the input parameters
        .check_neyman_allocation(
            prop = prop,
            std_dev = std_dev,
            sample_size = sample_size,
            min_samples = min_samples,
            max_samples = max_samples
        )
        # Allow scalar or class-specific constraints.
        if (length(min_samples) == 1L) {
            min_samples <- rep(min_samples, length(prop))
            names(min_samples) <- labels
        }
        min_samples <- min_samples[labels]
        if (length(max_samples) == 1L) {
            max_samples <- rep(max_samples, length(prop))
            names(max_samples) <- labels
        }
        max_samples <- max_samples[labels]

        # Variance coefficient for each stratum.
        a <- (prop * std_dev)^2

        # Start with the minimum quota.
        allocation <- as.numeric(min_samples)
        names(allocation) <- labels

        remaining <- sample_size - sum(allocation)

        # Allocate each remaining observation where
        # it produces the greatest variance reduction.
        for (step in seq_len(remaining)) {

            marginal_gain <- a /
                (allocation * (allocation + 1))

            # A class at capacity cannot receive more.
            marginal_gain[allocation >= max_samples] <- -Inf

            chosen <- which.max(marginal_gain)

            .check_that(
                is.finite(marginal_gain[chosen]),
                msg = .conf("messages", "sits_sampling_design_no_feasible")
            )

            allocation[chosen] <- allocation[chosen] + 1
        }

        return(allocation)
    }

    # Unconstrained Neyman allocation.
    alloc_neyman <- .neyman_constrained(
        prop = prop,
        std_dev = std_dev,
        sample_size = sample_size
    )

    # Constrained Neyman allocation.
    if (is.null(min_samples)) {
        min_samples <- 1L
    }

    if (is.null(max_samples)) {
        max_samples <- Inf
    }

    alloc_neyman_constrained <- .neyman_constrained(
        prop = prop,
        std_dev = std_dev,
        sample_size = sample_size,
        min_samples = min_samples,
        max_samples = max_samples
    )

    # put it all together
    design <- cbind(
        prop,
        expected_ua,
        std_dev,
        equal,
        alloc_options,
        alloc_prop,
        alloc_neyman,
        alloc_neyman_constrained
    )
    return(design)
}


#' @title Retrieval of sample locations by strata for a classified cube
#' @name sits_stratified_sampling
#' @author Gilberto Camara, \email{gilberto.camara@@inpe.br}
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#'
#' @description
#' This function can be used in two ways:
#' (a) When the parameter "sampling_design" is available, its takes the
#' cube with different labels and a column for the sampling design table
#' with a number of samples per class and allocates a set of
#' locations for each class.
#'
#' (b) When the parameter "sampling_design" is not provided, the method selects
#'  a set of locations based on a classified cube based on the parameter
#'  "samples_per_class". This parameter
#'  should either be a named vector (names are the labels of the cube)
#'  or a single value. In the latter case, the same value is used to retrieve
#'  the samples for all classes.
#'
#' @param  cube                 Classified cube
#' @param  sampling_design      Result of sits_sampling_design
#' @param  alloc                Allocation method chosen
#' @param  samples_per_class    Number of samples per class
#'                              (in case sampling_design is NULL).
#'                              Either a single integer (applied to all classes)
#'                              or a named integer vector. When named, names
#'                              must be valid class labels of the cube but do
#'                              not need to cover all classes — only the listed
#'                              classes will be sampled.
#' @param  overhead             Additional percentage to account
#'                              for border points
#' @param  multicores           Number of cores that will be used to
#'                              sample the images in parallel.
#' @param  memsize              Memory available for sampling.
#' @param  shp_file             Name of shapefile to be saved (optional)
#' @param progress              Show progress bar? Default is TRUE.
#' @param  seed                 Integer seed for the random numbers. The same
#'                              seed gives the same result.
#' @return samples              Point sf object with required samples and label
#'
#' @examples
#' if (sits_run_examples()) {
#'     # create a random forest model
#'     rfor_model <- sits_train(samples_modis_ndvi, sits_rfor())
#'     # create a data cube from local files
#'     data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
#'     cube <- sits_cube(
#'         source = "BDC",
#'         collection = "MOD13Q1-6.1",
#'         data_dir = data_dir
#'     )
#'     # classify a data cube
#'     probs_cube <- sits_classify(
#'         data = cube, ml_model = rfor_model, output_dir = tempdir()
#'     )
#'     # label the probability cube
#'     label_cube <- sits_label_classification(
#'         probs_cube,
#'         output_dir = tempdir()
#'     )
#'     # Option 1 - select samples based on sampling design
#'     # estimated UA for classes
#'     expected_ua <- c(
#'         Cerrado = 0.95, Forest = 0.95,
#'         Pasture = 0.95, Soy_Corn = 0.95
#'     )
#'     # design sampling
#'     sampling_design <- sits_sampling_design(label_cube, expected_ua)
#'     # select samples using the sampling design
#'     samples <- sits_stratified_sampling(
#'         label_cube,
#'         sampling_design = sampling_design,
#'         alloc = "alloc_prop"
#'     )
#'     # Option 2 - Select samples based on a fixed number of samples per class
#'     samples <- sits_stratified_sampling(
#'         label_cube,
#'         samples_per_class = 100
#'     )
#' }
#' @family training data
#' @export
sits_stratified_sampling <- function(cube,
                                     sampling_design = NULL,
                                     alloc = "alloc_prop",
                                     samples_per_class = 100,
                                     overhead = 1.2,
                                     multicores = 2L,
                                     memsize = 2L,
                                     shp_file = NULL,
                                     progress = TRUE,
                                     seed = NULL) {
    .check_set_caller("sits_stratified_sampling")
    # check the cube is valid
    .check_raster_cube_files(cube)
    .check_int_parameter(memsize, min = 1L)
    .check_int_parameter(multicores, min = 1L)
    # check the cube is valid
    .check_that(inherits(cube, "class_cube") ||
        inherits(cube, "class_vector_cube"))
    # get the labels
    labels <- .cube_labels(cube)
    n_labels <- length(labels)
    # check progress
    progress <- .message_progress(progress)
    # check samples_per_class parameter is either 1
    # or is a named vector with the cube labels
    .check_samples_per_class(samples_per_class, labels)
    # Prepare samples_per_class parameter

    # if a sampling_design parameter exists, use it
    if (.has(sampling_design)) {
        .check_that(nrow(sampling_design) <= n_labels)
        # check names of labels
        .check_that(all(rownames(sampling_design) %in% labels))
        # check allocation method
        .check_that(alloc %in% colnames(sampling_design),
            msg = .conf("messages", "sits_stratified_sampling_alloc")
        )

        # check samples by class
        samples_per_class <- .samples_by_design(
            sampling_design,
            labels,
            alloc,
            overhead
        )
    } else {
        if (length(samples_per_class) == 1L) {
            samples_per_class <- rep(samples_per_class, n_labels)
            names(samples_per_class) <- labels
        } else {
            .check_that(all(names(samples_per_class) %in% labels),
                msg = .conf(
                    "messages",
                    "sits_stratified_sampling_wrong_labels"
                )
            )
        }
    }
    # The following functions define optimal parameters for parallel processing
    # Get block size
    block <- .raster_file_blocksize(.raster_open_rast(.tile_path(cube)))
    # The draw is made per chunk: chunks sized by memsize and multicores
    # would change the result
    block <- .jobs_draw_block(block, .tile_size(.tile(cube)))
    # Check minimum memory needed to process one block
    job_block_memsize <- .jobs_block_memsize(
        block_size = .block_size(block = block, overlap = 0L),
        npaths = n_labels,
        nbytes = 8L,
        proc_bloat = .conf("processing_bloat")
    )
    # Update multicores parameter based on size of a single block
    multicores <- .jobs_max_multicores(
        job_block_memsize = job_block_memsize,
        memsize = memsize,
        multicores = multicores
    )
    # Prepare parallel processing
    started <- .parallel_start(workers = multicores)
    on.exit(.parallel_stop(started), add = TRUE)
    # Draw from the stream of this call
    rng_exit <- .rng_enter(seed)
    on.exit(rng_exit(), add = TRUE)
    # call function to allocate sample per strata
    samples <- .samples_alloc_strata(
        cube = cube,
        samples_per_class = samples_per_class,
        block = block,
        progress = progress
    )
    # save results
    if (.has(shp_file)) {
        .check_that(tools::file_ext(shp_file) == "shp",
            msg = .conf("messages", "sits_stratified_sampling_shp")
        )
        sf::st_write(samples, shp_file, append = FALSE)
        message(.conf(
            "messages",
            "sits_stratified_sampling_shp_save"
        ), shp_file)
    }
    return(samples)
}
