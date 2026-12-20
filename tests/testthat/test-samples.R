test_that("Sample", {
    data(cerrado_2classes)

    data <- sits_sample(cerrado_2classes, frac = 0.1)
    expect_true(nrow(dplyr::filter(data, label == "Cerrado")) == 40)
    expect_true(nrow(dplyr::filter(data, label == "Pasture")) == 34)

    data2 <- sits_sample(cerrado_2classes, frac = 1.3, oversample = TRUE)
    expect_true(nrow(data2) > nrow(cerrado_2classes))

    # minimum samples per class overrides frac
    data3 <- sits_sample(cerrado_2classes, frac = 0.1,
                         min_samples_class = 100)
    expect_equal(nrow(dplyr::filter(data3, label == "Cerrado")), 100)
    expect_equal(nrow(dplyr::filter(data3, label == "Pasture")), 100)
    # frac prevails when it yields more samples than the minimum
    data4 <- sits_sample(cerrado_2classes, frac = 0.1,
                         min_samples_class = 35)
    expect_equal(nrow(dplyr::filter(data4, label == "Cerrado")), 40)
    expect_equal(nrow(dplyr::filter(data4, label == "Pasture")), 35)
    # without oversampling, classes are capped at their size
    data5 <- sits_sample(cerrado_2classes, frac = 0.1, oversample = FALSE,
                         min_samples_class = 1000)
    expect_equal(nrow(data5), nrow(cerrado_2classes))
    expect_error(sits_sample(cerrado_2classes, min_samples_class = -1))
})

test_that("Sample with seed", {
    data(cerrado_2classes)
    a <- sits_sample(cerrado_2classes, frac = 0.1, seed = 1L)
    expect_identical(sits_sample(cerrado_2classes, frac = 0.1, seed = 1L), a)
    expect_false(identical(
        sits_sample(cerrado_2classes, frac = 0.1, seed = 2L), a
    ))
    # an integer gives the draw of set.seed() with the same integer
    old <- RNGkind()
    on.exit(suppressWarnings(do.call(RNGkind, as.list(old))), add = TRUE)
    set.seed(1L, kind = "Mersenne-Twister", normal.kind = "Inversion",
             sample.kind = "Rejection")
    expect_identical(sits_sample(cerrado_2classes, frac = 0.1), a)
    # with seed, the global state is the state received
    set.seed(3L, kind = "Mersenne-Twister")
    before <- get(".Random.seed", envir = globalenv())
    invisible(sits_sample(cerrado_2classes, frac = 0.1, seed = 1L))
    expect_identical(get(".Random.seed", envir = globalenv()), before)
    # without seed, set.seed() repeats the draw
    set.seed(3L)
    b <- sits_sample(cerrado_2classes, frac = 0.1)
    set.seed(3L)
    expect_identical(sits_sample(cerrado_2classes, frac = 0.1), b)
    # on a L'Ecuyer-CMRG global stream, the draw goes on along it: per
    # label in order, sample.int() of base R
    set.seed(3L, kind = "L'Ecuyer-CMRG")
    b <- sits_sample(cerrado_2classes, frac = 0.1, oversample = FALSE)
    set.seed(3L, kind = "L'Ecuyer-CMRG")
    rows <- unlist(purrr::map(sort(unique(cerrado_2classes[["label"]])),
        function(label) {
            rows <- which(cerrado_2classes[["label"]] == label)
            rows[sample.int(length(rows), floor(0.1 * length(rows)))]
        }
    ))
    expect_identical(b[["time_series"]], cerrado_2classes[["time_series"]][rows])
    set.seed(NULL, kind = "Mersenne-Twister")
    expect_error(sits_sample(cerrado_2classes, seed = "a"))
})

test_that("Sample reduce imbalance", {
    # print the labels summary for a sample set
    sum_ori_samples <- summary(samples_modis_ndvi)
    # reduce the sample imbalance
    new_samples <- sits_reduce_imbalance(samples_modis_ndvi,
        n_samples_over = 200, n_samples_under = 200,
        multicores = 1
    )
    # print the labels summary for the rebalanced set
    sum_new_samples <- summary(new_samples)
    expect_true(nrow(new_samples) < nrow(samples_modis_ndvi))
    expect_true(sd(sum_new_samples[["count"]]) < sd(sum_ori_samples[["count"]]))
})

test_that("Reducing imbalance is reproducible with set.seed()", {
    # "Forest" is oversampled and the other classes are undersampled
    .test_samples_reduce <- function(multicores) {
        set.seed(290356)
        sits_reduce_imbalance(samples_modis_ndvi,
            n_samples_over = 200, n_samples_under = 200,
            multicores = multicores
        )
    }
    samples_seq_1 <- .test_samples_reduce(multicores = 1)
    samples_seq_2 <- .test_samples_reduce(multicores = 1)
    samples_par <- .test_samples_reduce(multicores = 2)
    # same seed gives the same samples
    expect_equal(samples_seq_1, samples_seq_2)
    # results do not depend on the number of workers
    expect_equal(samples_seq_1, samples_par)
})

test_that("Sampling design", {
    # create a random forest model
    rfor_model <- sits_train(samples_modis_ndvi, sits_rfor())
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir,
        progress = FALSE
    )
    # classify a data cube
    probs_cube <- sits_classify(
        data = cube, ml_model = rfor_model, output_dir = tempdir(),
        progress = FALSE
    )
    # label the probability cube
    label_cube <- sits_label_classification(
        probs_cube,
        output_dir = tempdir(),
        progress = FALSE
    )
    # estimated UA for classes
    expected_ua <- c(
        Cerrado = 0.75, Forest = 0.9,
        Pasture = 0.8, Soy_Corn = 0.8
    )
    sampling_design <- sits_sampling_design(label_cube, expected_ua,
        alloc_options = c(100)
    )

    expect_true(all(c(
        "prop", "expected_ua", "std_dev", "equal",
        "alloc_100", "alloc_prop", "alloc_neyman",
        "alloc_neyman_constrained"
    )
    %in% colnames(sampling_design)))

    # Neyman allocations use the whole sample size
    sample_size <- sum(sampling_design[, "alloc_neyman"])
    expect_equal(
        sum(sampling_design[, "alloc_neyman_constrained"]), sample_size
    )
    # constrained allocation respects the quotas
    labels <- rownames(sampling_design)
    min_quota <- stats::setNames(rep(20L, length(labels)), labels)
    design_min <- sits_sampling_design(label_cube, expected_ua,
        alloc_options = c(100), min_samples = min_quota
    )
    expect_true(all(design_min[, "alloc_neyman_constrained"] >= 20L))
    design_max <- sits_sampling_design(label_cube, expected_ua,
        alloc_options = c(100), max_samples = sample_size
    )
    expect_equal(
        design_max[, "alloc_neyman_constrained"],
        design_max[, "alloc_neyman"]
    )

    # invalid Neyman constraints
    expect_error(
        sits_sampling_design(label_cube, expected_ua,
            min_samples = c(1L, 2L)
        ),
        "min_samples must be named"
    )
    expect_error(
        sits_sampling_design(label_cube, expected_ua,
            max_samples = c(1L, 2L)
        ),
        "max_samples must be named"
    )
    expect_error(
        sits_sampling_design(label_cube, expected_ua, min_samples = 0L),
        "invalid minimum or maximum quotas"
    )
    expect_error(
        sits_sampling_design(label_cube, expected_ua,
            min_samples = 1L, max_samples = 0L
        ),
        "invalid minimum or maximum quotas"
    )
    expect_error(
        sits_sampling_design(label_cube, expected_ua,
            min_samples = sample_size
        ),
        "minimum quotas exceed"
    )
    expect_error(
        sits_sampling_design(label_cube, expected_ua, max_samples = 1L),
        "maximum quotas cannot"
    )

    # select samples
    shp_file <- paste0(tempdir(), "/strata.shp")
    overhead <- 1.2
    samples <- sits_stratified_sampling(
        cube = label_cube,
        sampling_design = sampling_design,
        overhead = overhead,
        alloc = "alloc_prop",
        shp_file = shp_file,
        progress = FALSE
    )
    expect_true(file.exists(shp_file))

    sd <- sampling_design[, 5]
    expect_equal(sum(ceiling(sd * overhead)), nrow(samples), tolerance = 10)

    sf_shp <- sf::st_read(shp_file)
    expect_true(all(sf::st_geometry_type(sf_shp) == "POINT"))
})

test_that("Sampling design from vector cube", {
    # create a random forest model
    rfor_model <- sits_train(samples_modis_ndvi, sits_rfor())
    # create a data cube from local files
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir,
        progress = FALSE
    )
    # create output dir
    output_dir <- paste0(tempdir(), "/seg_sample")
    if (!dir.exists(output_dir)) {
        dir.create(output_dir)
    }
    # Segment the cube
    segs_cube <- sits_segment(
        cube = cube,
        output_dir = output_dir,
        multicores = 1,
        memsize = 24,
        progress = FALSE,
        version = "vt"
    )
    probs_vector_cube <- sits_classify(
        data = segs_cube,
        ml_model = rfor_model,
        output_dir = output_dir
    )
    # label the probability cube
    label_vec_cube <- sits_label_classification(
        probs_vector_cube,
        output_dir = output_dir,
        label_method = "mean",
        progress = FALSE
    )
    # estimated UA for classes
    expected_ua <- c(
        Cerrado = 0.75, Forest = 0.9,
        Pasture = 0.8, Soy_Corn = 0.8
    )
    sampling_design <- sits_sampling_design(label_vec_cube, expected_ua,
                                            alloc_options = c(100)
    )

    expect_true(all(c(
        "prop", "expected_ua", "std_dev", "equal",
        "alloc_100", "alloc_prop", "alloc_neyman",
        "alloc_neyman_constrained"
    )
    %in% colnames(sampling_design)))

    # select samples
    shp_file <- paste0(tempdir(), "/strata.shp")
    overhead <- 1.2
    samples <- sits_stratified_sampling(
        cube = label_vec_cube,
        sampling_design = sampling_design,
        overhead = overhead,
        alloc = "alloc_prop",
        shp_file = shp_file,
        progress = FALSE
    )
    expect_true(file.exists(shp_file))

    sd <- unlist(sampling_design[, 5], use.names = FALSE)
    expect_equal(sum(ceiling(sd * overhead)), nrow(samples), tolerance = 10)

    sf_shp <- sf::st_read(shp_file)
    expect_true(all(sf::st_geometry_type(sf_shp) == "POINT"))
})
test_that("Sampling design with class cube from STAC", {
    # define roi
    roi <- c(
        "lon_min" = -55.80259, "lon_max" = -55.19900,
        "lat_min" = -11.80208, "lat_max" = -11.49583
    )
    # load cube from stac
    class_cube <- .try(
        {
            sits_cube(
                source     = "TERRASCOPE",
                collection = "WORLD-COVER-2021",
                roi        = roi,
                progress   = FALSE
            )
        },
        .default = NULL
    )
    testthat::skip_if(purrr::is_null(class_cube),
        message = "TERRASCOPE is not accessible"
    )
    # download data
    class_cube <- sits_cube_copy(
        cube       = class_cube,
        roi        = roi,
        output_dir = tempdir(),
        multicores = 2,
        progress   = FALSE
    )
    # create sampling design
    sampling_design <- sits_sampling_design(class_cube)

    expect_true(all(c(
        "prop", "expected_ua", "std_dev", "equal",
        "alloc_100", "alloc_75", "alloc_50", "alloc_prop",
        "alloc_neyman", "alloc_neyman_constrained"
    )
    %in% colnames(sampling_design)))

    # select samples
    shp_file <- paste0(tempdir(), "/strata.shp")
    overhead <- 1.2
    samples <- sits_stratified_sampling(
        cube = class_cube,
        sampling_design = sampling_design,
        overhead = overhead,
        alloc = "alloc_prop",
        shp_file = shp_file,
        progress = FALSE
    )
    expect_true(file.exists(shp_file))

    sd <- unlist(sampling_design[, 5], use.names = FALSE)
    expect_equal(sum(ceiling(sd * overhead)), nrow(samples), tolerance = 10)

    sf_shp <- sf::st_read(shp_file)
    expect_true(all(sf::st_geometry_type(sf_shp) == "POINT"))

    unlink(class_cube$file_info[[1]]$path)
})
test_that("samples_transform",{
    samples_modis_3857 <- .samples_transform(
        samples_modis_ndvi,
        crs = "EPSG:4236",
        as_crs = "EPSG:3857"
    )
    colnames(samples_modis_3857) <- c("X", "Y",
                                      "start_date", "end_date",
                                      "label", "cube", "time_series")
    xmax <- max(samples_modis_3857[["X"]])
    ymax <- max(samples_modis_3857[["Y"]])
    xmin <- min(samples_modis_3857[["X"]])
    ymin <- min(samples_modis_3857[["Y"]])

    x1 <- samples_modis_3857[1, "X"]
    y1 <- samples_modis_3857[1, "Y"]
    expect_true(x1 <= xmax)
    expect_true(y1 <= ymax)
    expect_true(x1 >= xmin)
    expect_true(y1 >= ymin)

})
test_that("stratified sampling does not repeat the draw of each chunk", {
    # one class everywhere, 4096 x 4096 pixels in blocks of 256
    data_dir <- file.path(tempdir(), "strata_uniform")
    dir.create(data_dir, showWarnings = FALSE)
    r <- terra::rast(
        nrows = 4096L, ncols = 4096L, xmin = 0, xmax = 122880,
        ymin = 0, ymax = 122880, crs = "EPSG:32723", vals = 1L
    )
    terra::writeRaster(
        r,
        file.path(
            data_dir,
            "LANDSAT_OLI_000000_2020-01-01_2020-12-31_class_v1.tif"
        ),
        datatype = "INT1U", overwrite = TRUE,
        gdal = c("TILED=YES", "BLOCKXSIZE=256", "BLOCKYSIZE=256")
    )
    cube <- sits_cube(
        source = "BDC", collection = "LANDSAT-OLI-16D", data_dir = data_dir,
        bands = "class", version = "v1", labels = c("1" = "A", "2" = "B"),
        parse_info = c("X1", "X2", "tile", "start_date", "end_date",
                       "band", "version"),
        progress = FALSE
    )
    .test_samples_draw <- function(multicores, memsize, seed = NULL) {
        p <- sits_stratified_sampling(
            cube, samples_per_class = 1000L, multicores = multicores,
            memsize = memsize, seed = seed, progress = FALSE
        )
        xy <- sf::st_coordinates(sf::st_transform(p, 32723))
        rc <- terra::rowColFromCell(r, terra::cellFromXY(r, xy)) - 1L
        rc[order(rc[, 1L], rc[, 2L]), , drop = FALSE]
    }
    # offset of a point inside its 256 x 256 block
    .test_samples_repeats <- function(rc) {
        sum(duplicated(paste(rc[, 1L] %% 256L, rc[, 2L] %% 256L)))
    }
    a <- .test_samples_draw(multicores = 2L, memsize = 1L, seed = 1L)
    expect_identical(nrow(a), 1000L)
    # oracle: uniform draws of as many cells with base R
    set.seed(2L)
    uniform <- replicate(50L, {
        k <- sample.int(4096L * 4096L, 1000L) - 1L
        .test_samples_repeats(cbind(k %/% 4096L, k %% 4096L))
    })
    expect_lte(.test_samples_repeats(a), 2L * max(uniform))
    # the chunks of the draw do not depend on multicores and memsize
    expect_identical(.test_samples_draw(multicores = 1L, memsize = 1L,
        seed = 1L), a)
    expect_identical(.test_samples_draw(multicores = 1L, memsize = 2L,
        seed = 1L), a)
    expect_false(identical(.test_samples_draw(multicores = 2L, memsize = 1L,
        seed = 2L), a))
    # with seed, the global state is the state received
    set.seed(3L)
    before <- get(".Random.seed", envir = globalenv())
    invisible(.test_samples_draw(multicores = 1L, memsize = 1L, seed = 1L))
    expect_identical(get(".Random.seed", envir = globalenv()), before)
    # without seed, set.seed() repeats the draw
    set.seed(3L)
    b <- .test_samples_draw(multicores = 2L, memsize = 1L)
    set.seed(3L)
    expect_identical(.test_samples_draw(multicores = 1L, memsize = 2L), b)
    unlink(data_dir, recursive = TRUE)
})

# SMOTE only (n_samples_under is above every class): the SOM is not repeatable
.test_samples_smp_smote <- function(multicores = 1L, seed = NULL) {
    sits_reduce_imbalance(samples_modis_ndvi, n_samples_over = 200L,
        n_samples_under = 2000L, multicores = multicores, seed = seed)
}
test_that("Oversampling - single core and multicore", {
    .test_samples_run <- function(multicores) {
        set.seed(8L)
        .test_samples_smp_smote(multicores)
    }
    a <- .test_samples_run(1L)
    expect_identical(.test_samples_run(2L), a)
    expect_identical(.test_samples_run(1L), a)
})
test_that("Reduce imbalance - seed", {
    set.seed(1L, kind = "Mersenne-Twister")
    before <- globalenv()[[".Random.seed"]]
    a <- .test_samples_smp_smote(seed = 10L)
    expect_identical(globalenv()[[".Random.seed"]], before)
    set.seed(2L)
    expect_identical(.test_samples_smp_smote(seed = 10L), a)
    expect_false(identical(.test_samples_smp_smote(seed = 11L), a))
})
test_that("Random sampling - multicores and memsize", {
    # 4096 x 4096 pixels in blocks of 256: 1 or 2 chunks by memsize
    cube <- .helper_rng_raster_cube("class", 4096L, vals = 1L, labels = c("A",
        "B"),
                            type = "INT1U")
    .test_samples_run <- function(multicores, memsize) {
        set.seed(9L)
        sf::st_coordinates(sits_random_sampling(cube, n_samples = 500L,
            multicores = multicores, memsize = memsize, progress = FALSE))
    }
    a <- .test_samples_run(2L, 1L)
    expect_identical(.test_samples_run(1L, 1L), a)
    expect_identical(.test_samples_run(1L, 4L), a)
    expect_identical(.test_samples_run(2L, 4L), a)
    expect_identical(nrow(a), 500L)
})
test_that("Segment sampling - multicores and memsize", {
    dir <- tempfile("rng")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    cube <- sits_cube("BDC", "MOD13Q1-6.1", progress = FALSE,
        data_dir = system.file("extdata/raster/mod13q1", package = "sits"))
    segs <- sits_segment(cube, output_dir = dir, multicores = 1L,
                         memsize = 24L, progress = FALSE, version = "rng")
    model <- sits_train(samples_modis_ndvi, sits_rfor())
    probs <- sits_classify(segs, model, output_dir = dir, progress = FALSE)
    class <- sits_label_classification(probs, output_dir = dir,
                                       label_method = "mean", progress = FALSE)
    # points drawn inside the segments of each class
    .test_samples_run <- function(multicores, memsize) {
        set.seed(4L)
        p <- sits_stratified_sampling(class, samples_per_class = 20L,
            multicores = multicores, memsize = memsize, progress = FALSE)
        cbind(p[["label"]], sf::st_coordinates(p))[order(p[["label"]]), ]
    }
    a <- .test_samples_run(2L, 1L)
    expect_identical(.test_samples_run(1L, 1L), a)
    expect_identical(.test_samples_run(1L, 4L), a)
    expect_identical(.test_samples_run(2L, 4L), a)
    expect_gt(nrow(a), 0L)
})
