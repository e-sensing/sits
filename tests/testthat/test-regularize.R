test_that("Regularizing cubes from AWS, and extracting samples from them", {
    s2_cube_open <- .try(
        {
            sits_cube(
                source = "AWS",
                collection = "SENTINEL-2-L2A",
                tiles = c("20LKP", "20LLP"),
                bands = c("B8A", "CLOUD"),
                start_date = "2018-10-01",
                end_date = "2018-11-01",
                multicores = 1,
                progress = FALSE
            )
        },
        .default = NULL
    )

    testthat::skip_if(
        purrr::is_null(s2_cube_open),
        "AWS is not accessible"
    )

    expect_error(.check_cube_is_regular(s2_cube_open))
    expect_true(all(sits_bands(s2_cube_open) %in% c("B8A", "CLOUD")))

    timelines <- suppressWarnings(sits_timeline(s2_cube_open))
    expect_equal(length(timelines), 2)
    expect_equal(length(timelines[["20LKP"]]), 6)
    expect_equal(length(timelines[["20LLP"]]), 13)

    dir_images <- paste0(tempdir(), "/images_aws/")
    if (!dir.exists(dir_images)) {
        suppressWarnings(dir.create(dir_images))
    }

    rg_cube <- suppressWarnings(sits_regularize(
        cube = s2_cube_open,
        output_dir = dir_images,
        res = 240,
        period = "P16D",
        multicores = 2,
        progress = FALSE
    ))

    tile_fileinfo <- .fi(rg_cube)

    expect_equal(nrow(tile_fileinfo), 2)

    # Checking input class
    s2_cube <- s2_cube_open
    class(s2_cube) <- "data.frame"
    expect_error(
        sits_regularize(
            cube = s2_cube,
            output_dir = dir_images,
            res = 240,
            period = "P16D",
            multicores = 2,
            progress = FALSE
        )
    )

    # Retrieving data

    csv_file <- system.file("extdata/samples/samples_amazonia.csv",
        package = "sits"
    )

    # read sample information from CSV file and put it in a tibble
    samples <- tibble::as_tibble(utils::read.csv(csv_file))

    ts <- sits_get_data(
        cube = rg_cube,
        samples = samples,
        output_dir = dir_images
    )

    vls <- unlist(.values_ts(ts))
    expect_true(all(vls > 0 & vls < 1.))
    expect_equal(sits_bands(ts), sits_bands(rg_cube))
    expect_equal(sits_timeline(ts), sits_timeline(rg_cube))
})

test_that("Creating Landsat cubes from MPC", {
    bbox <- c(
        xmin = -48.28579, ymin = -16.05026,
        xmax = -47.30839, ymax = -15.50026
    )

    landsat_cube <- .try(
        {
            sits_cube(
                source = "MPC",
                collection = "LANDSAT-C2-L2",
                roi = bbox,
                crs = 4326,
                bands = c("NIR08", "CLOUD"),
                start_date = as.Date("2008-07-18"),
                end_date = as.Date("2008-10-23"),
                progress = FALSE
            )
        },
        .default = NULL
    )

    testthat::skip_if(purrr::is_null(landsat_cube), "MPC is not accessible")

    expect_true(all(sits_bands(landsat_cube) %in% c("NIR08", "CLOUD")))
    expect_error(.check_cube_is_regular(landsat_cube))
    expect_true(any(grepl("LT05", landsat_cube$file_info[[1]]$fid)))
    expect_true(any(grepl("LE07", landsat_cube$file_info[[1]]$fid)))

    r <- .raster_open_rast(.tile_path(landsat_cube))

    expect_equal(landsat_cube$xmax[[1]], .raster_xmax(r), tolerance = 1)
    expect_equal(landsat_cube$xmin[[1]], .raster_xmin(r), tolerance = 1)

    output_dir <- paste0(tempdir(), "/images_mpc")
    if (!dir.exists(output_dir)) {
        dir.create(output_dir)
    }
    rg_landsat <- suppressWarnings(sits_regularize(
        cube = landsat_cube,
        output_dir = output_dir,
        res = 240,
        period = "P30D",
        multicores = 1,
        progress = FALSE
    ))

    expect_true(.cube_is_regular(rg_landsat))

    l5_cube <- .try(
        {
            sits_cube(
                source = "MPC",
                collection = "LANDSAT-C2-L2",
                platform = "LANDSAT-5",
                roi = bbox,
                crs = 4326,
                bands = c("NIR08", "CLOUD"),
                start_date = as.Date("2008-07-18"),
                end_date = as.Date("2008-10-23"),
                progress = FALSE
            )
        },
        .default = NULL
    )

    expect_true(any(grepl("LT05", l5_cube$file_info[[1]]$fid)))
    expect_false(any(grepl("LE07", l5_cube$file_info[[1]]$fid)))

    expect_error(
        sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            bands = c("NIR08", "CLOUD"),
            tiles = "220071",
            start_date = "2019-01-01",
            end_date = "2019-10-28",
            progress = FALSE
        )
    )
})

test_that("Regularizing local cubes without CLOUD BAND", {
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    local_cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir,
        multicores = 2,
        progress = FALSE
    )
    output_dir <- paste0(tempdir(), "/images_bdc_no_cloud")
    if (!dir.exists(output_dir)) {
        dir.create(output_dir)
    }
    # regularize local cube
    local_reg_cube <- suppressWarnings(sits_regularize(
        cube = local_cube,
        period = "P2M",
        res = 500,
        output_dir = output_dir,
        progress = FALSE
    ))
    tl_orig <- sits_timeline(local_cube)
    tl_reg <- sits_timeline(local_reg_cube)

    fi_reg <- .fi(local_reg_cube)
    r_obj_reg <- .raster_open_rast(fi_reg$path[[1]])
    values_reg <- .raster_values_mem(r_obj_reg)
    # check there are no NAs
    expect_equal(length(which(is.na(values_reg))), 0)
    # check interval is two months
    int <- lubridate::interval(
        start = as.Date(tl_reg[1]),
        end = as.Date(tl_reg[2])
    )
    expect_equal(lubridate::time_length(int, "month"), 2)
})


test_that("roi handling in regularization", {
    # creating an irregular data cube from AWS
    s2_cube <- .try(
        {
            sits_cube(
                source = "AWS",
                collection = "SENTINEL-2-L2A",
                tiles = c("20LKP", "20LLP"),
                bands = c("B02"),
                start_date = as.Date("2018-06-30"),
                end_date = as.Date("2018-08-31"),
                progress = FALSE
            )
        },
        .default = NULL
    )

    testthat::skip_if(purrr::is_null(s2_cube),
                      message = "AWS is not accessible"
    )

    # create directory
    output_dir <- paste0(tempdir(), "/images_roi_handling_test")
    if (!dir.exists(output_dir)) {
        dir.create(output_dir)
    }

    # case 1: roi with no intersection with the cube
    no_intersecting_roi <- c(
        xmin = -48.28579, ymin = -16.05026,
        xmax = -47.30839, ymax = -15.50026
    )

    expect_error(
        suppressWarnings(
            sits_regularize(
                cube = s2_cube,
                period = "P3M",
                res = 500,
                output_dir = output_dir,
                progress = FALSE,
                roi = no_intersecting_roi
            )
        )
    )

    # case 2: roi intersecting only one tile
    one_tile_roi <- c(
        xmin = -64.27607,
        ymin = -10.48214,
        xmax = -64.19867,
        ymax = -10.41729
    )

    s2_cube_reg <- suppressWarnings(
        sits_regularize(
            cube = s2_cube,
            period = "P3M",
            res = 500,
            output_dir = output_dir,
            progress = FALSE,
            roi = one_tile_roi
        )
    )

    # test cube properties
    expect_equal(nrow(s2_cube_reg), 1)
    expect_true(s2_cube_reg[["tile"]] == s2_cube[1,][["tile"]])

    # delete files
    unlink(list.files(output_dir,
                      pattern = "\\.tif$",
                      full.names = TRUE
    ))
})
test_that("Regularize and convert grid system",{
    # create an RTC cube from MPC collection for a region in Mato Grosso, Brazil.
    cube_s2 <- .try(
        {
            sits_cube(
                source = "MPC",
                collection = "SENTINEL-2-L2A",
                bands = c("B08", "CLOUD"),
                tiles = c("22LBL"),
                start_date = "2021-06-01",
                end_date = "2021-06-30"
            )
        },
        .default = NULL
    )
    testthat::skip_if(
        purrr::is_null(cube_s2),
        "MPC is not accessible"
    )

    # define the output directory
    tempdir_r <- file.path(tempdir(), "reg_bdc")

    # set output dir if it does not exist
    dir.create(tempdir_r, showWarnings = FALSE)

    # create a regular RTC cube from MPC collection for a tile 22LBL.
    cube_reg <- suppressWarnings(sits_regularize(
        cube = cube_s2,
        period = "P15D",
        res = 100,
        grid_system = "BDC_SM_V2",
        memsize = 4,
        multicores = 2,
        output_dir = tempdir_r
    ))
    expect_true(all(cube_reg[["tile"]] %in%
                        c("022019", "022020", "023019", "023020")))
})

test_that("Optimization with large ROI and small cube", {
    # Create a cube with a small spatial extent (single tile)
    cube_s2_roi <- .try(
        {
            sits_cube(
                source = "MPC",
                collection = "SENTINEL-2-L2A",
                bands = c("B08", "CLOUD"),
                tiles = c("22LBL"),
                start_date = "2021-06-01",
                end_date = "2021-06-30"
            )
        },
        .default = NULL
    )
    testthat::skip_if(
        purrr::is_null(cube_s2_roi),
        "MPC is not accessible"
    )
    # Define a large ROI that encompasses the cube
    large_roi <- c(
        lon_min = -55, lon_max = -45,
        lat_min = -15, lat_max = -5
    )

    # Define the output directory
    tempdir_r <- file.path(tempdir(), "reg_large_roi")
    dir.create(tempdir_r, showWarnings = FALSE)

    # Regularize with large ROI and grid system
    cube_reg <- (sits_regularize(
        cube = cube_s2_roi,
        period = "P15D",
        res = 100,
        grid_system = "BDC_SM_V2",
        memsize = 4,
        multicores = 2,
        output_dir = tempdir_r,
        roi = large_roi
    ))

    # Verify result is correct (should have tiles)
    expect_true(nrow(cube_reg) > 0)
    # Verify tiles are from the expected grid system
    expect_true(all(cube_reg[["tile"]] %in%
                        c("022019", "022020", "023019", "023020")))
})

test_that("Duplicate tile removal in grid conversion", {
    # Create a cube with multiple tiles
    cube_s2 <- .try(
        {
            sits_cube(
                source = "MPC",
                collection = "SENTINEL-2-L2A",
                bands = c("B08", "CLOUD"),
                tiles = c("22LBL", "22LBP"),
                start_date = "2021-06-01",
                end_date = "2021-06-30"
            )
        },
        .default = NULL
    )
    testthat::skip_if(
        purrr::is_null(cube_s2),
        "MPC is not accessible"
    )
    # Define ROI that may cause overlapping grid tiles
    roi <- c(
        lon_min = -54, lon_max = -52,
        lat_min = -14, lat_max = -12
    )

    # Define the output directory
    tempdir_r <- file.path(tempdir(), "reg_duplicate")
    dir.create(tempdir_r, showWarnings = FALSE)

    # Regularize with grid system
    cube_reg <- suppressWarnings(sits_regularize(
        cube = cube_s2,
        period = "P15D",
        res = 100,
        grid_system = "BDC_SM_V2",
        memsize = 4,
        multicores = 2,
        output_dir = tempdir_r,
        roi = roi
    ))

    # Verify no duplicate tile IDs
    tile_ids <- cube_reg[["tile"]]
    expect_equal(length(unique(tile_ids)), length(tile_ids))

    # Verify distinct() doesn't change the result
    cube_reg_distinct <- dplyr::distinct(cube_reg, .data[["tile"]], .keep_all = TRUE)
    expect_equal(nrow(cube_reg), nrow(cube_reg_distinct))
})

test_that("Edge cases for ROI in grid conversion", {
    # Create a cube
    cube_s2 <- .try(
        {
            sits_cube(
                source = "MPC",
                collection = "SENTINEL-2-L2A",
                bands = c("B08", "CLOUD"),
                tiles = c("22LBL"),
                start_date = "2021-06-01",
                end_date = "2021-06-30"
            )
        },
        .default = NULL
    )
    testthat::skip_if(
        purrr::is_null(cube_s2),
        "MPC is not accessible"
    )

    # Define the output directory
    tempdir_r <- file.path(tempdir(), "reg_edge_cases")
    dir.create(tempdir_r, showWarnings = FALSE)

    # Case 1: ROI intersecting only one tile
    one_tile_roi <- c(
        lon_min = -53.5, lon_max = -53.0,
        lat_min = -13.5, lat_max = -13.0
    )

    cube_reg_one <- suppressWarnings(sits_regularize(
        cube = cube_s2,
        period = "P15D",
        res = 100,
        grid_system = "BDC_SM_V2",
        memsize = 4,
        multicores = 2,
        output_dir = tempdir_r,
        roi = one_tile_roi
    ))

    expect_true(nrow(cube_reg_one) > 0)

    # Case 2: No ROI provided (should work as before)
    cube_reg_no_roi <- suppressWarnings(sits_regularize(
        cube = cube_s2,
        period = "P15D",
        res = 100,
        grid_system = "BDC_SM_V2",
        memsize = 4,
        multicores = 2,
        output_dir = tempdir_r
    ))

    expect_true(nrow(cube_reg_no_roi) > 0)
    expect_true(all(cube_reg_no_roi[["tile"]] %in%
                        c("022019", "022020", "023019", "023020")))
})

test_that(".reg_filter_tiles returns an sf object with and without roi", {
    # build a minimal synthetic raster_cube for a known MGRS tile, so this
    # test does not depend on network access
    tile_bbox <- sf::st_bbox(
        sits:::.grid_filter_tiles(
            grid_system = "MGRS", roi = NULL, tiles = "20LKP"
        )
    )
    fi <- tibble::tibble(
        fid = "1", band = "B01", date = as.Date("2020-01-01"),
        xmin = tile_bbox[["xmin"]], ymin = tile_bbox[["ymin"]],
        xmax = tile_bbox[["xmax"]], ymax = tile_bbox[["ymax"]],
        crs = "EPSG:4326", path = "dummy.tif"
    )
    cube <- tibble::tibble(
        source = "AWS", collection = "SENTINEL-2-L2A", satellite = "SENTINEL-2",
        sensor = "MSI", tile = "20LKP",
        xmin = tile_bbox[["xmin"]], ymin = tile_bbox[["ymin"]],
        xmax = tile_bbox[["xmax"]], ymax = tile_bbox[["ymax"]],
        crs = "EPSG:4326", file_info = list(fi)
    )
    class(cube) <- c("raster_cube", class(cube))

    # case 1: no roi (delegates directly to .grid_filter_tiles)
    res_no_roi <- sits:::.reg_filter_tiles(
        cube = cube, grid_system = "MGRS", roi = NULL, tiles = "20LKP"
    )
    expect_true(inherits(res_no_roi, "sf"))
    expect_true("tile_id" %in% names(res_no_roi))

    # case 2: roi provided (uses the ROI already reduced to the cube extent)
    roi <- c(
        lon_min = tile_bbox[["xmin"]] - 0.05,
        lon_max = tile_bbox[["xmax"]] + 0.05,
        lat_min = tile_bbox[["ymin"]] - 0.05,
        lat_max = tile_bbox[["ymax"]] + 0.05
    )
    res_roi <- sits:::.reg_filter_tiles(
        cube = cube, grid_system = "MGRS", roi = roi, tiles = NULL
    )
    expect_true(inherits(res_roi, "sf"))
    expect_true("tile_id" %in% names(res_roi))
    expect_true(nrow(res_roi) > 0)

    # case 3: roi and tiles combined - only tiles that both intersect roi
    # and are listed in tiles should be kept
    res_both <- sits:::.reg_filter_tiles(
        cube = cube, grid_system = "MGRS", roi = roi, tiles = "20LKP"
    )
    expect_true(inherits(res_both, "sf"))
    expect_equal(res_both[["tile_id"]], "20LKP")

    # case 4: roi and tiles combined, but tiles does not intersect roi
    res_none <- sits:::.reg_filter_tiles(
        cube = cube, grid_system = "MGRS", roi = roi, tiles = "22LBL"
    )
    expect_true(inherits(res_none, "sf"))
    expect_equal(nrow(res_none), 0)

    # case 5: neither roi nor tiles - should still error
    expect_error(
        sits:::.reg_filter_tiles(
            cube = cube, grid_system = "MGRS", roi = NULL, tiles = NULL
        )
    )
})

test_that(".reg_roi_prepare returns one polygon per tile", {
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir,
        progress = FALSE
    )

    # roi == NULL -> geometry of cube tiles (one polygon per tile)
    roi_null <- sits:::.reg_roi_prepare(NULL, cube)
    expect_true(inherits(roi_null, "sf"))
    expect_equal(nrow(roi_null), nrow(cube))

    # roi != NULL -> intersection with cube tiles (one polygon per tile)
    big_roi <- sf::st_buffer(sits:::.roi_as_sf(cube), dist = 50000)
    roi_big <- sits:::.reg_roi_prepare(big_roi, cube)
    expect_true(inherits(roi_big, "sf"))
    expect_equal(nrow(roi_big), nrow(cube))

    # roi without intersection raises an error
    no_inter_roi <- c(
        lon_min = -70, lon_max = -69,
        lat_min = -20, lat_max = -19
    )
    expect_error(sits:::.reg_roi_prepare(no_inter_roi, cube))
})

test_that(".reg_tile_convert filters tiles in early return path", {
    # build a minimal synthetic raster_cube with known MGRS tile
    tile_bbox <- sf::st_bbox(
        sits:::.grid_filter_tiles(
            grid_system = "MGRS", roi = NULL, tiles = "20LKP"
        )
    )
    fi <- tibble::tibble(
        fid = "1", band = "B01", date = as.Date("2020-01-01"),
        xmin = tile_bbox[["xmin"]], ymin = tile_bbox[["ymin"]],
        xmax = tile_bbox[["xmax"]], ymax = tile_bbox[["ymax"]],
        crs = "EPSG:4326", path = "dummy.tif"
    )
    cube <- tibble::tibble(
        source = "AWS", collection = "SENTINEL-2-L2A",
        satellite = "SENTINEL-2", sensor = "MSI",
        tile = c("20LKP", "20LLP"),
        xmin = tile_bbox[["xmin"]], ymin = tile_bbox[["ymin"]],
        xmax = tile_bbox[["xmax"]], ymax = tile_bbox[["ymax"]],
        crs = "EPSG:4326", file_info = list(fi)
    )
    class(cube) <- c("raster_cube", class(cube))

    # grid_system matches cube grid system, so early return path is used
    res <- sits:::.reg_tile_convert(
        cube = cube, grid_system = "MGRS", tiles = "20LKP"
    )
    expect_equal(sits:::.cube_tiles(res), "20LKP")
})

test_that(".reg_tile_convert filters tiles in generic conversion path", {
    # build a minimal synthetic raster_cube with non-MGRS source/collection
    tile_bbox <- sf::st_bbox(
        sits:::.grid_filter_tiles(
            grid_system = "MGRS", roi = NULL, tiles = "20LKP"
        )
    )
    fi <- tibble::tibble(
        fid = "1", band = "B01", date = as.Date("2020-01-01"),
        xmin = tile_bbox[["xmin"]], ymin = tile_bbox[["ymin"]],
        xmax = tile_bbox[["xmax"]], ymax = tile_bbox[["ymax"]],
        crs = "EPSG:4326", path = "dummy.tif"
    )
    cube <- tibble::tibble(
        source = "BDC", collection = "MOD13Q1-6.1",
        satellite = "TERRA", sensor = "MODIS", tile = "012010",
        xmin = tile_bbox[["xmin"]], ymin = tile_bbox[["ymin"]],
        xmax = tile_bbox[["xmax"]], ymax = tile_bbox[["ymax"]],
        crs = "EPSG:4326", file_info = list(fi)
    )
    class(cube) <- c("raster_cube", class(cube))

    # request conversion to MGRS for a specific tile
    res <- sits:::.reg_tile_convert(
        cube = cube, grid_system = "MGRS", tiles = "20LLP"
    )
    expect_equal(sits:::.cube_tiles(res), "20LLP")
})

test_that(".reg_cube_split_assets groups file_info by date and band", {
    # Construct a synthetic file_info whose rows are NOT ordered by date.
    # This exposes a misalignment between .fi_timeline() (sorted dates) and
    # split(fi, groups) when groups are applied to the original row order.
    fi <- tibble::tibble(
        fid = c("T1", "T1", "T2", "T2", "T1", "T1", "T2", "T2"),
        band = c("B01", "B01", "B01", "B01", "B02", "B02", "B02", "B02"),
        date = as.Date(c(
            "2020-01-01", "2020-02-01",
            "2020-01-01", "2020-02-01",
            "2020-01-01", "2020-02-01",
            "2020-01-01", "2020-02-01"
        )),
        xmin = c(1, 1, 2, 2, 1, 1, 2, 2),
        ymin = c(1, 1, 1, 1, 1, 1, 1, 1),
        xmax = c(2, 2, 3, 3, 2, 2, 3, 3),
        ymax = c(2, 2, 2, 2, 2, 2, 2, 2),
        crs = "EPSG:4326",
        path = "dummy.tif"
    )
    # Row order: band, fid, date. Not sorted by date.
    expect_true(all(diff(order(fi$date, fi$fid)) != 0))

    cube <- tibble::tibble(
        source = "AWS",
        collection = "SENTINEL-2-L2A",
        satellite = "SENTINEL-2",
        sensor = "MSI",
        tile = "TILE",
        xmin = 1,
        ymin = 1,
        xmax = 3,
        ymax = 3,
        crs = "EPSG:4326",
        file_info = list(fi)
    )
    class(cube) <- c("raster_cube", class(cube))

    timeline <- as.Date(c("2020-01-01", "2020-02-01"))
    assets <- sits:::.reg_cube_split_assets(
        cube = cube, period = "P1M", timeline = timeline
    )

    expect_equal(nrow(assets), 4)
    expect_setequal(assets[["asset"]], c("B01", "B02"))
    expect_setequal(assets[["feature"]], as.Date(c("2020-01-01", "2020-02-01")))

    expanded <- tidyr::unnest(assets, "file_info", names_sep = "_")
    by_asset <- expanded |>
        dplyr::group_by(.data[["feature"]], .data[["asset"]]) |>
        dplyr::summarise(
            n_rows = dplyr::n(),
            n_tiles = length(unique(paste(
                .data[["file_info_xmin"]], .data[["file_info_ymin"]]
            ))),
            n_dates = length(unique(.data[["file_info_date"]])),
            .groups = "drop"
        )

    expect_true(all(by_asset[["n_rows"]] == 2))
    expect_true(all(by_asset[["n_tiles"]] == 2))
    expect_true(all(by_asset[["n_dates"]] == 1))

    # All rows must belong to their asset's period
    expect_true(all(expanded[["file_info_date"]] == expanded[["feature"]]))
})

test_that("Internal grid systems are not available in the regularization", {
    # Load local cube
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC",
        collection = "MOD13Q1-6.1",
        data_dir = data_dir
    )
    # Try to use "ALPHAEARTH", which is an internal grid system and must
    # not be available
    expect_error(
        suppressWarnings(sits_regularize(
            cube = cube,
            period = "P10D",
            grid_system = "ALPHAEARTH",
            res = 60,
            output_dir = tempdir()
        )),
        regexp = "*invalid grid_system parameter*"
    )
})

test_that("sits_regularize puts neighbour tiles on one lattice", {
    # cells of each column (x) and row (y) of tiles, by exact arithmetic:
    # floor(min / res) * res and ceiling(max / res) * res of the tile;
    # neighbours overlap, so there is no seam
    cases <- list(
        list(overlap = 0L, res = 24,
             x = c(199992, 200664, 200640, 201288, 201264, 201936),
             y = c(8899368, 8900040, 8898720, 8899392, 8898096, 8898744)),
        list(overlap = 0L, res = 37,
             x = c(199985, 200651, 200614, 201317, 201280, 201946),
             y = c(8899351, 8900017, 8898722, 8899388, 8898093, 8898759)),
        list(overlap = 0L, res = 240,
             x = c(199920, 200880, 200640, 201360, 201120, 202080),
             y = c(8899200, 8900160, 8898720, 8899440, 8898000, 8898960)),
        list(overlap = 2L, res = 37,
             x = c(199985, 200651, 200614, 201280, 201243, 201909),
             y = c(8899351, 8900017, 8898722, 8899425, 8898130, 8898796))
    )
    purrr::walk(cases, function(case) {
        cube <- .helper_regularize_tiles(case[["overlap"]])
        output_dir <- tempfile("reg_gdalcubes")
        dir.create(output_dir)
        on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
        # the synthetic cube has no CLOUD band, which gives a warning
        reg_cube <- suppressWarnings(sits_regularize(
            cube = cube, period = "P1D", res = case[["res"]],
            output_dir = output_dir, multicores = 1L, progress = FALSE
        ))
        expect_equal(nrow(reg_cube), 9L)
        slider::slide(reg_cube, function(tile) {
            rast <- .raster_open_rast(.tile_path(tile))
            # tile X<col><row> has the x of its column, the y of its row
            col <- as.integer(substr(.tile_name(tile), 2L, 2L))
            row <- as.integer(substr(.tile_name(tile), 3L, 3L))
            expect_equal(
                .raster_bbox(rast),
                c(xmin = case[["x"]][[2L * col + 1L]],
                  ymin = case[["y"]][[2L * row + 1L]],
                  xmax = case[["x"]][[2L * col + 2L]],
                  ymax = case[["y"]][[2L * row + 2L]]),
                info = paste(.tile_name(tile), "res", case[["res"]])
            )
        })
    })
    # a pixel of 700 m is wider than a tile of 640 m
    cube <- .helper_regularize_tiles(overlap = 0L)
    output_dir <- tempfile("reg_wide")
    dir.create(output_dir)
    on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
    expect_error(suppressWarnings(sits_regularize(
        cube = cube, period = "P1D", res = 700, output_dir = output_dir,
        multicores = 1L, progress = FALSE
    )))
})

test_that("sits_regularize with a ROI takes the cells that hold it", {
    data_dir <- system.file("extdata/raster/mod13q1", package = "sits")
    cube <- sits_cube(
        source = "BDC", collection = "MOD13Q1-6.1", data_dir = data_dir,
        progress = FALSE
    )
    # a rectangle in the CRS of the tile, off the lattice of 500 m
    roi <- sf::st_sf(geometry = sf::st_as_sfc(sf::st_bbox(
        c(xmin = -6060123, xmax = -6040321, ymin = -1300456,
          ymax = -1290789),
        crs = sf::st_crs(.cube_crs(cube))
    )))
    output_dir <- tempfile("reg_roi")
    dir.create(output_dir)
    on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
    reg_cube <- suppressWarnings(sits_regularize(
        cube = cube, period = "P2M", res = 500, roi = roi,
        output_dir = output_dir, multicores = 1L, progress = FALSE
    ))
    rast <- .raster_open_rast(.fi(reg_cube)[["path"]][[1L]])
    # floor(xmin / 500) * 500 and ceiling(xmax / 500) * 500 of the ROI
    expect_equal(
        .raster_bbox(rast),
        c(xmin = -6060500, ymin = -1300500, xmax = -6040000, ymax = -1290500)
    )
    expect_equal(c(.raster_ncols(rast), .raster_nrows(rast)), c(41L, 20L))
    # cells whose centre is outside the ROI have no value
    values <- .raster_get_values(rast)[, 1L]
    xy <- .raster_xy_from_cell(rast, seq_along(values))
    outside <- xy[, 1L] < -6060123 | xy[, 1L] > -6040321 |
        xy[, 2L] < -1300456 | xy[, 2L] > -1290789
    expect_true(any(outside))
    expect_true(all(is.na(values[outside])))
})
