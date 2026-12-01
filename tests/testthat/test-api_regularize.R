test_that("Regularize grid - cells of res hold the tile or ROI", {
    # MGRS tile 20LKP: its corner 199980 is not a multiple of 240 m
    tile <- list(
        xmin = 199980, xmax = 309780, ymin = 8790220, ymax = 8900020,
        crs = "EPSG:32720"
    )
    grid <- .reg_grid_bbox(tile, res = 240)
    expect_equal(
        unlist(grid[c("xmin", "xmax", "ymin", "ymax", "ncols", "nrows")]),
        c(xmin = 199920, xmax = 309840, ymin = 8790000, ymax = 8900160,
          ncols = 458, nrows = 459)
    )
    # at 10 m the corner is on the lattice, so the tile keeps its grid
    grid <- .reg_grid_bbox(tile, res = 10)
    expect_equal(
        unlist(grid[c("xmin", "xmax", "ymin", "ymax", "ncols", "nrows")]),
        c(xmin = 199980, xmax = 309780, ymin = 8790220, ymax = 8900020,
          ncols = 10980, nrows = 10980)
    )
    # 8900017 is 240541 x 37 exactly, so a float error must not add a row
    tile <- list(
        xmin = 200003, xmax = 200643, ymin = 8899377, ymax = 8900017,
        crs = "EPSG:32720"
    )
    grid <- .reg_grid_bbox(tile, res = 37)
    expect_equal(
        unlist(grid[c("xmin", "xmax", "ymin", "ymax", "ncols", "nrows")]),
        c(xmin = 199985, xmax = 200651, ymin = 8899351, ymax = 8900017,
          ncols = 18, nrows = 18)
    )
    # a ROI inside the tile takes the cells that hold it, not the tile
    roi <- .bbox_as_sf(list(
        xmin = 200100, xmax = 200500, ymin = 8899500, ymax = 8899900,
        crs = "EPSG:32720"
    ))
    grid <- .reg_grid_bbox(tile, res = 37, roi = roi)
    expect_equal(
        unlist(grid[c("xmin", "xmax", "ymin", "ymax", "ncols", "nrows")]),
        c(xmin = 200096, xmax = 200503, ymin = 8899499, ymax = 8899906,
          ncols = 11, nrows = 11)
    )
})

test_that("Regularize grid - res wider than a tile is an error", {
    # the synthetic tiles are 640 m wide
    cube <- .helper_regularize_tiles(overlap = 0L)
    expect_error(.reg_check_res(cube, res = 700))
    expect_no_error(.reg_check_res(cube, res = 640))
})

test_that("Regularize grid - GDAL path puts neighbour tiles on one grid", {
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
        res <- case[["res"]]
        cube <- .helper_regularize_tiles(case[["overlap"]])
        output_dir <- tempfile("reg_gdal")
        dir.create(output_dir)
        on.exit(unlink(output_dir, recursive = TRUE), add = TRUE)
        reg_cube <- .reg_cube(
            cube = cube, timeline = NULL, res = res, roi = NULL,
            period = "P1D", output_dir = output_dir, progress = FALSE
        )
        cells <- slider::slide_dfr(reg_cube, function(tile) {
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
                info = paste(.tile_name(tile), "res", res)
            )
            values <- .raster_get_values(rast)[, 1L]
            valid <- which(!is.na(values))
            xy <- .raster_xy_from_cell(rast, valid)
            tibble::tibble(x = xy[, 1L], y = xy[, 2L], value = values[valid])
        })
        # each value is the id of the source pixel under the cell centre
        source_col <- floor((cells[["x"]] - 200003) / 10)
        source_row <- floor((8900017 - cells[["y"]]) / 10)
        expect_equal(cells[["value"]], source_row * 192 + source_col + 1)
        # every cell of the lattice whose centre lies on the mosaic has a
        # value in some tile
        side <- (3 * 64 - 2 * case[["overlap"]]) * 10
        centre_x <- (seq(floor(200003 / res), ceiling((200003 + side) / res))
                     + 0.5) * res
        centre_y <- (seq(floor((8900017 - side) / res), ceiling(8900017 / res))
                     + 0.5) * res
        centre_x <- centre_x[centre_x < 200003 + side & centre_x > 200003]
        centre_y <- centre_y[centre_y > 8900017 - side & centre_y < 8900017]
        lattice <- expand.grid(x = centre_x, y = centre_y)
        expect_true(all(
            paste(lattice[["x"]], lattice[["y"]]) %in%
                paste(round(cells[["x"]], 6L), round(cells[["y"]], 6L))
        ), info = paste("gap at res", res))
    })
})
