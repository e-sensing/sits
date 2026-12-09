# Writes 3 x 3 tiles of 64 x 64 pixels of 10 m, neighbours overlapping by
# `overlap` pixels, as a local Sentinel-2 cube of one date. The origin
# (200003, 8900017) is off the lattice of every resolution the tests use.
# The value of a pixel is its id in the mosaic of the 9 tiles, so pixels of
# two tiles at the same place have the same value.
.helper_regularize_tiles <- function(overlap) {
    data_dir <- tempfile("reg_tiles")
    dir.create(data_dir)
    step <- 64L - overlap
    tiles <- expand.grid(col = 0:2, row = 0:2)
    purrr::pwalk(tiles, function(col, row) {
        xmin <- 200003 + col * step * 10
        ymax <- 8900017 - row * step * 10
        rast <- .raster_new_rast(
            nrows = 64L, ncols = 64L, xmin = xmin, xmax = xmin + 640,
            ymin = ymax - 640, ymax = ymax, nlayers = 1L, crs = "EPSG:32720"
        )
        # cell values in row order: row of the mosaic times 192, plus column
        ids <- outer(
            row * step + 0:63, col * step + 0:63,
            function(r, c) r * 192L + c + 1L
        )
        rast <- .raster_set_values(rast, matrix(as.vector(t(ids))))
        file <- sprintf("S2_SYN_X%d%d_B04_2020-01-01.tif", col, row)
        .raster_write_rast(
            rast, file.path(data_dir, file), data_type = "INT2U",
            overwrite = TRUE, missing_value = 0L
        )
    })
    sits_cube(
        source = "MPC", collection = "SENTINEL-2-L2A", data_dir = data_dir,
        bands = "B04", progress = FALSE
    )
}
