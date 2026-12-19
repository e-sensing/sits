test_that("File name - Windows separator", {
    # normalizePath() and tempfile() return this form on Windows
    win <- "C:\\Users\\u\\results\\S2_x_variance_v1.tif"
    expect_identical(.file_base(win), "S2_x_variance_v1.tif")
    expect_identical(.file_sans_ext(win), "S2_x_variance_v1")
    expect_identical(.file_ext(win), "tif")
    expect_identical(.file_pattern(win, suffix = "_block"),
                     "S2_x_variance_v1_block")
    # the other forms keep their base name
    files <- c(
        "C:\\Users\\u\\results/B04.tif",
        "/home/u/results/B04.tif",
        "https://host.org/a/b/B04.tif?sig=abc&se=2026",
        "/vsicurl/https://host.org/a/B04.tif",
        "B04.tif"
    )
    expect_identical(.file_base(files), rep("B04.tif", 5L))
})
