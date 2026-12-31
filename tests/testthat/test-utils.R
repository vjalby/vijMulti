test_that("fixed-length palettes are interpolated beyond their number of colors", {
    theme <- list(palette = "jmv")
    for (pal in c("Set1", "ggsci::jama", "custom::lemovice")) {
        palette <- vijColorPalette(pal, "fill", theme)
        nl <- vijColorPaletteNlevels(palette)
        # Within the palette: exact colors, in order
        expect_equal(palette(nl)[1:3], palette(3))
        # Beyond: no NA, no duplicate, no warning
        expect_no_warning(colors <- palette(nl + 3))
        expect_length(colors, nl + 3)
        expect_false(anyNA(colors))
        expect_equal(anyDuplicated(colors), 0)
    }
})

test_that("vijGetVarName() returns the description only when asked, and if there is one", {
    data <- data.frame(`a b` = 1, c = 2, check.names = FALSE)
    attr(data[["a b"]], "jmv-desc") <- "Description"
    fakeSelf <- function(desc) list(options = list(descAsVarName = desc), data = data)
    expect_equal(vijGetVarName(fakeSelf(TRUE), "a b"), "Description")
    expect_equal(vijGetVarName(fakeSelf(TRUE), "c"), "c")
    expect_equal(vijGetVarName(fakeSelf(FALSE), "a b"), "a b")
    expect_null(vijGetVarName(fakeSelf(TRUE), NULL))
    expect_equal(vapply(c("a b", "c"), vijGetVarName, character(1), self = fakeSelf(TRUE), USE.NAMES = FALSE),
                 c("Description", "c"))
})
