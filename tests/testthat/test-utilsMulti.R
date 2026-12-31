# The Output option can't be set through the wrappers: set by hand, as jamovi does
savedOutput <- function(class, options, data) {
    option <- options$option("obsCoordOV")
    option$value <- list(value = TRUE, vars = list(), synced = list())
    analysis <- class$new(options = options, data = data)
    analysis$init()
    analysis$run()
    analysis$results$obsCoordOV$.__enclos_env__$private
}

test_that("vijSaveColumns() saves a matrix or a list, and respects the option", {
    output <- jmvcore::Output$new(options = jmvcore::Options$new(), name = "x", initInRun = TRUE)
    self <- list(options = list(x = FALSE), results = list(x = output))
    M <- matrix(1:6 / 2, 3, dimnames = list(c("1", "3", "4"), NULL))
    saved <- output$.__enclos_env__$private

    vijSaveColumns(self, "x", M, rownames(M), c("A", "B"), "Text")
    expect_length(saved$.values, 0)

    self$options$x <- TRUE
    vijSaveColumns(self, "x", M, rownames(M), c("A", "B"), "Text", keys = c(2, 5))
    expect_equal(saved$.values, list(c(0.5, 1, 1.5), c(2, 2.5, 3)))
    expect_equal(saved$.rowNums, c(1, 3, 4))
    expect_equal(saved$.keys, c(2, 5))
    expect_equal(saved$.titles, c("A", "B"))
    expect_equal(saved$.descriptions, c("Text", "Text"))
    expect_equal(saved$.measureTypes, c("continuous", "continuous"))

    # Already filled: left as it is
    vijSaveColumns(self, "x", M + 1, rownames(M), c("C", "D"), "Text")
    expect_equal(saved$.titles, c("A", "B"))

    output <- jmvcore::Output$new(options = jmvcore::Options$new(), name = "x", initInRun = TRUE)
    self$results$x <- output
    vijSaveColumns(self, "x", list(factor(c("a", "b"))), 1:2, "G", "Text", measureType = "nominal")
    expect_equal(output$.__enclos_env__$private$.values, list(factor(c("a", "b"))))
    expect_equal(output$.__enclos_env__$private$.measureTypes, "nominal")
})

test_that("PCA and MCA coordinates are saved on the rows of the complete observations", {
    data <- iris
    data[c(2, 10), 1] <- NA
    saved <- savedOutput(principalClass, principalOptions$new(vars = names(iris)[1:4], dimNum = 2), data)
    expect_equal(saved$.rowNums, setdiff(1:150, c(2, 10)))
    expect_equal(saved$.titles, c("Dim 1", "Dim 2"))
    expect_equal(lengths(saved$.values), c(148, 148))
    expect_equal(abs(cor(saved$.values[[1]], prcomp(data[-c(2, 10), 1:4], scale. = TRUE)$x[, 1])), 1)

    data <- data.frame(a = factor(rep(c("x", "y", "z"), 10)), b = factor(rep(c("u", "v"), 15)),
                       c = factor(rep(c("k", "l", "m", "l", "k"), 6)))
    data$a[4] <- NA
    saved <- savedOutput(multcorrespClass, multcorrespOptions$new(vars = names(data), dimNum = 2), data)
    expect_equal(saved$.rowNums, setdiff(1:30, 4))
    expect_equal(saved$.titles, c("Dim 1", "Dim 2"))
    expect_equal(lengths(saved$.values), c(29, 29))
})
