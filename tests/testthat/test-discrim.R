# Same data as the Penguins data set of the module (datasets::penguins: R >= 4.5)
testData <- as.data.frame(datasets::penguins)
penguinVars <- c("bill_len", "bill_dep", "flipper_len", "body_mass")

run_discrim <- function(data = testData, vars = penguinVars, groupVar = "species", ...) {
    do.call(vijMulti::discrim, list(data = data, vars = vars, groupVar = groupVar, ...))
}

# Columns of a table whose names start with prefix, as a matrix without names
columns <- function(table, prefix) {
    df <- table$asDF
    unname(as.matrix(df[startsWith(names(df), prefix)]))
}

notices <- function(results) {
    unlist(lapply(results$items, function(item) if (inherits(item, "Notice")) item$content))
}

# Matrix filled by row, as printed by SPSS
rows <- function(ncol, ...) matrix(c(...), ncol = ncol, byrow = TRUE)

expect_rounded <- function(object, expected, digits = 3) {
    expect_true(all(abs(object - expected) <= 0.5 * 10^-digits + 1e-9))
}

# Private methods, for what the tables don't show
discrim_private <- function(data = testData, vars = penguinVars, groupVar = "species") {
    options <- vijMulti:::discrimOptions$new(vars = vars, groupVar = groupVar)
    vijMulti:::discrimClass$new(options = options, data = data)$.__enclos_env__$private
}

#### Reference values: SPSS (DISCRIMINANT, equal priors), 3 decimals ####

test_that("discrim: descriptives (SPSS)", {
    r <- run_discrim(showGroupStats = TRUE, showGroupMeansTest = TRUE)
    stats <- r$descriptives$groupStatsTable$asDF
    billLen <- stats[1:4, ]
    expect_equal(billLen$n, c(151, 68, 123, 342))
    expect_rounded(billLen$mean, c(38.7914, 48.8338, 47.5049, 43.9219), 4)
    expect_rounded(billLen$sd, c(2.66340, 3.33926, 3.08186, 5.45958), 5)

    means <- r$descriptives$groupMeansTable$asDF
    expect_rounded(means$lambda, c(.292, .320, .222, .330))
    expect_rounded(means$F, c(410.600, 359.789, 594.802, 343.626))
    expect_equal(means$df1, rep(2, 4))
    expect_equal(means$df2, rep(339, 4))
    expect_equal(means$eta2, 1 - means$lambda)
})

test_that("discrim: correlation and covariance matrices (SPSS)", {
    r <- run_discrim(showCorrelations = TRUE, showCovariances = TRUE, showGroupCovariances = TRUE)
    pooledCor <- rows(4, 1, .528, .483, .585, .528, 1, .488, .622, .483, .488, 1, .585, .585, .622, .585, 1)
    expect_rounded(columns(r$matrices$corMatTable, "var:")[1:4, ], pooledCor)
    expect_equal(columns(r$matrices$corMatTable, "var:")[5:8, ],
                 unname(cor(testData[penguinVars], use = "complete.obs")))

    covs <- columns(r$matrices$covTable, "var:")
    expect_rounded(diag(covs[1:4, ]), c(8.761, 1.256, 44.110, 213697.591))     # pooled within-group
    expect_rounded(diag(covs[5:8, ]), c(29.807, 3.900, 197.732, 643131.077))   # total
    groupCovs <- columns(r$matrices$groupCovTable, "var:")
    expect_rounded(groupCovs[5:8, 1], c(11.151, 2.478, 11.231, 659.200))       # Chinstrap
})

test_that("discrim: Box's M test (SPSS)", {
    box <- run_discrim(showBoxTest = TRUE)$matrices$boxTable$asDF
    expect_rounded(box$M, 78.301)
    expect_rounded(box$F, 3.839)
    expect_equal(box$df1, 20)
    expect_rounded(box$df2, 185535.378)
    expect_true(box$p < 0.001)
})

test_that("discrim: functions (SPSS)", {
    r <- run_discrim(showRawCoef = TRUE, showWithinCor = TRUE)
    eigen <- r$functions$eigenTable$asDF
    expect_rounded(eigen$eigenvalue, c(15.019, 2.323))
    expect_rounded(eigen$varProp, c(.866, .134))
    expect_rounded(eigen$canCor, c(.968, .836))
    expect_equal(eigen$eta2, eigen$canCor^2)
    expect_rounded(columns(r$functions$stdCoefTable, "fun:"),
                   rows(2, .261, 1.237, -1.163, .024, .572, -.089, .601, -.791))
    expect_rounded(columns(r$functions$rawCoefTable, "fun:"),
                   rows(2, .088, .418, -1.037, .021, .086, -.013, .001, -.002, -8.860, -8.816))
    expect_rounded(columns(r$functions$corTable, "within:"),
                   rows(2, .276, .743, -.372, .141, .483, .056, .365, -.105))
    expect_rounded(columns(r$functions$centroidsTable, "fun:"),
                   rows(2, -3.289, -1.114, -1.931, 2.950, 5.105, -.264))
})

test_that("discrim: Wilks' lambda (SPSS) and Rao's F (Stata, manova)", {
    wilks <- run_discrim()$functions$wilksTable$asDF
    expect_rounded(wilks$lambda, c(.019, .301))
    expect_equal(wilks$df1, c(8, 3))
    expect_equal(wilks$df2, c(672, 337))
    complete <- testData[complete.cases(testData[penguinVars]), ]
    fit <- summary(manova(as.matrix(complete[penguinVars]) ~ complete$species), test = "Wilks")$stats
    expect_equal(wilks$F[1], fit[1, "approx F"])
})

test_that("discrim: total and within-group correlations between variables and functions", {
    r <- run_discrim(showWithinCor = TRUE)
    p <- discrim_private()
    complete <- testData[complete.cases(testData[penguinVars]), ]
    X <- as.matrix(complete[penguinVars])
    group <- complete$species
    scores <- p$.cda(X, group)$scores
    centerByGroup <- function(M) M - apply(M, 2, function(x) stats::ave(x, group))
    expect_equal(columns(r$functions$corTable, "total:"), unname(cor(X, scores)))
    expect_equal(columns(r$functions$corTable, "within:"), unname(cor(centerByGroup(X), centerByGroup(scores))))
})

test_that("discrim: classification (SPSS)", {
    r <- run_discrim(showClassFun = TRUE, showObservations = TRUE, showMisclassified = TRUE)
    expect_equal(r$classification$priorTable$asDF$prior, rep(1 / 3, 3))
    expect_rounded(columns(r$classification$classFunTable, "coef:"),
                   rows(3, .976, 2.794, 2.072, 9.827, 8.504, 1.139, 5.069, 5.131, 5.781, -.044, -.049, -.034,
                        -510.647, -558.688, -599.538))
    confusion <- r$classification$confusionTable
    expect_equal(columns(confusion, "pred:"), rows(3, 149, 2, 0, 2, 66, 0, 0, 0, 123, 151, 68, 123))
    expect_equal(confusion$asDF$pct, c(149 / 151, 66 / 68, 1, 338 / 342))

    wrong <- r$classification$obsTable$asDF
    expect_equal(as.character(wrong$obs), c("74", "130", "297", "307"))
    expect_equal(wrong$predicted, c("Chinstrap", "Chinstrap", "Adelie", "Adelie"))
    expect_equal(r$classification$obsTable$title, "Misclassified Observations")
    expect_false("wrong" %in% names(r$classification$obsTable$notes))
    expect_rounded(wrong$dist2[2], 9.459)
    expect_rounded(wrong$p, c(.138, .009, .181, .121))
    expect_rounded(c(wrong$`post:Chinstrap`[1:2], wrong$`post:Adelie`[3:4]), c(.719, .652, .780, .650))
})

test_that("discrim: misclassified observations are marked in the full observation table", {
    table <- run_discrim(showObservations = TRUE)$classification$obsTable
    expect_equal(table$title, "Classification of Observations")
    expect_equal(as.character(table$asDF$obs[endsWith(table$asDF$predicted, "*")]), "74")   # first 100 rows
    expect_true("wrong" %in% names(table$notes))
    expect_match(table$notes$p$note, "(df = 2)", fixed = TRUE)
})

#### Classification: comparison with MASS ####

test_that("discrim: posterior probabilities and leave-one-out are those of MASS", {
    p <- discrim_private()
    complete <- testData[complete.cases(testData[penguinVars]), ]
    X <- as.matrix(complete[penguinVars])
    group <- complete$species
    res <- p$.cda(X, group)
    for (prior in list(rep(1 / 3, 3), as.vector(table(group)) / length(group))) {
        expect_equal(unname(p$.posterior(p$.distances(res), prior)),
                     unname(predict(MASS::lda(X, group), X, prior = prior)$posterior))
        expect_equal(unname(p$.crossValidate(X, group, res, prior)),
                     unname(MASS::lda(X, group, prior = prior, CV = TRUE)$posterior))
    }
})

test_that("discrim: proportional prior probabilities only change the classification", {
    equal <- run_discrim(showCrossVal = TRUE, showClassFun = TRUE)
    prop <- run_discrim(showCrossVal = TRUE, showClassFun = TRUE, prior = "proportional")
    expect_equal(prop$functions$eigenTable$asDF, equal$functions$eigenTable$asDF)
    expect_equal(prop$functions$stdCoefTable$asDF, equal$functions$stdCoefTable$asDF)
    expect_equal(prop$classification$priorTable$asDF$prior, c(151, 68, 123) / 342)
    # Only the constants of the classification functions
    a <- columns(equal$classification$classFunTable, "coef:")
    b <- columns(prop$classification$classFunTable, "coef:")
    expect_equal(b[1:4, ], a[1:4, ])
    expect_equal(b[5, ] - a[5, ], log(c(151, 68, 123) / 342 * 3))
    # 4 errors, 5 in leave-one-out
    expect_equal(prop$classification$confusionTable$asDF$pct[4], 338 / 342)
    expect_equal(prop$classification$crossValTable$asDF$pct[4], 337 / 342)
})

test_that("discrim: each observation lies in the classification region of its predicted group", {
    p <- discrim_private()
    complete <- testData[complete.cases(testData[penguinVars]), ]
    res <- p$.cda(as.matrix(complete[penguinVars]), complete$species)
    groups <- levels(complete$species)
    inside <- function(point, poly) {   # convex polygon
        nxt <- poly[c(2:nrow(poly), 1), ]
        side <- (nxt$x - poly$x) * (point[2] - poly$y) - (nxt$y - poly$y) * (point[1] - poly$x)
        all(side >= -1e-9) || all(side <= 1e-9)
    }
    for (prior in list(rep(1 / 3, 3), c(.98, .01, .01))) {
        regions <- p$.regions(res$centroids, prior, groups, range(res$scores[, 1]), range(res$scores[, 2]))
        predicted <- groups[max.col(p$.posterior(p$.distances(res), prior))]
        found <- vapply(seq_len(nrow(res$scores)), function(i)
            inside(res$scores[i, ], regions[regions$group == predicted[i], ]), logical(1))
        expect_true(all(found))
    }
})

#### Missing values, saved columns ####

test_that("discrim: observations without a group are classified but not used in the model", {
    missData <- testData
    missData$species[c(1, 200)] <- NA
    r <- run_discrim(missData, showObservations = TRUE)
    without <- run_discrim(testData[-c(1, 200), ])
    expect_equal(r$functions$eigenTable$asDF, without$functions$eigenTable$asDF)
    expect_equal(r$casesTable$asDF$n, c(344, 2, 342, 340, 2))
    obs <- r$classification$obsTable$asDF
    expect_equal(nrow(obs), 100)
    expect_equal(obs$group[1], "(Missing)")
    expect_equal(obs$predicted[1], "Adelie")
    expect_equal(sum(is.na(r$plots$obsPlot$state$obsData$group)), 2)
})

test_that("discrim: saved columns", {
    missData <- testData
    missData$species[c(1, 200)] <- NA
    options <- vijMulti:::discrimOptions$new(vars = penguinVars, groupVar = "species")
    for (name in c("predictedOV", "scoresOV", "posteriorOV", "distanceOV")) {
        option <- options$option(name)
        option$value <- list(value = TRUE, vars = list(), synced = list())
    }
    analysis <- vijMulti:::discrimClass$new(options = options, data = missData)
    analysis$run()
    saved <- function(name) analysis$results[[name]]$.__enclos_env__$private
    complete <- which(complete.cases(missData[penguinVars]))

    expect_equal(saved("predictedOV")$.rowNums, complete)
    predicted <- saved("predictedOV")$.values[[1]]
    expect_equal(levels(predicted), levels(testData$species))
    expect_equal(as.character(predicted[1]), "Adelie")
    expect_equal(saved("scoresOV")$.titles, c("Score 1", "Score 2"))
    expect_equal(saved("posteriorOV")$.titles, c("P(Adelie)", "P(Chinstrap)", "P(Gentoo)"))
    expect_equal(Reduce(`+`, saved("posteriorOV")$.values), rep(1, length(complete)))
    expect_equal(saved("distanceOV")$.values[[2]], pchisq(saved("distanceOV")$.values[[1]], 2, lower.tail = FALSE))

    # Scores and probabilities retain the original data order, including supplementary rows.
    X <- as.matrix(missData[complete, penguinVars])
    group <- missData$species[complete]
    active <- !is.na(group)
    p <- discrim_private(data = missData)
    res <- p$.cda(X[active, , drop = FALSE], group[active])
    expect_equal(unname(do.call(cbind, saved("scoresOV")$.values)), unname(p$.scores(res, X)))
    fit <- MASS::lda(X[active, , drop = FALSE], group[active])
    expected <- predict(fit, X, prior = rep(1 / nlevels(group), nlevels(group)))$posterior
    expect_equal(unname(do.call(cbind, saved("posteriorOV")$.values)), unname(expected))
})

#### Limit cases ####

test_that("discrim: the results don't depend on the units", {
    scaled <- testData
    scaled$body_mass <- scaled$body_mass * 1e6
    scaled$bill_len <- scaled$bill_len / 1e6
    a <- run_discrim(showBoxTest = TRUE, showCrossVal = TRUE)
    b <- run_discrim(scaled, showBoxTest = TRUE, showCrossVal = TRUE)
    expect_equal(b$functions$eigenTable$asDF, a$functions$eigenTable$asDF)
    expect_equal(b$functions$stdCoefTable$asDF, a$functions$stdCoefTable$asDF)
    expect_equal(b$matrices$boxTable$asDF, a$matrices$boxTable$asDF)
    expect_equal(b$classification$crossValTable$asDF, a$classification$crossValTable$asDF)
})

test_that("discrim: single function (plots with a single axis)", {
    twoGroups <- droplevels(testData[testData$species != "Gentoo", ])
    r <- run_discrim(twoGroups, showVarPlot = TRUE, xaxis = 1, yaxis = 2)
    expect_equal(nrow(r$functions$eigenTable$asDF), 1)
    # Plots with a single axis, whatever X-Axis and Y-Axis; the densities only on request
    expect_true(r$plots$obsPlot$visible)
    expect_true(r$plots$varPlot$visible)
    expect_false(r$plots$densPlot$visible)
    expect_null(notices(r))
    expect_equal(r$plots$varPlot$title, "Correlations with Function 1")
    expect_equal(r$plots$varPlot$state$varData$x, unname(columns(r$functions$corTable, "total")[, 1]))
    expect_equal(nrow(r$plots$obsPlot$state$obsData), sum(complete.cases(twoGroups[penguinVars])))

    outDec <- options(OutDec = ",")
    plot <- suppressMessages(r$plots$obsPlot$plot$fun())
    options(outDec)
    expect_match(plot$labels$x, "Function 1 \\(100\\s?%")
    expect_equal(plot$labels$y, "species")

    oneVar <- run_discrim(vars = "bill_len")
    expect_equal(nrow(oneVar$functions$eigenTable$asDF), 1)
})

test_that("discrim: single function, the regions agree with the classification", {
    for (prior in c("equal", "proportional")) {
        # Three groups and one variable: unequal sizes, two thresholds at most
        r <- run_discrim(vars = "bill_len", showRegions = TRUE, showConfusion = TRUE, prior = prior)
        state <- r$plots$obsPlot$state
        regions <- discrim_private()$.regions(state$centroids, state$prior, levels(state$obsData$group), c(-10, 10), c(0, 1))
        obs <- state$obsData[!is.na(state$obsData$group), ]
        predicted <- vapply(obs$x, function(x) {
            inside <- vapply(split(regions$x, regions$group), function(b) length(b) > 0 && x > min(b) && x < max(b), TRUE)
            names(which(inside))
        }, "")
        confusion <- unname(columns(r$classification$confusionTable, "pred")[1:3, ])
        expect_equal(unname(unclass(table(obs$group, factor(predicted, levels(obs$group))))), confusion, ignore_attr = TRUE)
    }
})

test_that("discrim: unusual names of groups and variables", {
    # The columns of the tables are named after them
    tables <- function(names, lost) {
        data <- testData[c("bill_len", "bill_dep", "body_mass", "species")]
        names(data)[1:3] <- names
        levels(data$species) <- names
        if (lost)
            data[[1]][data$species == names[2]] <- NA
        r <- run_discrim(data, names, showCorrelations = TRUE, showClassFun = TRUE, showConfusion = TRUE,
                         showObservations = TRUE)
        list(columns(r$matrices$corMatTable, "var:"), columns(r$classification$classFunTable, "coef:"),
             columns(r$classification$confusionTable, "pred:"), columns(r$classification$obsTable, "post:"))
    }
    for (lost in c(FALSE, TRUE)) {
        expected <- tables(c("x1", "x2", "x3"), lost)
        expect_equal(vapply(expected, ncol, 1L), if (lost) c(3, 2, 2, 2) else c(3, 3, 3, 3))
        expect_equal(tables(c("\u65e5\u672c\u8a9e", "-+%/;:", " a, b.c "), lost), expected)
        expect_equal(tables(c("Total", "\"q\" \\ `t`", "$x[1]"), lost), expected)
    }
})

test_that("discrim: a group without complete observations is ignored", {
    lostData <- testData
    lostData$bill_len[lostData$species == "Chinstrap"] <- NA
    r <- run_discrim(lostData, showClassFun = TRUE)
    expect_match(notices(r), "ignored: Chinstrap", all = FALSE)
    expect_equal(r$classification$priorTable$asDF$prior, c(.5, .5))
    expect_equal(names(r$classification$classFunTable$asDF), c("var", "coef:Adelie", "coef:Gentoo"))
})

test_that("discrim: blocks of rows marked as in jmv::conttables", {
    marks <- function(table) vapply(seq_len(table$rowCount), function(row) table$getCell(rowNo = row, col = 1)$format, 1)
    begin <- jmvcore::Cell.BEGIN_GROUP
    end <- jmvcore::Cell.END_GROUP
    both <- jmvcore::Cell.BEGIN_END_GROUP
    lostData <- testData
    lostData$bill_len[lostData$species == "Chinstrap"] <- NA
    for (nGroups in 3:2) {  # the rows are created again when a group is ignored
        r <- run_discrim(if (nGroups == 3) testData else lostData, showGroupStats = TRUE, showCorrelations = TRUE,
                         showCovariances = TRUE, showGroupCovariances = TRUE, showConfusion = TRUE, showCrossVal = TRUE)
        # One block per variable, matrix or group: opened on its first row, closed on its last
        expect_equal(marks(r$descriptives$groupStatsTable), rep(c(begin, rep(0, nGroups - 1), end), 4))
        expect_equal(marks(r$matrices$corMatTable), rep(c(begin, 0, 0, end), 2))
        expect_equal(marks(r$matrices$covTable), rep(c(begin, 0, 0, end), 2))
        expect_equal(marks(r$matrices$groupCovTable), rep(c(begin, 0, 0, end), nGroups))
        # A single block: only the total is marked
        expect_equal(marks(r$classification$confusionTable), c(rep(0, nGroups), both))
        expect_equal(marks(r$classification$crossValTable), c(rep(0, nGroups), both))
        expect_equal(marks(r$functions$centroidsTable), rep(0, nGroups))
    }
    # Two variables with the same description are still two blocks
    sameData <- testData
    attr(sameData$bill_len, "jmv-desc") <- attr(sameData$bill_dep, "jmv-desc") <- "Bill"
    r <- run_discrim(sameData, penguinVars[1:2], showGroupStats = TRUE, descAsVarName = TRUE)
    expect_equal(r$descriptives$groupStatsTable$asDF$var, rep("Bill", 8))
    expect_equal(marks(r$descriptives$groupStatsTable), rep(c(begin, 0, 0, end), 2))
})

test_that("discrim: fewer functions than expected (aligned centroids)", {
    base <- scale(as.matrix(iris[1:50, 1:2]), scale = FALSE)
    data <- as.data.frame(rbind(base, sweep(base, 2, c(-1, -2)), sweep(base, 2, c(-2, -4))))
    data$group <- factor(rep(c("a", "b", "c"), each = 50))
    r <- run_discrim(data, names(data)[1:2], "group", showObsPlot = FALSE, showVarPlot = FALSE)
    expect_equal(r$functions$eigenTable$rowCount, 1)
    visible <- vapply(r$functions$stdCoefTable$columns, function(column) column$visible, NA)
    expect_equal(names(visible)[visible], c("var", "fun:1"))
})

test_that("discrim: no function is lost when a group is very far from the others", {
    base <- data.frame(x = c(1, 1, -1, -1), y = c(1, -1, 1, -1))
    data <- rbind(base, base + rep(c(0, 1), each = 4), base + rep(c(1e4, 0.5), each = 4))
    data$group <- factor(rep(c("a", "b", "c"), each = 4))
    r <- run_discrim(data, c("x", "y"), "group", showObsPlot = FALSE, showVarPlot = FALSE)
    # Second function: y only, between SS = 4 * (0.5^2 + 0.5^2), within SS = 12
    expect_equal(r$functions$eigenTable$asDF$eigenvalue[2], 2 / 12)
})

test_that("discrim: group of a single observation", {
    complete <- testData[complete.cases(testData[penguinVars]), ]
    single <- complete[c(1:50, 152:153, which(complete$species == "Chinstrap")[1:50]), ]
    single <- single[-52, ]
    expect_equal(sum(single$species == "Gentoo"), 1)
    r <- run_discrim(single, showCrossVal = TRUE, showBoxTest = TRUE, showGroupStats = TRUE)
    expect_equal(r$classification$confusionTable$asDF$n[4], 101)
    expect_equal(r$classification$crossValTable$asDF$n[4], 100)
    expect_equal(names(r$classification$crossValTable$notes), c("method", "excluded"))
    expect_true(is.na(r$matrices$boxTable$asDF$M))
})

test_that("discrim: Box's M test, second F approximation (c2 < c1^2)", {
    # Always used with a single variable. Groups with the given variances
    box <- function(n, variances) {
        z <- as.vector(scale(seq_len(n)^2))
        data <- data.frame(x = as.vector(outer(z, sqrt(variances)) + rep(seq_along(variances), each = n)),
                           group = factor(rep(seq_along(variances), each = n)))
        list(data = data, table = run_discrim(data, "x", "group", showBoxTest = TRUE)$matrices$boxTable$asDF)
    }
    # Reference: statsmodels (test_cov_oneway, pull request 11771)
    three <- box(8, c(0.3, 0.25, 3.1))$table
    expect_rounded(three$F, 6.8171, 4)
    expect_rounded(three$p, 0.001147, 6)
    # Two groups of the same size: close to the exact F test of two variances
    two <- box(5, c(1, 10))
    expect_equal(two$table$p, var.test(x ~ group, two$data)$p.value, tolerance = 0.01)
})

test_that("discrim: Box's M with a very small variance in one group", {
    # Not a singularity (e.g. a concentration, close to 0 in one group and very large in another)
    smallData <- testData[complete.cases(testData[penguinVars]), ]
    adelie <- smallData$species == "Adelie"
    smallData$bill_len[adelie] <- 30 + smallData$bill_len[adelie] * 1e-6
    r <- run_discrim(smallData, showBoxTest = TRUE)
    X <- as.matrix(smallData[penguinVars])
    df <- as.vector(table(smallData$species)) - 1
    logDet <- function(S) as.vector(determinant(S)$modulus)
    covs <- lapply(levels(smallData$species), function(g) cov(X[smallData$species == g, ]))
    pooled <- Reduce(`+`, Map(`*`, covs, df)) / sum(df)
    expect_equal(r$matrices$boxTable$asDF$M, sum(df) * logDet(pooled) - sum(df * sapply(covs, logDet)), tolerance = 1e-6)
})

test_that("discrim: Box's M with a singular covariance matrix in one group", {
    singularNote <- function(data) {
        table <- run_discrim(data, showBoxTest = TRUE)$matrices$boxTable
        expect_true(is.na(table$asDF$M))
        table$notes$singular$note
    }
    adelie <- which(testData$species == "Adelie")
    # Constant variable: its computed standard deviation is 6e-17, not 0
    constData <- testData
    constData$bill_len[adelie] <- 0.1
    expect_match(singularNote(constData), "group(s): Adelie.", fixed = TRUE)
    # Collinear variables in this group only
    colData <- testData
    colData$bill_len[adelie] <- 2 * colData$bill_dep[adelie]
    expect_match(singularNote(colData), "group(s): Adelie.", fixed = TRUE)
})

test_that("discrim: collinear and nearly collinear variables", {
    colData <- testData
    colData$sum <- colData$bill_len + colData$bill_dep
    expect_error(run_discrim(colData, vars = c(penguinVars, "sum")), "collinear within groups")
    set.seed(1)
    colData$copy <- colData$bill_len + rnorm(344, sd = 0.05)
    expect_match(notices(run_discrim(colData, vars = c(penguinVars, "copy"))), "nearly collinear.*bill_len, copy", all = FALSE)
    expect_null(notices(run_discrim()))
})

test_that("discrim: errors", {
    expect_error(run_discrim(testData[testData$species == "Adelie", ]), "at least two groups")
    constData <- testData
    constData$code <- as.integer(constData$species)
    expect_error(run_discrim(constData, vars = c("bill_len", "code")), "constant within each group.*code")
    expect_error(run_discrim(testData[c(1:3, 153:154, 277), ]), "Not enough complete observations")
    sameMeans <- data.frame(species = factor(rep(c("a", "b"), each = 4)), x = rep(1:4, 2))
    expect_error(run_discrim(sameMeans, vars = "x"), "group means may be identical")
    expect_error(run_discrim(yaxis = 3), "cannot be greater than the number of functions (2)", fixed = TRUE)
    expect_error(run_discrim(xaxis = 2), "cannot be equal")
})

test_that("discrim: variable and group names with special characters", {
    named <- setNames(testData[c("species", penguinVars)], c("the group", "bill len", "a+b", "x{n}", "%"))
    levels(named$`the group`) <- c("Total", "{n}", "a, b *")
    r <- run_discrim(named, vars = names(named)[-1], groupVar = "the group", showObservations = TRUE)
    expect_equal(r$functions$eigenTable$asDF, run_discrim()$functions$eigenTable$asDF)
    expect_equal(r$classification$confusionTable$asDF$group, c("Total", "{n}", "a, b *", "Total"))
})

test_that("discrim: help message as long as a variable is missing (before jamovi 29)", {
    skip_if(tryCatch(utils::packageVersion("jmv") >= "29", error = function(e) FALSE), "help pages instead (jamovi 29+)")
    help <- function(...) {
        options <- vijMulti:::discrimOptions$new(...)
        analysis <- vijMulti:::discrimClass$new(options = options, data = testData)
        analysis$init()
        unlist(lapply(analysis$results$items, function(item) if (inherits(item, "Html")) item$content))
    }
    expect_match(help(vars = penguinVars), "Canonical Discriminant Analysis")
    expect_match(help(groupVar = "species"), "Canonical Discriminant Analysis")
    expect_null(help(vars = penguinVars, groupVar = "species"))
})

test_that("discrim: tables prepared from the variables alone, without a group (jamovi 29)", {
    local_mocked_bindings(vijHelpMessage = function(...) NULL, .package = "vijMulti")
    options <- vijMulti:::discrimOptions$new(
        vars = penguinVars, groupVar = NULL, showGroupStats = TRUE, showGroupMeansTest = TRUE,
        showCorrelations = TRUE, showCovariances = TRUE, showGroupCovariances = TRUE, showBoxTest = TRUE,
        showEigenvalues = TRUE, showWilks = TRUE, showStdCoef = TRUE, showRawCoef = TRUE, showTotalCor = TRUE,
        showWithinCor = TRUE, showCentroids = TRUE, showClassFun = TRUE, showConfusion = TRUE,
        showCrossVal = TRUE, showObservations = TRUE)
    analysis <- vijMulti:::discrimClass$new(options = options, data = testData)
    analysis$init()
    analysis$run()
    r <- analysis$results
    expect_equal(analysis$status, "complete")
    expect_equal(r$casesTable$asDF$cases[1], "Total")
    expect_equal(r$functions$stdCoefTable$asDF$var, penguinVars)
    expect_equal(ncol(columns(r$functions$stdCoefTable, "fun:")), 1)
    expect_equal(r$functions$eigenTable$rowCount, 1)
    expect_equal(r$matrices$corMatTable$rowCount, 8)
    expect_equal(r$functions$centroidsTable$rowCount, 0)
    expect_equal(r$classification$confusionTable$rowCount, 1)
})

#### Plots ####

test_that("discrim: observation plot", {
    expect_plot_snapshot("discrim-obsPlot", run_discrim()$plots$obsPlot)
})

test_that("discrim: observation plot with regions and an observation without a group", {
    missData <- testData
    missData$species[1] <- NA
    r <- run_discrim(missData, showRegions = TRUE, prior = "proportional", colorPalette = "Set1", legendPosition = "bottom")
    expect_plot_snapshot("discrim-obsPlot-regions", r$plots$obsPlot)
})

test_that("discrim: correlation circle", {
    expect_plot_snapshot("discrim-varPlot", run_discrim(showVarPlot = TRUE)$plots$varPlot)
})

test_that("discrim: histograms and densities", {
    r <- run_discrim(showHistograms = TRUE, showDensities = TRUE)
    expect_plot_snapshot("discrim-histPlot", r$plots$histPlot)
    expect_plot_snapshot("discrim-densPlot", r$plots$densPlot)
})

test_that("discrim: the axis titles follow the decimal symbol of jamovi", {
    r <- run_discrim(showVarPlot = TRUE)
    # As jamovi does: OutDec is set while drawing, not during .run()
    outDec <- options(OutDec = ",")
    on.exit(options(outDec))
    for (image in list(r$plots$obsPlot, r$plots$varPlot)) {
        plot <- suppressMessages(image$plot$fun())
        expect_match(plot$labels$x, "Function 1 \\(86,6\\s?%")
        expect_match(plot$labels$y, "Function 2 \\(13,4\\s?%")
    }
})

test_that("discrim: plots with a single function", {
    skip_on_cran()
    # Two groups, and penguins without a known sex
    r <- run_discrim(groupVar = "sex", showVarPlot = TRUE, showRegions = TRUE)
    expect_plot_snapshot("discrim-obsPlot-single", r$plots$obsPlot)
    expect_plot_snapshot("discrim-varPlot-single", r$plots$varPlot)
})

test_that("discrim: wrong axes are rejected before any table is filled", {
    analysis <- function(...) {
        options <- vijMulti:::discrimOptions$new(vars = penguinVars, groupVar = "species", ...)
        a <- vijMulti:::discrimClass$new(options = options, data = testData)
        a$init()
        a
    }
    for (axes in list(c(1, 3), c(2, 2))) {
        a <- analysis(xaxis = axes[1], yaxis = axes[2])
        expect_error(a$run(), "X-Axis and Y-Axis cannot be")
        expect_true(all(is.na(a$results$functions$eigenTable$asDF$eigenvalue)))
    }
    # Not used without the plots
    a <- analysis(xaxis = 1, yaxis = 3, showObsPlot = FALSE)
    expect_no_error(a$run())
})

test_that("hidden tables are left empty, and each table is the same alone or with the others", {
    flags <- c("showCases", "showGroupStats", "showGroupMeansTest", "showCorrelations", "showCovariances",
               "showGroupCovariances", "showBoxTest", "showEigenvalues", "showWilks", "showStdCoef",
               "showRawCoef", "showTotalCor", "showCentroids", "showClassFun", "showConfusion",
               "showCrossVal", "showObservations")
    tables <- function(on) {
        args <- as.list(stats::setNames(flags %in% on, flags))
        options <- do.call(discrimOptions$new, c(list(vars = names(iris)[1:4], groupVar = "Species"), args))
        analysis <- discrimClass$new(options = options, data = iris)
        analysis$init()
        analysis$run()
        r <- analysis$results
        items <- c(list(r$casesTable), r$descriptives$items, r$matrices$items, r$functions$items, r$classification$items)
        stats::setNames(items, vapply(items, function(item) item$name, ""))
    }
    all <- tables(flags)
    expect_true(all(vapply(all, function(table) table$visible && table$rowCount > 0, NA)))
    for (flag in flags) {
        for (table in tables(flag)) {
            if (table$visible)
                expect_equal(table$asDF, all[[table$name]]$asDF, info = paste(flag, table$name))
            else if (table$name != "boxTable")      # its only row is declared in discrim.r.yaml
                expect_equal(table$rowCount, 0, info = paste(flag, table$name))
        }
    }
})
