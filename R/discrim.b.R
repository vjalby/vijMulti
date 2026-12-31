
# This file is a generated template, your changes will not be overwritten

discrimClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "discrimClass",
    inherit = discrimBase,
    private = list(
        .init = function() {
            if (length(self$options$vars) == 0) {
                private$.showHelpMessage()
                return()
            }
            # Layout from the declared levels. .run() rebuilds the rows and hides the extra columns
            # when fewer groups or functions are left.
            # Without a grouping variable: what the variables alone define, and the first function
            hasGroup <- !is.null(self$options$groupVar)
            groups <- if (hasGroup) levels(self$data[[self$options$groupVar]]) else character(0)
            nFun <- max(1, min(length(groups) - 1, length(self$options$vars)))
            private$.initColumns(nFun, groups)
            private$.initRows(groups, nFun)
            if (hasGroup)
                private$.initPlots(length(groups), nFun)
            else
                private$.showHelpMessage()      # last: it hides the tables (before jamovi 29)
        },
        .run = function() {
            if (length(self$options$vars) == 0 || is.null(self$options$groupVar) || nrow(self$data) == 0)
                return()

            vars <- self$options$vars
            groupVar <- self$options$groupVar

            #### Prepare data ####

            data <- jmvcore::select(self$data, c(vars, groupVar))
            for (aVar in vars)
                data[[aVar]] <- jmvcore::toNumeric(data[[aVar]])
            data[[groupVar]] <- droplevels(as.factor(data[[groupVar]]))

            complete <- stats::complete.cases(data[, vars, drop = FALSE])
            hasGroup <- !is.na(data[[groupVar]])

            if (self$options$showCases)
                private$.fillCasesTable(self$results$casesTable, complete, hasGroup)

            # All the complete observations, in the order of the data. Only those with a group are
            # used in the model (active)
            obs <- rownames(self$data)[complete]
            allX <- as.matrix(data[complete, vars, drop = FALSE])
            allGroup <- droplevels(data[[groupVar]][complete])
            active <- hasGroup[complete]
            X <- allX[active, , drop = FALSE]
            group <- allGroup[active]

            private$.checkData(X, group, allGroups = levels(data[[groupVar]]))

            #### Computation ####

            res <- private$.cda(X, group)
            private$.checkAxes(res$nFun)
            private$.checkTolerance(res$corW)

            # Observations without a group are projected and classified too
            scores <- private$.project(res, allX)

            # The prior probabilities only matter for the classification (and its regions on the
            # observation plot): the functions don't depend on them
            prior <- private$.prior(res)
            dist2 <- private$.distances(res, scores)
            posterior <- private$.posterior(dist2, prior)
            typicality <- private$.typicality(posterior, dist2, res$nFun)

            #### Tables ####

            descriptives <- self$results$descriptives
            matrices <- self$results$matrices
            functions <- self$results$functions

            # Position of the groups among the declared levels: the columns of the confusion matrices
            allGroups <- levels(self$data[[groupVar]])
            groupIds <- match(levels(group), allGroups)
            # Tables laid out by .init() for all the declared groups: only changed when some groups are
            # not used, or when there are fewer functions than expected (aligned centroids)
            if (!identical(levels(group), allGroups) || res$nFun < min(length(allGroups) - 1, length(vars))) {
                private$.initRows(levels(group), res$nFun)
                private$.hideExtraColumns(res$nFun, groupIds)
            }

            if (self$options$showGroupStats)
                private$.fillGroupStatsTable(descriptives$groupStatsTable, X, group)
            if (self$options$showGroupMeansTest)
                private$.fillGroupMeansTable(descriptives$groupMeansTable, X, res)
            if (self$options$showCorrelations)
                private$.fillMatrices(matrices$corMatTable, list(res$corW, stats::cor(X)))
            if (self$options$showCovariances)
                private$.fillCovTable(matrices$covTable, X, res)
            if (self$options$showGroupCovariances)
                private$.fillGroupCovTable(matrices$groupCovTable, X, group)
            if (self$options$showBoxTest)
                private$.fillBoxTable(matrices$boxTable, X, group, res)
            if (self$options$showEigenvalues)
                private$.fillEigenTable(functions$eigenTable, res)
            if (self$options$showWilks)
                private$.fillWilksTable(functions$wilksTable, res)
            if (self$options$showStdCoef)
                private$.fillFunctionTable(functions$stdCoefTable, list(fun = res$stdCoef))
            if (self$options$showRawCoef)
                private$.fillFunctionTable(functions$rawCoefTable, list(fun = res$rawCoef))
            if (self$options$showTotalCor || self$options$showWithinCor) {
                blocks <- list()
                if (self$options$showTotalCor)
                    blocks$total <- res$totalCor
                if (self$options$showWithinCor)
                    blocks$within <- res$withinCor
                private$.fillFunctionTable(functions$corTable, blocks)
            }
            if (self$options$showCentroids)
                private$.fillFunctionTable(functions$centroidsTable, list(fun = res$centroids))

            #### Plots ####

            private$.preparePlots(res, group, scores[!active, , drop = FALSE], prior)

            #### Classification ####

            classification <- self$results$classification
            if (classification$priorTable$visible)
                private$.fillPriorTable(classification$priorTable, res$size, prior)
            if (self$options$showClassFun)
                private$.fillClassFunTable(classification$classFunTable, private$.classFunctions(res, prior), groupIds)
            if (self$options$showConfusion)
                private$.fillConfusionTable(classification$confusionTable, group,
                                            typicality$predicted[active], groupIds)
            if (self$options$showCrossVal) {
                cv <- private$.crossValidate(X, group, res, prior)
                private$.fillConfusionTable(classification$crossValTable, group,
                                            max.col(cv, ties.method = "first"), groupIds)
            }

            if (self$options$showObservations)
                private$.fillObservationTable(classification$obsTable, obs, allGroup,
                                              posterior, typicality, res$nFun, groupIds)

            #### Save ####

            private$.saveOutputs(obs, scores, posterior, typicality, levels(group), groupIds)
        },

        #### Validation ####

        # X: numeric matrix, group: factor, both without missing values
        # allGroups: groups before the exclusion of the incomplete observations
        .checkData = function(X, group, allGroups) {
            lost <- setdiff(allGroups, levels(group))
            if (length(lost) > 0)
                vijWarningMessage(
                    self,
                    jmvcore::format(
                        .("The following group(s) have no complete observation and are ignored: {groups}."),
                        groups = paste(lost, collapse = ", ")
                    )
                )

            if (nlevels(group) < 2)
                vijErrorMessage(self, .("The grouping variable must have at least two groups with complete observations."))

            # Exact comparison: a threshold on the variance would depend on the variable's unit
            isConstant <- apply(X, 2, function(x) all(tapply(x, group, function(v) min(v) == max(v))))
            if (any(isConstant))
                vijErrorMessage(
                    self,
                    jmvcore::format(
                        .("The following variable(s) are constant within each group and cannot be used in a discriminant analysis: {vars}."),
                        vars = paste(colnames(X)[isConstant], collapse = ", ")
                    )
                )

            # Otherwise the within-group covariance matrix is singular whatever the variables
            if (nrow(X) - nlevels(group) < ncol(X))
                vijErrorMessage(self, .("Not enough complete observations: their number must be at least the number of variables plus the number of groups."))
        },

        # Before filling any table. With a single function, X-Axis and Y-Axis are ignored
        .checkAxes = function(nFun) {
            if (nFun == 1 || !(self$options$showObsPlot || self$options$showVarPlot))
                return()
            if (max(self$options$xaxis, self$options$yaxis) > nFun)
                vijErrorMessage(self, jmvcore::format(
                    .("X-Axis and Y-Axis cannot be greater than the number of functions ({max})."), max = nFun))
            if (self$options$xaxis == self$options$yaxis)
                vijErrorMessage(self, .("X-Axis and Y-Axis cannot be equal."))
        },

        # Exact collinearity is an error in .cda(). Here: variables whose tolerance (1 - R² with the
        # others, within groups) is below 0.001, the value under which SPSS removes a variable
        .checkTolerance = function(corW) {
            tolerance <- 1 / diag(solve(corW))
            unreliable <- tolerance < 0.001
            if (any(unreliable))
                vijWarningMessage(
                    self,
                    jmvcore::format(
                        .("The following variables are nearly collinear within groups, so their coefficients are unreliable: {vars}."),
                        vars = paste(colnames(corW)[unreliable], collapse = ", ")
                    )
                )
        },

        #### Computation ####

        # Canonical discriminant analysis: n observations, g groups, p variables
        .cda = function(X, group) {
            n <- nrow(X)
            p <- ncol(X)
            g <- nlevels(group)

            # Variables standardized by their pooled within-group sd: the coefficients of lda() are
            # then the standardized ones, and its absolute tolerance doesn't depend on the units
            size <- as.vector(table(group))
            means <- rowsum(X, group) / size
            E <- X - means[as.integer(group), , drop = FALSE]
            covW <- crossprod(E) / (n - g)
            corW <- stats::cov2cor(covW)
            sdW <- sqrt(diag(covW))
            m <- colMeans(X)
            Z <- scale(X, center = m, scale = sdW)

            # Same criterion as lda(), which only warns and drops the null directions: the
            # coefficients would not be unique
            sv <- svd(sweep(E, 2, sdW, "/") / sqrt(n - g), nu = 0, nv = 0)$d
            if (min(sv) <= 1e-4)
                vijErrorMessage(self, .("The variables are collinear within groups: at least one of them is a linear combination of the others and must be removed."))

            # The prior must stay proportional to the group sizes (default): in lda(), it also
            # changes the functions and the eigenvalues
            fit <- tryCatch(MASS::lda(Z, grouping = group), error = function(e) NULL)
            if (is.null(fit) || length(fit$svd) == 0)
                vijErrorMessage(self, .("Unable to compute the discriminant functions: the group means may be identical."))

            stdCoef <- unname(fit$scaling)
            nFun <- ncol(stdCoef)
            scores <- Z %*% stdCoef
            centroids <- rowsum(scores, group) / size

            # Signs are arbitrary in the computation: on each function, the group farthest from the
            # origin is positive (the first one when tied, e.g. two groups of the same size)
            flip <- apply(centroids, 2, function(x) {
                sign(x[which(abs(x) >= max(abs(x)) * (1 - sqrt(.Machine$double.eps)))[1]])
            })
            stdCoef <- sweep(stdCoef, 2, flip, "*")
            centroids <- sweep(centroids, 2, flip, "*")
            scores <- sweep(scores, 2, flip, "*")

            rawCoef <- stdCoef / sdW
            rawCoef <- rbind(rawCoef, -colSums(m * rawCoef))

            eigenvalues <- fit$svd[seq_len(nFun)]^2 * (g - 1) / (n - g)     # of W^-1 B

            list(
                n = n, p = p, g = g, nFun = nFun,
                center = m, sdW = sdW,
                size = size, means = means, covW = covW, corW = corW,
                logDetCorW = 2 * sum(log(sv)),                              # log-determinant of corW
                eigenvalues = eigenvalues,
                eta2 = eigenvalues / (1 + eigenvalues),                     # eigenvalues of T^-1 B
                stdCoef = stdCoef,
                rawCoef = rawCoef,                                          # last row: constant
                totalCor = stats::cor(X, scores),
                withinCor = corW %*% stdCoef,                               # within-group score variance = 1
                centroids = centroids,
                scores = scores
            )
        },
        # Box's M test of equality of the group covariance matrices, with the F approximation.
        # Only $singular (names of the groups) when a group covariance matrix is singular
        .boxTest = function(X, group, res) {
            n <- res$n
            p <- res$p
            g <- res$g
            df <- res$size - 1

            # Same units and same criterion as in .cda(). M doesn't depend on the units
            E <- sweep(X - res$means[as.integer(group), , drop = FALSE], 2, res$sdW, "/")
            singular <- rep(TRUE, g)
            logDet <- rep(NA_real_, g)
            for (j in which(df >= p)) {
                sv <- svd(E[as.integer(group) == j, , drop = FALSE] / sqrt(df[j]), nu = 0, nv = 0)$d
                singular[j] <- min(sv) <= 1e-4
                logDet[j] <- 2 * sum(log(sv))
            }
            if (any(singular))
                return(list(singular = levels(group)[singular]))

            M <- (n - g) * res$logDetCorW - sum(df * logDet)

            c1 <- (sum(1 / df) - 1 / (n - g)) * (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (g - 1))
            c2 <- (sum(1 / df^2) - 1 / (n - g)^2) * (p - 1) * (p + 2) / (6 * (g - 1))
            df1 <- p * (p + 1) * (g - 1) / 2
            df2 <- (df1 + 2) / abs(c2 - c1^2)
            if (c2 >= c1^2) {
                Fval <- M * (1 - c1 - df1 / df2) / df1
            } else {
                b <- df2 / (1 - c1 + 2 / df2)
                Fval <- if (M < b) df2 * M / (df1 * (b - M)) else Inf
            }
            list(M = M, F = Fval, df1 = df1, df2 = df2, p = stats::pf(Fval, df1, df2, lower.tail = FALSE))
        },
        # Scores of any observations on the functions
        .project = function(res, X) {
            scale(X, center = res$center, scale = res$sdW) %*% res$stdCoef
        },
        # Wilks' lambda of functions k to nFun, with Rao's F
        .wilks = function(res) {
            k <- seq_len(res$nFun)
            lambda <- rev(cumprod(rev(1 / (1 + res$eigenvalues))))
            pk <- res$p - k + 1
            qk <- res$g - k
            df1 <- pk * qk
            s <- rep(1, res$nFun)
            general <- pmin(pk, qk) > 1     # s = 1 otherwise (0 / 0 when pk = 1, qk = 2 or the reverse)
            s[general] <- sqrt((df1[general]^2 - 4) / (pk[general]^2 + qk[general]^2 - 5))
            df2 <- (res$n - 1 - (res$p + res$g) / 2) * s - (df1 - 2) / 2
            Fval <- (lambda^(-1 / s) - 1) * df2 / df1
            list(lambda = lambda, F = Fval, df1 = df1, df2 = df2,
                 p = stats::pf(Fval, df1, df2, lower.tail = FALSE))
        },

        #### Classification ####

        .prior = function(res) {
            if (self$options$prior == "proportional")
                res$size / res$n
            else
                rep(1 / res$g, res$g)
        },
        # Posterior probabilities from the squared Mahalanobis distances (one column per group)
        .posterior = function(dist2, prior) {
            logDens <- sweep(-dist2 / 2, 2, log(prior), "+")
            # Relative to the largest one: exp() would underflow for remote observations
            dens <- exp(logDens - apply(logDens, 1, max))
            dens / rowSums(dens)
        },
        # Squared Mahalanobis distances between the observations and the centroids (one column per
        # group), on the functions: the within-group covariance matrix of the scores is the identity.
        # The group means only differ on the functions: same posteriors as with the original variables
        .distances = function(res, scores = res$scores) {
            dist2 <- vapply(seq_len(res$g), function(j) rowSums(sweep(scores, 2, res$centroids[j, ])^2),
                            FUN.VALUE = numeric(nrow(scores)))
            matrix(dist2, ncol = res$g)
        },
        # Classification functions (called Fisher's by SPSS): one column per group, in the units of the
        # variables. Last row: constant, including the prior probability
        .classFunctions = function(res, prior) {
            # solve() on the correlation matrix: its tolerance would otherwise depend on the units
            coef <- solve(res$corW, t(res$means) / res$sdW) / res$sdW
            rbind(coef, log(prior) - colSums(t(res$means) * coef) / 2)
        },
        # Leave-one-out: each observation is classified with the means and the within-group covariance
        # matrix of the others (closed form), the prior probabilities being unchanged. NA when it is
        # impossible: observation alone in its group, or covariance matrix singular without it
        .crossValidate = function(X, group, res, prior) {
            n <- res$n
            g <- res$g
            Z <- scale(X, center = res$center, scale = res$sdW)
            # Within-group covariance matrix = identity, on all the dimensions
            U <- t(backsolve(chol(res$corW), t(Z), transpose = TRUE))
            size <- res$size
            means <- rowsum(U, group) / size
            k <- as.integer(group)

            ratio <- size[k] / (size[k] - 1)
            E <- U - means[k, , drop = FALSE]
            rest <- 1 - ratio * rowSums(E^2) / (n - g)  # det of W without the observation / det of W
            dist2 <- vapply(seq_len(g), function(j) {
                D <- sweep(U, 2, means[j, ])
                own <- k == j
                D[own, ] <- D[own, , drop = FALSE] * ratio[own]
                (n - g - 1) / (n - g) * (rowSums(D^2) + ratio / (n - g) / rest * rowSums(D * E)^2)
            }, FUN.VALUE = numeric(n))
            dist2[size[k] == 1 | rest <= sqrt(.Machine$double.eps), ] <- NA
            private$.posterior(dist2, prior)
        },

        #### Plots ####

        # Densities: number of columns of the panels (one panel per function)
        .densNCol = function(nFun) {
            if (nFun == 4) 2 else min(nFun, 3)
        },
        .initPlots = function(nGroups, nFun) {
            setSize <- function(image, width, height, fixedWidth, fixedHeight) {
                if (is.null(image[["setSize2"]])) # jamovi < 2.7.16
                    image$setSize(width + fixedWidth, height + fixedHeight)
                else
                    image$setSize2(width, height, fixedWidth, fixedHeight)
            }

            # Observation plot, and the legend
            legendBelow <- self$options$legendPosition %in% c("top", "bottom")
            if (nFun == 1) {
                # One row per group, or per variable, and no legend
                setSize(self$results$plots$obsPlot, 600, 80 * (nGroups + 1), 100, 100)
                setSize(self$results$plots$varPlot, 500, max(80, 40 * length(self$options$vars)), 100, 120)
                self$results$plots$varPlot$setTitle(.("Correlations with Function 1"))
            } else {
                setSize(self$results$plots$obsPlot, 600, 500, if (legendBelow) 0 else 100, if (legendBelow) 50 else 0)
            }

            # Histograms and densities: silently limited to the existing functions
            nFun <- min(self$options$plotDimNum, nFun)

            # Histograms: One row of panels per group, one column per function
            setSize(self$results$plots$histPlot, max(400, 250 * nFun), 130 * max(1, nGroups), 100, 100)

            # Densities: One panel per function, and the legend
            nCol <- private$.densNCol(nFun)
            setSize(self$results$plots$densPlot, max(400, 270 * nCol), 260 * ceiling(nFun / nCol),
                    if (legendBelow) 50 else 150, if (legendBelow) 150 else 100)
        },
        # extra: scores of the observations without a group
        .preparePlots = function(res, group, extra, prior) {
            # Same state for the histograms and the densities
            k <- seq_len(min(self$options$plotDimNum, res$nFun))
            state <- list(
                group = group,
                scores = unname(res$scores[, k, drop = FALSE]),
                centroids = res$centroids[, k, drop = FALSE]
            )
            if (self$options$showHistograms)
                self$results$plots$histPlot$setState(state)
            if (self$options$showDensities) {
                state$groupVarName <- vijGetVarName(self, self$options$groupVar)
                self$results$plots$densPlot$setState(state)
            }
            if (self$options$showObsPlot || self$options$showVarPlot)
                private$.prepareAxisPlots(res, group, extra, prior)
        },
        # Observation plot and correlation circle, on the X and Y axes. With a single function (e.g.
        # two groups), X-Axis and Y-Axis are ignored: y is 0 and both plots have a single axis
        .prepareAxisPlots = function(res, group, extra, prior) {
            single <- res$nFun == 1
            axes <- if (single) 1 else c(self$options$xaxis, self$options$yaxis)
            axisPerc <- round(100 * res$eigenvalues / sum(res$eigenvalues), 1)[axes]

            if (single) # may only be known now, when a group has no complete observation
                self$results$plots$varPlot$setTitle(.("Correlations with Function 1"))
            if (self$options$showVarPlot)
                self$results$plots$varPlot$setState(list(
                    varData = data.frame(x = unname(res$totalCor[, axes[1]]), y = if (single) 0 else unname(res$totalCor[, axes[2]]),
                                         label = vijGetVarName(self, self$options$vars)),
                    axisPerc = axisPerc,
                    single = single
                ))
            if (!self$options$showObsPlot)
                return()

            scores <- res$scores[, axes, drop = FALSE]
            if (nrow(extra) > 0)
                scores <- rbind(extra[, axes, drop = FALSE], scores)
            if (self$options$showRegions && res$nFun > 2)
                vijWarningMessage(self, .("The classification regions of the observation plot only take into account the two displayed functions, whereas the classification uses all of them."))
            self$results$plots$obsPlot$setState(list(
                centroids = if (single) cbind(unname(res$centroids[, 1]), 0) else unname(res$centroids[, axes]),
                prior = prior,
                obsData = data.frame(x = unname(scores[, 1]), y = if (single) 0 else unname(scores[, 2]),
                                     group = factor(c(rep(NA, nrow(extra)), as.character(group)), levels = levels(group))),
                groupVarName = vijGetVarName(self, self$options$groupVar),
                axisPerc = axisPerc,
                single = single
            ))
        },
        # Total correlations between the variables and the functions, as in the PCA variable plot
        .varplot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)

            if (state$single)
                return(private$.varplot1(state, ggtheme))

            varData <- state$varData
            color <- "#377EB8"
            angle <- seq(0, 2 * pi, length.out = 721)
            circle <- data.frame(x = sin(angle), y = cos(angle))
            # Labels nudged away from the origin
            dist <- pmax(sqrt(varData$x^2 + varData$y^2), 1e-5)

            plot <- ggplot2::ggplot(varData, ggplot2::aes(x = x, y = y)) +
                ggplot2::geom_hline(yintercept = 0, linetype = 2) +
                ggplot2::geom_vline(xintercept = 0, linetype = 2) +
                ggplot2::geom_polygon(data = circle, fill = NA, colour = "black", linewidth = 0.2, lineend = "round") +
                ggplot2::geom_segment(ggplot2::aes(x = 0, y = 0, xend = x, yend = y),
                                      arrow = grid::arrow(length = grid::unit(0.05, "inches"), type = "closed"),
                                      colour = color, linewidth = 0.8) +
                ggrepel::geom_text_repel(ggplot2::aes(label = label), min.segment.length = 2,
                                         nudge_x = 0.2 * varData$x / dist, nudge_y = 0.01 * varData$y / dist,
                                         size = 12 / ggplot2::.pt, colour = color, fontface = "bold", seed = 123) +
                ggtheme +
                ggplot2::coord_fixed(xlim = c(-1.02, 1.02), ylim = c(-1.02, 1.02))

            # Titles & Labels
            axisTitles <- private$.axisTitles(state$axisPerc)
            defaults <- list(title = .("Correlation Circle"),
                             caption = .("Total correlations between variables and functions"), x = axisTitles[1], y = axisTitles[2])
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plotType = "var", plot = plot) +
                vijTitleAndLabelFormat(self$options, showLegend = FALSE) + vijPanelTheme()

            vijDebugPlot(self, plot)

            return(plot)
        },
        # Classification regions of the plane, limited to a rectangle: each one is a convex polygon,
        # obtained by cutting the rectangle along the boundaries with the other groups
        .regions = function(centroids, prior, groups, xlim, ylim) {
            regions <- lapply(seq_along(groups), function(k) {
                poly <- cbind(xlim[c(1, 2, 2, 1)], ylim[c(1, 1, 2, 2)])
                for (j in setdiff(seq_along(groups), k)) {
                    # Group k is preferred to group j where side <= 0
                    normal <- centroids[j, ] - centroids[k, ]
                    side <- drop(poly %*% normal) -
                        (sum(centroids[j, ]^2) - sum(centroids[k, ]^2)) / 2 - log(prior[k] / prior[j])
                    kept <- NULL
                    for (a in seq_along(side)) {
                        b <- a %% length(side) + 1
                        if (side[a] <= 0)
                            kept <- rbind(kept, poly[a, ])
                        if (side[a] * side[b] < 0)
                            kept <- rbind(kept, poly[a, ] + side[a] / (side[a] - side[b]) * (poly[b, ] - poly[a, ]))
                    }
                    if (is.null(kept))
                        return(NULL)    # outside the rectangle, or the group is never predicted
                    poly <- kept
                }
                data.frame(x = poly[, 1], y = poly[, 2], group = factor(groups[k], levels = groups))
            })
            do.call(rbind, regions)
        },
        # Called while drawing, not in .run(): jamovi sets the decimal symbol (OutDec) only while drawing
        .axisTitles = function(axisPerc) {
            axes <- if (length(axisPerc) == 1) 1 else c(self$options$xaxis, self$options$yaxis)
            vapply(seq_along(axes), function(i) jmvcore::format(.("Function {n} ({perc} %)"), n = axes[i], perc = axisPerc[i]),
                   FUN.VALUE = character(1))
        },
        # Contour of the bivariate normal distribution with the mean and covariance matrix of the
        # group. NULL when it doesn't exist (less than 3 observations, or aligned points)
        .ellipse = function(data, level) {
            if (nrow(data) < 3)
                return(NULL)
            M <- cbind(data$x, data$y)
            root <- tryCatch(chol(stats::cov(M)), error = function(e) NULL)
            if (is.null(root))
                return(NULL)
            angle <- seq(0, 2 * pi, length.out = 181)
            contour <- sqrt(stats::qchisq(level, 2)) * cbind(cos(angle), sin(angle)) %*% root
            data.frame(x = contour[, 1] + mean(data$x), y = contour[, 2] + mean(data$y), group = data$group[1])
        },
        .regionsCaption = function() {
            if (!self$options$showRegions)
                NULL
            else if (self$options$prior == "proportional")
                .("Classification regions based on prior probabilities proportional to group sizes")
            else
                .("Classification regions based on equal prior probabilities")
        },
        .obsplot = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state))
                return(FALSE)

            if (state$single)
                return(private$.obsplot1(state, ggtheme, theme))

            obsData <- state$obsData
            byGroup <- split(obsData, obsData$group) # without the missing group
            ellipses <- NULL
            if (self$options$showObsEllipses)
                ellipses <- do.call(rbind, unname(lapply(byGroup, private$.ellipse, level = self$options$ellipseLevel / 100)))

            plot <- ggplot2::ggplot(obsData, ggplot2::aes(x = x, y = y))
            if (self$options$showRegions) {
                # The regions fill the panel: same limits as the default ones
                xlim <- grDevices::extendrange(c(obsData$x, ellipses$x), f = 0.05)
                ylim <- grDevices::extendrange(c(obsData$y, ellipses$y), f = 0.05)
                regions <- private$.regions(state$centroids, state$prior, levels(obsData$group), xlim, ylim)
                plot <- plot + ggplot2::geom_polygon(data = regions, ggplot2::aes(fill = group), alpha = 0.22,
                                                     colour = "grey35", linewidth = 0.4, show.legend = FALSE)
            }
            plot <- plot +
                ggplot2::geom_hline(yintercept = 0, linetype = 2) +
                ggplot2::geom_vline(xintercept = 0, linetype = 2)

            if (!is.null(ellipses)) {
                # Contour only on the regions, whose colors would otherwise be mixed up
                alpha <- if (self$options$showRegions) 0 else 0.15
                plot <- plot + ggplot2::geom_polygon(data = ellipses, ggplot2::aes(fill = group, colour = group),
                                                     alpha = alpha, linewidth = 0.7, show.legend = FALSE)
            }

            plot <- plot + ggplot2::geom_point(ggplot2::aes(colour = group), size = 2, alpha = 0.8)

            if (self$options$showObsCentroids) {
                centroids <- do.call(rbind, unname(lapply(byGroup, function(d) {
                    data.frame(x = mean(d$x), y = mean(d$y), group = d$group[1])
                })))
                plot <- plot + ggplot2::geom_point(data = centroids, ggplot2::aes(fill = group), shape = 23, size = 5,
                                                   colour = "black", stroke = 0.9, show.legend = FALSE)
            }

            # Theme and colors (drop = FALSE: same colors with or without an ellipse)
            plot <- plot + ggtheme +
                vijColorScale(self$options$colorPalette, "colour", theme, drop = FALSE, labels = vijLabelNA(self)) +
                vijColorScale(self$options$colorPalette, "fill", theme, drop = FALSE) +
                ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 3, alpha = 1)))

            # Same unit on both axes (within-group sd)
            if (self$options$showRegions)
                plot <- plot + ggplot2::coord_fixed(xlim = xlim, ylim = ylim, expand = FALSE)
            else
                plot <- plot + ggplot2::coord_fixed()

            # Titles & Labels
            axisTitles <- private$.axisTitles(state$axisPerc)
            defaults <- list(title = .("Observation Plot"), caption = private$.regionsCaption(), legend = state$groupVarName,
                             x = axisTitles[1], y = axisTitles[2])
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plotType = "obs", plot = plot) +
                vijTitleAndLabelFormat(self$options) + vijPanelTheme()

            vijDebugPlot(self, plot)

            return(plot)
        },
        # Observation plot for a single function: one row per group, the first one at the top and the
        # observations without a group at the bottom. The height inside a row has no meaning
        .obsplot1 = function(state, ggtheme, theme) {
            obsData <- state$obsData
            groups <- levels(obsData$group)
            rowOf <- function(group) length(groups) + 1 - as.integer(factor(group, levels = groups))
            obsData$y <- ifelse(is.na(obsData$group), 0, rowOf(obsData$group))
            byGroup <- split(obsData, obsData$group) # without the missing group

            # Same as the ellipses: normal distribution with the mean and variance of the group
            intervals <- NULL
            if (self$options$showObsEllipses)
                intervals <- do.call(rbind, unname(lapply(byGroup, function(d) {
                    if (nrow(d) < 3 || min(d$x) == max(d$x))
                        return(NULL)
                    halfWidth <- sqrt(stats::qchisq(self$options$ellipseLevel / 100, 1)) * stats::sd(d$x)
                    data.frame(x = mean(d$x) - halfWidth, xend = mean(d$x) + halfWidth, y = d$y[1], group = d$group[1])
                })))

            xlim <- grDevices::extendrange(c(obsData$x, intervals$x, intervals$xend), f = 0.05)
            ylim <- c(min(obsData$y), length(groups)) + c(-0.5, 0.5)

            plot <- ggplot2::ggplot(obsData, ggplot2::aes(x = x, y = y))
            if (self$options$showRegions) {
                regions <- private$.regions(state$centroids, state$prior, groups, xlim, ylim)
                plot <- plot + ggplot2::geom_polygon(data = regions, ggplot2::aes(fill = group), alpha = 0.22,
                                                     colour = "grey35", linewidth = 0.4)
            }
            plot <- plot + ggplot2::geom_vline(xintercept = 0, linetype = 2) +
                ggplot2::geom_point(ggplot2::aes(colour = group), size = 2, alpha = 0.6,
                                    position = ggplot2::position_jitter(width = 0, height = 0.25, seed = 123))
            if (!is.null(intervals))
                plot <- plot + ggplot2::geom_segment(data = intervals, ggplot2::aes(xend = xend, yend = y, colour = group),
                                                     arrow = grid::arrow(angle = 90, length = grid::unit(0.08, "inches"), ends = "both"),
                                                     linewidth = 1)
            if (self$options$showObsCentroids) {
                centroids <- do.call(rbind, unname(lapply(byGroup, function(d) {
                    data.frame(x = mean(d$x), y = d$y[1], group = d$group[1])
                })))
                plot <- plot + ggplot2::geom_point(data = centroids, ggplot2::aes(fill = group), shape = 23, size = 5,
                                                   colour = "black", stroke = 0.9)
            }

            # Theme and colors. No legend: the groups are named on the Y-axis
            rows <- if (anyNA(obsData$group)) c(groups, NA) else groups
            plot <- plot + ggtheme +
                vijColorScale(self$options$colorPalette, "colour", theme, drop = FALSE) +
                vijColorScale(self$options$colorPalette, "fill", theme, drop = FALSE) +
                ggplot2::scale_y_continuous(breaks = length(groups) + 1 - seq_along(rows), labels = vijLabelNA(self)(rows)) +
                ggplot2::coord_cartesian(xlim = xlim, ylim = ylim, expand = FALSE)

            # Titles & Labels
            defaults <- list(title = .("Observation Plot"), caption = private$.regionsCaption(),
                             x = private$.axisTitles(state$axisPerc), y = state$groupVarName)
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plotType = "obs", plot = plot) +
                vijTitleAndLabelFormat(self$options, showLegend = FALSE) + vijPanelTheme()

            vijDebugPlot(self, plot)

            return(plot)
        },
        # Total correlations with a single function: one row per variable
        .varplot1 = function(state, ggtheme) {
            varData <- state$varData
            varData$y <- rev(seq_len(nrow(varData)))
            color <- "#377EB8"

            plot <- ggplot2::ggplot(varData, ggplot2::aes(x = x, y = y)) +
                ggplot2::geom_vline(xintercept = 0, linetype = 2) +
                ggplot2::geom_segment(ggplot2::aes(x = 0, xend = x, yend = y), colour = color, linewidth = 0.8) +
                ggplot2::geom_point(colour = color, size = 3.5) +
                ggtheme +
                ggplot2::scale_y_continuous(breaks = varData$y, labels = varData$label) +
                ggplot2::coord_cartesian(xlim = c(-1.05, 1.05), ylim = c(0.5, nrow(varData) + 0.5), expand = FALSE)

            # Titles & Labels
            defaults <- list(title = .("Correlations with Function 1"),
                             caption = .("Total correlations between variables and functions"),
                             x = private$.axisTitles(state$axisPerc))
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plotType = "var", plot = plot) +
                vijTitleAndLabelFormat(self$options, showLegend = FALSE) + vijPanelTheme()

            vijDebugPlot(self, plot)

            return(plot)
        },
        # Scores and centroids of the image state in long format: x, group, fun
        .longScores = function(state) {
            groups <- levels(state$group)
            nFun <- ncol(state$scores)
            functions <- vapply(seq_len(nFun), function(i) jmvcore::format(.("Function {n}"), n = i),
                                FUN.VALUE = character(1))
            toLong <- function(M, group) {
                data.frame(x = as.vector(M),
                           group = factor(rep(as.character(group), nFun), levels = groups),
                           fun = factor(rep(functions, each = nrow(M)), levels = functions))
            }
            list(scores = toLong(state$scores, state$group),
                 centroids = toLong(state$centroids, rownames(state$centroids)))
        },
        # The X/Y-Axis titles typed by the user are meant for the observation plot: not used in the
        # histograms and densities (font size and position still apply)
        .distributionLabs = function() {
            ggplot2::labs(x = .("Canonical Score"), y = .("Density"))
        },
        # Matrix of panels: one row per group, one column per function
        .histplot = function(image, ggtheme, theme, ...) {
            if (is.null(image$state))
                return(FALSE)

            data <- private$.longScores(image$state)

            # Same bins in every panel: the unit of the scores is the within-group sd on every
            # function. Bins of half a unit, wider only for extremely separated groups
            limits <- range(data$scores$x)
            binWidth <- max(0.5, diff(limits) / 60)
            breaks <- seq(floor(limits[1] / binWidth), ceiling(limits[2] / binWidth)) * binWidth

            plot <- ggplot2::ggplot(data$scores, ggplot2::aes(x = x)) +
                ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density), fill = group),
                                        breaks = breaks, colour = "white", linewidth = 0.3) +
                ggplot2::geom_vline(data = data$centroids, ggplot2::aes(xintercept = x), linetype = 2) +
                ggplot2::facet_grid(rows = ggplot2::vars(group), cols = ggplot2::vars(fun))

            # Theme and colors. No legend: the groups are named in the strips
            plot <- plot + ggtheme + vijColorScale(self$options$colorPalette, "fill", theme)

            # Titles & Labels
            defaults <- list(title = .("Histograms of Canonical Scores"))
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plotType = "hist", plot = plot) +
                vijTitleAndLabelFormat(self$options, showLegend = FALSE) + vijPanelTheme() + private$.distributionLabs()

            vijDebugPlot(self, plot)

            return(plot)
        },
        # One panel per function, the groups superimposed
        .densplot = function(image, ggtheme, theme, ...) {
            if (is.null(image$state))
                return(FALSE)

            data <- private$.longScores(image$state)

            # Computed here rather than by geom_density(), which cuts the curves at the range of the
            # data. No curve for a group without dispersion (e.g. a single observation)
            curves <- lapply(split(data$scores, list(data$scores$group, data$scores$fun)), function(d) {
                if (nrow(d) < 2 || min(d$x) == max(d$x))
                    return(NULL)
                dens <- stats::density(d$x)
                data.frame(x = dens$x, y = dens$y, group = d$group[1], fun = d$fun[1])
            })
            curves <- do.call(rbind, unname(curves))

            plot <- ggplot2::ggplot(curves, ggplot2::aes(x = x, y = y)) +
                ggplot2::geom_area(ggplot2::aes(fill = group), alpha = 0.4, position = "identity", show.legend = TRUE) +
                ggplot2::geom_line(ggplot2::aes(colour = group), linewidth = 0.8, show.legend = FALSE) +
                ggplot2::geom_vline(data = data$centroids, ggplot2::aes(xintercept = x, colour = group),
                                    linetype = 2, show.legend = FALSE) +
                ggplot2::facet_wrap(ggplot2::vars(fun), ncol = private$.densNCol(nlevels(data$scores$fun)))

            # Theme and colors (drop = FALSE: a group without curve keeps its color and its legend key)
            plot <- plot + ggtheme +
                vijColorScale(self$options$colorPalette, "fill", theme, drop = FALSE) +
                vijColorScale(self$options$colorPalette, "colour", theme, drop = FALSE)

            # Titles & Labels
            defaults <- list(title = .("Densities of Canonical Scores"), legend = image$state$groupVarName)
            plot <- plot + vijTitlesAndLabels(self$options, defaults, plotType = "dens", plot = plot) +
                vijTitleAndLabelFormat(self$options) + vijPanelTheme() + private$.distributionLabs()

            vijDebugPlot(self, plot)

            return(plot)
        },

        #### Tables ####

        # Only the visible tables get columns and rows: adding rows is slow in jmvcore, so the hidden
        # tables would take most of the time. .init() runs again when a table is checked
        .visibleTables = function(...) {
            Filter(function(table) table$visible, list(...))
        },
        .initColumns = function(nFun, groups) {
            # Variable names
            varNames <- vijGetVarName(self, self$options$vars)
            # Matrix tables
            matrices <- self$results$matrices
            for (table in private$.visibleTables(matrices$corMatTable, matrices$covTable, matrices$groupCovTable)) {
                for (i in seq_along(varNames))
                    table$addColumn(paste0("var:", i), title = varNames[i], type = "number")
            }
            # Function tables
            functions <- self$results$functions
            addFunctions <- function(table, prefix, superTitle) {
                for (i in seq_len(nFun))
                    table$addColumn(paste0(prefix, ":", i), title = as.character(i), superTitle = superTitle, type = "number")
            }
            for (table in private$.visibleTables(functions$stdCoefTable, functions$rawCoefTable, functions$centroidsTable))
                addFunctions(table, "fun", .("Function"))
            if (self$options$showTotalCor)
                addFunctions(functions$corTable, "total", .("Total"))
            if (self$options$showWithinCor)
                addFunctions(functions$corTable, "within", .("Within-Group"))
            # Classification tables
            classification <- self$results$classification
            for (table in private$.visibleTables(classification$confusionTable, classification$crossValTable)) {
                for (i in seq_along(groups))
                    table$addColumn(paste0("pred:", i), title = groups[i], superTitle = .("Predicted"), type = "integer")
                table$addColumn("n", title = .("Total"), type = "integer")
                table$addColumn("pct", title = .("% Correct"), type = "number", format = "pc")
            }
            if (self$options$showClassFun) {
                for (i in seq_along(groups))
                    classification$classFunTable$addColumn(
                        paste0("coef:", i), title = groups[i], superTitle = .("Group"), type = "number")
            }
            if (self$options$showObservations) {
                for (i in seq_along(groups))
                    classification$obsTable$addColumn(
                        paste0("post:", i), title = groups[i], superTitle = .("Posterior Probabilities"), type = "number", format = "zto")
            }
            if (self$options$showMisclassified)
                classification$obsTable$setTitle(.("Misclassified Observations"))
        },
        # groupIds: positions of the remaining groups among the declared levels
        .hideExtraColumns = function(nFun, groupIds) {
            classification <- self$results$classification
            for (table in list(classification$classFunTable, classification$confusionTable, classification$crossValTable,
                               classification$obsTable)) {
                for (column in table$columns) {
                    if (grepl("^(coef|pred|post):", column$name) && !(sub("^.*:", "", column$name) %in% groupIds))
                        column$setVisible(FALSE)
                }
            }
            functions <- self$results$functions
            for (table in list(functions$stdCoefTable, functions$rawCoefTable,
                               functions$centroidsTable, functions$corTable)) {
                for (column in table$columns) {
                    i <- suppressWarnings(as.integer(sub("^(fun|total|within):", "", column$name)))
                    if (!is.na(i) && i > nFun)
                        column$setVisible(FALSE)
                }
            }
        },
        # Rows are keyed by their position, so that names never matter
        .initRows = function(groups, nFun) {
            descriptives <- self$results$descriptives
            matrices <- self$results$matrices
            functions <- self$results$functions
            classification <- self$results$classification

            # Rows are only created again if their number has changed (adding rows is slow in jmvcore)
            setRowCount <- function(table, n) {
                if (table$rowCount == n)
                    return()
                table$deleteRows()
                for (i in seq_len(n))
                    table$addRow(rowKey = i)
            }
            varNames <- vijGetVarName(self, self$options$vars)
            nVars <- length(varNames)

            # Case summary
            if (self$options$showCases) {
                table <- self$results$casesTable
                setRowCount(table, 5)
                table$setRow(rowNo = 1, values = list(cases = .("Total")))
                table$setRow(rowNo = 2, values = list(cases = .("Excluded (missing values in the variables)")))
                table$setRow(rowNo = 3, values = list(cases = .("Complete")))
                table$setRow(rowNo = 4, values = list(cases = .("Complete, with a group (used)")))
                table$setRow(rowNo = 5, values = list(cases = .("Complete, without a group (not used in the model)")))
            }

            # groupMeans, stdCoef, cor: One row per variable
            for (table in private$.visibleTables(descriptives$groupMeansTable, functions$stdCoefTable, functions$corTable)) {
                setRowCount(table, nVars)
                for (i in seq_len(nVars))
                    table$setRow(rowNo = i, values = list(var = varNames[i]))
            }
            # rawCoef, classFun: One row per variable, and the constant
            for (table in private$.visibleTables(functions$rawCoefTable, classification$classFunTable)) {
                setRowCount(table, nVars + 1)
                for (i in seq_len(nVars))
                    table$setRow(rowNo = i, values = list(var = varNames[i]))
                table$setRow(rowNo = nVars + 1, values = list(var = .("(Constant)")))
            }

            # centroids, prior: One row per group
            for (table in private$.visibleTables(functions$centroidsTable, classification$priorTable)) {
                setRowCount(table, length(groups))
                for (i in seq_along(groups))
                    table$setRow(rowNo = i, values = list(group = groups[i]))
            }
            # confusion, crossVal: One row per group, and the total
            for (table in private$.visibleTables(classification$confusionTable, classification$crossValTable)) {
                setRowCount(table, length(groups) + 1)
                for (i in seq_along(groups))
                    table$setRow(rowNo = i, values = list(group = groups[i]))
                table$setRow(rowNo = length(groups) + 1, values = list(group = .("Total")))
                table$addFormat(rowNo = length(groups) + 1, col = 1, format = jmvcore::Cell.BEGIN_GROUP)
            }
            # groupStats: One block per variable, with one row per group and the total
            if (self$options$showGroupStats) {
                table <- descriptives$groupStatsTable
                rowGroups <- c(groups, .("Total"))
                nRows <- length(rowGroups)
                setRowCount(table, nVars * nRows)
                for (i in seq_len(nVars)) {
                    for (j in seq_len(nRows))
                        table$setRow(rowNo = (i - 1) * nRows + j, values = list(var = varNames[i], group = rowGroups[j]))
                    table$addFormat(rowNo = (i - 1) * nRows + 1, col = 1, format = jmvcore::Cell.BEGIN_GROUP)
                }
            }

            # corMat, cov, groupCov: One block of rows per matrix
            setBlocks <- function(table, col, blocks) {
                setRowCount(table, length(blocks) * nVars)
                for (j in seq_along(blocks)) {
                    for (i in seq_len(nVars))
                        table$setRow(rowNo = (j - 1) * nVars + i,
                                     values = stats::setNames(list(blocks[j], varNames[i]), c(col, "var")))
                    table$addFormat(rowNo = (j - 1) * nVars + 1, col = 1, format = jmvcore::Cell.BEGIN_GROUP)
                }
            }
            for (table in private$.visibleTables(matrices$corMatTable, matrices$covTable))
                setBlocks(table, "matrix", c(.("Pooled within-group"), .("Total")))
            if (self$options$showGroupCovariances)
                setBlocks(matrices$groupCovTable, "group", groups)

            # eigen, wilks: One row per function
            for (table in private$.visibleTables(functions$eigenTable, functions$wilksTable))
                setRowCount(table, nFun)
            for (i in seq_len(nFun)) {
                if (self$options$showEigenvalues)
                    functions$eigenTable$setRow(rowNo = i, values = list(fun = as.character(i)))
                if (self$options$showWilks) {
                    tested <- if (i == nFun) as.character(i) else jmvcore::format(.("{first} to {last}"), first = i, last = nFun)
                    functions$wilksTable$setRow(rowNo = i, values = list(fun = tested))
                }
            }
        },
        .fillCasesTable = function(table, complete, hasGroup) {
            n <- c(length(complete), sum(!complete), sum(complete), sum(complete & hasGroup), sum(complete & !hasGroup))
            for (i in seq_along(n))
                table$setRow(rowNo = i, values = list(n = n[i], pct = n[i] / n[1]))
        },
        .fillGroupStatsTable = function(table, X, group) {
            row <- 0
            for (j in seq_len(ncol(X))) {
                for (x in c(unname(split(X[, j], group)), list(X[, j]))) {
                    row <- row + 1
                    table$setRow(rowNo = row, values = list(
                        n = length(x), mean = mean(x), sd = if (length(x) > 1) stats::sd(x) else ""))
                }
            }
        },
        # One-way ANOVA of each variable
        .fillGroupMeansTable = function(table, X, res) {
            df1 <- res$g - 1
            df2 <- res$n - res$g
            ssw <- diag(res$covW) * df2
            sst <- colSums(scale(X, scale = FALSE)^2)
            Fval <- ((sst - ssw) / df1) / (ssw / df2)
            for (i in seq_len(ncol(X)))
                table$setRow(rowNo = i, values = list(
                    lambda = ssw[[i]] / sst[[i]], F = Fval[[i]], df1 = df1, df2 = df2,
                    p = stats::pf(Fval[[i]], df1, df2, lower.tail = FALSE), eta2 = 1 - ssw[[i]] / sst[[i]]))
        },
        # matrices: list of matrices with one column per variable, written one below the other
        # (NA: empty cells)
        .fillMatrices = function(table, matrices) {
            M <- do.call(rbind, matrices)
            for (i in seq_len(nrow(M))) {
                values <- lapply(unname(M[i, ]), function(x) if (is.na(x)) "" else x)
                table$setRow(rowNo = i, values = stats::setNames(values, paste0("var:", seq_len(ncol(M)))))
            }
        },
        .fillCovTable = function(table, X, res) {
            private$.fillMatrices(table, list(res$covW, stats::cov(X)))
            table$setNote("df", jmvcore::format(
                .("Degrees of freedom: {pooled} for the pooled within-group matrix, {total} for the total matrix"),
                pooled = res$n - res$g, total = res$n - 1), init = FALSE)
        },
        .fillGroupCovTable = function(table, X, group) {
            # A group of one observation has no covariance (NA)
            covs <- lapply(split(seq_len(nrow(X)), group), function(i) stats::cov(X[i, , drop = FALSE]))
            private$.fillMatrices(table, unname(covs))
        },
        .fillBoxTable = function(table, X, group, res) {
            box <- private$.boxTest(X, group, res)
            if (is.null(box$singular)) {
                table$setRow(rowNo = 1, values = box)
            } else {
                table$setRow(rowNo = 1, values = list(M = "", F = "", df1 = "", df2 = "", p = ""))
                table$setNote("singular", jmvcore::format(
                    .("The test cannot be computed: singular covariance matrix in the following group(s): {groups}."),
                    groups = paste(box$singular, collapse = ", ")), init = FALSE)
            }
        },
        .fillEigenTable = function(table, res) {
            eigen <- res$eigenvalues
            for (i in seq_len(res$nFun))
                table$setRow(rowNo = i, values = list(
                    eigenvalue = eigen[i], varProp = eigen[i] / sum(eigen), varCum = sum(eigen[1:i]) / sum(eigen),
                    canCor = sqrt(res$eta2[i]), eta2 = res$eta2[i]))
        },
        .fillWilksTable = function(table, res) {
            wilks <- private$.wilks(res)
            for (i in seq_len(res$nFun))
                table$setRow(rowNo = i, values = lapply(wilks, function(x) x[i]))
        },
        .fillPriorTable = function(table, size, prior) {
            for (i in seq_along(prior))
                table$setRow(rowNo = i, values = list(n = size[i], prior = prior[i]))
        },
        .fillClassFunTable = function(table, coef, groupIds) {
            for (i in seq_len(nrow(coef)))
                table$setRow(rowNo = i, values = stats::setNames(as.list(unname(coef[i, ])), paste0("coef:", groupIds)))
        },
        # predicted: group index for each observation (NA: not classified)
        .fillConfusionTable = function(table, group, predicted, groupIds) {
            ok <- !is.na(predicted)
            predicted <- factor(predicted[ok], levels = seq_len(nlevels(group)))
            counts <- unclass(base::table(group[ok], predicted))
            correct <- c(diag(counts), sum(diag(counts)))
            counts <- rbind(counts, colSums(counts))
            for (i in seq_len(nrow(counts))) {
                n <- sum(counts[i, ])
                values <- stats::setNames(as.list(unname(counts[i, ])), paste0("pred:", groupIds))
                table$setRow(rowNo = i, values = c(values, list(n = n, pct = if (n > 0) correct[i] / n else "")))
            }

            if (any(!ok))
                table$setNote("excluded", jmvcore::format(
                    .("{n} observation(s) could not be classified without being used in the model."), n = sum(!ok)), init = FALSE)
        },
        # Squared distance to the centroid of the predicted group, and share of this group expected to
        # be farther from it (normal distribution)
        .typicality = function(posterior, dist2, nFun) {
            predicted <- max.col(posterior, ties.method = "first")
            d <- dist2[cbind(seq_along(predicted), predicted)]
            list(predicted = predicted, dist2 = d, p = stats::pchisq(d, nFun, lower.tail = FALSE))
        },
        # Columns added to the data. obs: row names, one row per complete observation
        .saveOutputs = function(obs, scores, posterior, typicality, groups, groupIds) {
            if (self$options$prior == "proportional")
                description <- .("Canonical Discriminant Analysis (prior probabilities proportional to group sizes)")
            else
                description <- .("Canonical Discriminant Analysis (equal prior probabilities)")

            vijSaveColumns(self, "predictedOV", list(factor(groups[typicality$predicted], levels = groups)), obs,
                           .("Predicted group"), description, measureType = "nominal")
            vijSaveColumns(self, "scoresOV", scores, obs,
                           vapply(seq_len(ncol(scores)), function(i) jmvcore::format(.("Score {n}"), n = i), character(1)),
                           .("Canonical Discriminant Analysis"))
            vijSaveColumns(self, "posteriorOV", posterior, obs,
                           vapply(groups, function(x) jmvcore::format("P({group})", group = x), character(1), USE.NAMES = FALSE),
                           description, keys = groupIds)
            vijSaveColumns(self, "distanceOV", list(typicality$dist2, typicality$p), obs, c("D²", "P(>D²)"), description)
        },
        # obs: row names, group: actual groups (NA: none), posterior: one column per group
        .fillObservationTable = function(table, obs, group, posterior, typicality, nFun, groupIds) {
            predicted <- typicality$predicted
            wrong <- !is.na(group) & predicted != as.integer(group)

            rows <- if (self$options$showMisclassified) which(wrong) else seq_along(obs)
            limited <- length(rows) > 100
            if (limited)
                rows <- rows[1:100]

            actual <- ifelse(is.na(group), vijLabelNA(self)(NA), as.character(group))
            # No mark when all the rows are misclassified: the title of the table says it
            marked <- wrong & !self$options$showMisclassified
            label <- paste0(levels(group)[predicted], ifelse(marked, " *", ""))
            table$deleteRows()
            for (i in rows)
                table$addRow(rowKey = i, values = c(
                    list(obs = obs[i], group = actual[i], predicted = label[i], dist2 = typicality$dist2[i], p = typicality$p[i]),
                    stats::setNames(as.list(unname(posterior[i, ])), paste0("post:", groupIds))))

            if (self$options$showMisclassified && length(rows) == 0)
                table$setNote("none", .("No misclassified observation"), init = FALSE)
            if (length(rows) > 0) {
                table$setNote("dist2", .("D²: squared Mahalanobis distance to the centroid of the predicted group, in the discriminant space."), init = FALSE)
                table$setNote("p", jmvcore::format(
                    .("P(>D²): upper-tail probability of the chi-square distribution (df = {df})."), df = nFun), init = FALSE)
            }
            if (any(marked[rows]))
                table$setNote("wrong", .("* Misclassified observation"), init = FALSE)
            if (limited)
                table$setNote("100", if (self$options$showMisclassified)
                    .("Limited to the first 100 misclassified observations")
                else
                    .("Limited to the first 100 observations"), init = FALSE)
        },
        # blocks: named list (column prefix) of matrices with one column per function
        .fillFunctionTable = function(table, blocks) {
            for (prefix in names(blocks)) {
                M <- blocks[[prefix]]
                for (i in seq_len(nrow(M)))
                    table$setRow(rowNo = i, values = stats::setNames(as.list(unname(M[i, ])), paste0(prefix, ":", seq_len(ncol(M)))))
            }
        },
        .showHelpMessage = function() {
            helpMsg <- .('<p>This module computes <strong>Canonical Discriminant Analysis</strong> (linear discriminant analysis) for several continuous variables and a grouping variable. Computations are based on <tt>MASS::lda</tt> function.</p>
<p>The discriminant functions are the combinations of the variables that best separate the groups. Scores have a mean of 0 and a pooled within-group variance of 1.</p>
<ul>
<li><strong>Observations without a group</strong> are not used to compute the functions, but they are plotted and classified.</li>
<li><strong>Correlations with Functions:</strong> within-group correlations are the structure matrix of SPSS. The correlation circle shows the total correlations.</li>
<li><strong>Prior Probabilities</strong> only change the classification, not the functions.</li>
<li><strong>Cross-validation</strong> classifies each observation with functions computed without it (leave-one-out).</li>
</ul>
<p>A sample file is included at Open > Data Library > vijMulti > Penguins</p>')
            vijHelpMessage(self, helpMsg)
        }
    )
)
