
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

            data <- self$data
            for (aVar in vars)
                data[[aVar]] <- jmvcore::toNumeric(data[[aVar]])
            data[[groupVar]] <- droplevels(data[[groupVar]])

            complete <- stats::complete.cases(data[, vars, drop = FALSE])
            # Only the complete observations are kept, with or without a group
            data <- data[complete, , drop = FALSE]
            active <- !is.na(data[[groupVar]])

            if (self$options$showCases)
                private$.fillCasesTable(self$results$casesTable, complete, active)

            # Used in the model: the observations with a group
            X <- as.matrix(data[active, vars, drop = FALSE])
            group <- droplevels(data[active, groupVar])

            private$.checkData(X, group, allGroups = levels(data[[groupVar]]))

            #### Computation ####

            res <- private$.cda(X, group)
            private$.checkAxes(res$nFun)
            private$.checkTolerance(res$corW)

            # Observations without a group are projected and classified too
            scores <- private$.scores(res, as.matrix(data[, vars, drop = FALSE]))

            # Classification
            prior <- private$.prior(res)
            dist2 <- private$.distances(res, scores)
            posterior <- private$.posterior(dist2, prior)
            typicality <- private$.typicality(posterior, dist2, res$nFun)

            #### Tables ####

            descriptives <- self$results$descriptives
            matrices <- self$results$matrices
            functions <- self$results$functions

            # Tables laid out by .init() for all the declared groups: only changed when some groups are
            # not used, or when there are fewer functions than expected (aligned centroids)
            allGroups <- levels(self$data[[groupVar]])
            if (!identical(levels(group), allGroups) || res$nFun < min(length(allGroups) - 1, length(vars))) {
                private$.initRows(levels(group), res$nFun)
                private$.hideExtraColumns(res$nFun, setdiff(allGroups, levels(group)))
            }

            if (self$options$showGroupStats)
                private$.fillGroupStatsTable(descriptives$groupStatsTable, X, group)
            if (self$options$showGroupMeansTest)
                private$.fillGroupMeansTable(descriptives$groupMeansTable, res)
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
                private$.fillFunctionTable(functions$stdCoefTable, res$stdCoef)
            if (self$options$showRawCoef)
                private$.fillFunctionTable(functions$rawCoefTable, res$rawCoef)
            if (self$options$showTotalCor)
                private$.fillFunctionTable(functions$corTable, res$totalCor, prefix = "total")
            if (self$options$showWithinCor)
                private$.fillFunctionTable(functions$corTable, res$withinCor, prefix = "within")
            if (self$options$showCentroids)
                private$.fillFunctionTable(functions$centroidsTable, res$centroids)

            #### Plots ####

            private$.preparePlots(res, group, scores[!active, , drop = FALSE], prior)

            #### Classification ####

            classification <- self$results$classification
            if (classification$priorTable$visible)
                private$.fillPriorTable(classification$priorTable, res$size, prior)
            if (self$options$showClassFun)
                private$.fillClassFunTable(classification$classFunTable, private$.classFunctions(res, prior))
            if (self$options$showConfusion)
                private$.fillConfusionTable(classification$confusionTable, group,
                                            typicality$predicted[active])
            if (self$options$showCrossVal) {
                cv <- private$.crossValidate(X, group, res, prior)
                private$.fillConfusionTable(classification$crossValTable, group,
                                            max.col(cv, ties.method = "first"))
            }

            if (self$options$showObservations)
                private$.fillObservationTable(classification$obsTable, rownames(data), droplevels(data[[groupVar]]),
                                              posterior, typicality, res$nFun)

            #### Save ####

            private$.saveOutputs(rownames(data), scores, posterior, typicality, levels(group))
        },

        #### Validation ####

        # X: numeric matrix, group: factor, both without missing values
        # allGroups: groups before the exclusion of the incomplete observations
        # Collinearity is checked later, within the groups: see .cda() and .checkTolerance()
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
            nearlyCollinear <- tolerance < 0.001
            if (any(nearlyCollinear))
                vijWarningMessage(
                    self,
                    jmvcore::format(
                        .("The following variables are nearly collinear within groups: {vars}. This may lead to unstable discriminant coefficients."),
                        vars = paste(colnames(corW)[nearlyCollinear], collapse = ", ")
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

            # Same threshold as lda() by default, which only warns and drops the null directions: the
            # coefficients would not be unique
            sv <- svd(sweep(E, 2, sdW, "/") / sqrt(n - g), nu = 0, nv = 0)$d
            if (min(sv) <= 1e-4)
                vijErrorMessage(self, .("The variables are collinear within groups: at least one of them is a linear combination of the others and must be removed."))

            # The prior must stay proportional to the group sizes (default): in lda(), it also
            # changes the functions and the eigenvalues. tol: null functions, same threshold as the PCA
            # (by default, 1e-4, a useful function may be lost when a group is very far from the others)
            fit <- tryCatch(MASS::lda(Z, grouping = group, tol = sqrt(.Machine$double.eps)), error = function(e) NULL)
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
        # One-way ANOVA of each variable: one value per variable
        .anova = function(res) {
            df1 <- res$g - 1
            df2 <- res$n - res$g
            # Within-group, between-group and total sums of squares (diagonals of W, B and T)
            ssw <- diag(res$covW) * df2
            ssb <- colSums(res$size * sweep(res$means, 2, res$center)^2)
            sst <- ssw + ssb
            Fval <- (ssb / df1) / (ssw / df2)
            pValue <- stats::pf(Fval, df1, df2, lower.tail = FALSE)
            list(lambda = ssw / sst, eta2 = ssb / sst, F = Fval, df1 = df1, df2 = df2, p = pValue)
        },
        # Box's M test of equality of the group covariance matrices, with the F approximation
        # (Rencher, 2002, Methods of Multivariate Analysis, 2nd ed., pp. 256-258).
        # Only $singular (names of the groups) when a group covariance matrix is singular
        # Claude + ChatGPT version
        .boxTest = function(X, group, res) {
            n <- res$n
            p <- res$p
            g <- res$g
            df <- res$size - 1

            # Same units as in .cda(). M doesn't depend on the units
            E <- sweep(X - res$means[as.integer(group), , drop = FALSE], 2, res$sdW, "/")
            singular <- rep(TRUE, g)
            logDet <- rep(NA_real_, g)
            for (j in which(df >= p)) {
                groupE <- E[as.integer(group) == j, , drop = FALSE] / sqrt(df[j])
                sdGroup <- sqrt(colSums(groupE^2))
                # Constant variable: its standard deviation may be rounding noise instead of 0
                if (min(sdGroup) <= sqrt(.Machine$double.eps))
                    next
                # Same criterion as in .cda(), on the correlation matrix of the group: a small variance
                # is not a singularity
                sv <- svd(sweep(groupE, 2, sdGroup, "/"), nu = 0, nv = 0)$d
                singular[j] <- min(sv) <= 1e-4
                logDet[j] <- 2 * sum(log(sv)) + 2 * sum(log(sdGroup))
            }
            if (any(singular))
                return(list(singular = levels(group)[singular]))

            # Never negative, except for rounding
            M <- max(0, (n - g) * res$logDetCorW - sum(df * logDet))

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
            pValue <- stats::pf(Fval, df1, df2, lower.tail = FALSE)
            list(M = M, F = Fval, df1 = df1, df2 = df2, p = pValue)
        },
        # Scores of any observations on the functions
        .scores = function(res, X) {
            scale(X, center = res$center, scale = res$sdW) %*% res$stdCoef
        },
        # Wilks' lambda of functions k to nFun, with Rao's F (Claude version)
        .wilks = function(res) {
            lambda <- df1 <- df2 <- Fval <- numeric(res$nFun)
            for (k in seq_len(res$nFun)) {
                lambda[k] <- prod(1 / (1 + res$eigenvalues[k:res$nFun]))
                # Dimensions left without the first k - 1 functions
                pk <- res$p - k + 1
                qk <- res$g - k
                df1[k] <- pk * qk
                # s is 1 when pk or qk is 1 (the formula may be 0 / 0)
                s <- if (min(pk, qk) > 1) sqrt((df1[k]^2 - 4) / (pk^2 + qk^2 - 5)) else 1
                df2[k] <- (res$n - 1 - (res$p + res$g) / 2) * s - (df1[k] - 2) / 2
                Fval[k] <- (lambda[k]^(-1 / s) - 1) * df2[k] / df1[k]
            }
            pValue <- stats::pf(Fval, df1, df2, lower.tail = FALSE)
            list(lambda = lambda, F = Fval, df1 = df1, df2 = df2, p = pValue)
        },

        #### Classification ####

        .prior = function(res) {
            if (self$options$prior == "proportional")
                res$size / res$n
            else
                rep(1 / res$g, res$g)
        },
        # Squared Mahalanobis distances between the observations and the centroids (one column per
        # group), on the functions: the within-group covariance matrix of the scores is the identity.
        # The group means only differ on the functions: same posteriors as with the original variables
        .distances = function(res, scores = res$scores) {
            dist2 <- matrix(0, nrow(scores), res$g)
            for (j in seq_len(res$g)) {
                deviations <- sweep(scores, 2, res$centroids[j, ])     # from the centroid of group j
                dist2[, j] <- rowSums(deviations^2)
            }
            dist2
        },
        # Posterior probabilities from the squared Mahalanobis distances (one column per group)
        .posterior = function(dist2, prior) {
            logDens <- matrix(0, nrow(dist2), ncol(dist2))
            for (j in seq_along(prior))
                logDens[, j] <- log(prior[j]) - dist2[, j] / 2
            # Relative to the largest one: exp() would underflow for remote observations
            largest <- apply(logDens, 1, max)       # one value per observation
            dens <- exp(logDens - largest)
            dens / rowSums(dens)
        },
        # Predicted group of each observation, and how typical of this group the observation is
        .typicality = function(posterior, dist2, nFun) {
            n <- nrow(posterior)
            predicted <- integer(n)     # number of the predicted group
            d2 <- numeric(n)            # squared distance to its centroid
            for (i in seq_len(n)) {
                predicted[i] <- which.max(posterior[i, ])
                d2[i] <- dist2[i, predicted[i]]
            }
            # Share of the predicted group expected to be farther from its centroid (normal distribution)
            p <- stats::pchisq(d2, df = nFun, lower.tail = FALSE)
            list(predicted = predicted, dist2 = d2, p = p)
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

            # The observations without a group come last, to be drawn over the others
            scores <- res$scores[, axes, drop = FALSE]
            if (nrow(extra) > 0)
                scores <- rbind(scores, extra[, axes, drop = FALSE])
            if (self$options$showRegions && res$nFun > 2)
                vijWarningMessage(self, .("The classification regions of the observation plot only take into account the two displayed functions, whereas the classification uses all of them."))
            self$results$plots$obsPlot$setState(list(
                centroids = if (single) cbind(unname(res$centroids[, 1]), 0) else unname(res$centroids[, axes]),
                prior = prior,
                obsData = data.frame(x = unname(scores[, 1]), y = if (single) 0 else unname(scores[, 2]),
                                     group = factor(c(as.character(group), rep(NA, nrow(extra))), levels = levels(group))),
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

            # Shape 16: no outline, which would look darker than the transparent disc.
            # The observations without a group are opaque, to stand out
            alpha <- ifelse(is.na(obsData$group), 1, 0.6)
            plot <- plot + ggplot2::geom_point(ggplot2::aes(colour = group), shape = 16, size = 2.5, alpha = alpha)

            if (self$options$showObsCentroids) {
                centroids <- do.call(rbind, unname(lapply(byGroup, function(d) {
                    data.frame(x = mean(d$x), y = mean(d$y), group = d$group[1])
                })))
                plot <- plot + ggplot2::geom_point(data = centroids, ggplot2::aes(fill = group), shape = 23, size = 4,
                                                   colour = "black", stroke = 0.5, show.legend = FALSE)
            }

            # Theme and colors (drop = FALSE: same colors with or without an ellipse)
            plot <- plot + ggtheme +
                vijColorScale(self$options$colorPalette, "colour", theme, drop = FALSE, labels = vijLabelNA(self)) +
                vijColorScale(self$options$colorPalette, "fill", theme, drop = FALSE) +
                ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 3.5, alpha = 1)))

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
                ggplot2::geom_point(ggplot2::aes(colour = group), shape = 16, size = 2.5, alpha = 0.6,
                                    position = ggplot2::position_jitter(width = 0, height = 0.25, seed = 123))
            if (!is.null(intervals))
                plot <- plot + ggplot2::geom_segment(data = intervals, ggplot2::aes(xend = xend, yend = y, colour = group),
                                                     arrow = grid::arrow(angle = 90, length = grid::unit(0.08, "inches"), ends = "both"),
                                                     linewidth = 1)
            if (self$options$showObsCentroids) {
                centroids <- do.call(rbind, unname(lapply(byGroup, function(d) {
                    data.frame(x = mean(d$x), y = d$y[1], group = d$group[1])
                })))
                plot <- plot + ggplot2::geom_point(data = centroids, ggplot2::aes(fill = group), shape = 23, size = 4,
                                                   colour = "black", stroke = 0.5)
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
                    table$addColumn(paste0("var:", self$options$vars[i]), title = varNames[i], type = "number")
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
                for (group in groups)
                    table$addColumn(paste0("pred:", group), title = group, superTitle = .("Predicted"), type = "integer")
                table$addColumn("n", title = .("Total"), type = "integer")
                table$addColumn("pct", title = .("% Correct"), type = "number", format = "pc")
            }
            if (self$options$showClassFun) {
                for (group in groups)
                    classification$classFunTable$addColumn(
                        paste0("coef:", group), title = group, superTitle = .("Group"), type = "number")
            }
            if (self$options$showObservations) {
                for (group in groups)
                    classification$obsTable$addColumn(
                        paste0("post:", group), title = group, superTitle = .("Posterior Probabilities"), type = "number", format = "zto")
            }
            if (self$options$showMisclassified)
                classification$obsTable$setTitle(.("Misclassified Observations"))
        },
        # Columns of the functions after nFun, and of the groups that are not used (lostGroups)
        .hideExtraColumns = function(nFun, lostGroups) {
            lostFun <- setdiff(seq_along(self$options$vars), seq_len(nFun)) # = length(nFun) +1, ...
            extra <- c(outer(c("fun:", "total:", "within:"), lostFun, paste0),
                       outer(c("coef:", "pred:", "post:"), lostGroups, paste0))
            functions <- self$results$functions
            classification <- self$results$classification
            for (table in list(functions$stdCoefTable, functions$rawCoefTable, functions$centroidsTable, functions$corTable,
                               classification$classFunTable, classification$confusionTable, classification$crossValTable,
                               classification$obsTable)) {
                for (name in intersect(names(table$columns), extra))
                    table$getColumn(name)$setVisible(FALSE) # the column may not exist
            }
        },
        # Rows are keyed by their position, so that names never matter
        .initRows = function(groups, nFun) {
            # This function is called from .init(), but also from .run()
            # if, after computation, there are fewer groups or functions than expected
            descriptives <- self$results$descriptives
            matrices <- self$results$matrices
            functions <- self$results$functions
            classification <- self$results$classification

            varNames <- vijGetVarName(self, self$options$vars)
            nVars <- length(varNames)
            nGroups <- length(groups)

            # Creates the rows of a table, with their labels (data frame of the text columns).
            # blockSize: number of rows of each block, if there are several. total: the last row is a total.
            # Blocks are marked as in jmv::conttables: BEGIN_GROUP on the first row (space above), END_GROUP
            # on the last one, both on a total.
            # Nothing to do if the number of rows is right: the labels are then the same, as the groups
            # used are a subset of the declared groups, in the same order (adding rows is slow in jmvcore)
            setRows <- function(table, labels, total = FALSE, blockSize = NULL) {
                if (!table$visible || table$rowCount == nrow(labels))
                    return()
                starts <- ends <- if (total) nrow(labels)
                if (!is.null(blockSize)) {
                    ends <- blockSize * seq_len(nrow(labels) / blockSize)
                    starts <- ends - blockSize + 1
                }
                table$deleteRows()
                for (i in seq_len(nrow(labels))) {
                    key <- as.character(i)
                    table$addRow(rowKey = key, values = labels[i, , drop = FALSE])
                    if (i %in% starts)
                        table$addFormat(rowKey = key, col = 1, format = jmvcore::Cell.BEGIN_GROUP)
                    if (i %in% ends)
                        table$addFormat(rowKey = key, col = 1, format = jmvcore::Cell.END_GROUP)
                }
            }

            # Case summary (called once)
            setRows(self$results$casesTable, data.frame(cases = c(
                .("Total"),
                .("Excluded (missing values in the variables)"),
                .("Complete"),
                .("Complete, with a group (used in the model)"),
                .("Complete, without a group (not used in the model)"))))

            # groupMeans, stdCoef, cor: One row per variable (called once)
            for (table in list(descriptives$groupMeansTable, functions$stdCoefTable, functions$corTable))
                setRows(table, data.frame(var = varNames))
            # rawCoef, classFun: One row per variable, and the constant (called once)
            for (table in list(functions$rawCoefTable, classification$classFunTable))
                setRows(table, data.frame(var = c(varNames, .("(Constant)"))))

            # centroids, prior: One row per group
            for (table in list(functions$centroidsTable, classification$priorTable))
                setRows(table, data.frame(group = groups))
            # confusion, crossVal: One row per group, and the total
            for (table in list(classification$confusionTable, classification$crossValTable))
                setRows(table, data.frame(group = c(groups, .("Total"))), total = TRUE)
            # groupStats: One block per variable, with one row per group and the total
            setRows(descriptives$groupStatsTable,
                    data.frame(var = rep(varNames, each = nGroups + 1), group = rep(c(groups, .("Total")), nVars)),
                    blockSize = nGroups + 1)

            # corMat, cov: One block per matrix, with one row per variable (called once)
            for (table in list(matrices$corMatTable, matrices$covTable))
                setRows(table,
                        data.frame(matrix = rep(c(.("Pooled within-group"), .("Total")), each = nVars), var = rep(varNames, 2)),
                        blockSize = nVars)
            # groupCov: One block per group, with one row per variable
            setRows(matrices$groupCovTable,
                    data.frame(group = rep(groups, each = nVars), var = rep(varNames, nGroups)),
                    blockSize = nVars)

            # eigen, wilks: One row per function
            setRows(functions$eigenTable, data.frame(fun = as.character(seq_len(nFun))))
            tested <- vapply(seq_len(nFun), function(i) {
                if (i == nFun) as.character(i) else jmvcore::format(.("{first} to {last}"), first = i, last = nFun)
            }, "")
            setRows(functions$wilksTable, data.frame(fun = tested))
        },
        # complete: for all the observations, active (with a group): for the complete ones
        .fillCasesTable = function(table, complete, active) {
            n <- c(length(complete), sum(!complete), sum(complete), sum(active), sum(!active))
            for (i in seq_along(n))
                table$setRow(rowNo = i, values = list(n = n[i], pct = n[i] / n[1]))
        },
        # For each variable: one row per group, then the total
        .fillGroupStatsTable = function(table, X, group) {
            row <- 0
            for (j in seq_len(ncol(X))) {
                allValues <- X[, j]
                samples <- split(allValues, group)          # list: one vector per group
                samples <- c(samples, list(allValues))      # last one: total
                for (x in samples) {
                    row <- row + 1
                    # No standard deviation for a single observation: empty cell
                    sd <- if (length(x) > 1) stats::sd(x) else ""
                    table$setRow(rowNo = row, values = list(n = length(x), mean = mean(x), sd = sd))
                }
            }
        },
        .fillGroupMeansTable = function(table, res) {
            anova <- private$.anova(res)
            for (i in seq_len(res$p))
                table$setRow(rowNo = i, values = list(
                    lambda = anova$lambda[[i]], eta2 = anova$eta2[[i]], F = anova$F[[i]],
                    df1 = anova$df1, df2 = anova$df2, p = anova$p[[i]]))
        },
        # matrices: list of matrices with one column per variable, written one below the other
        .fillMatrices = function(table, matrices) {
            row <- 0
            for (M in matrices) {
                columns <- paste0("var:", colnames(M))
                for (i in seq_len(nrow(M))) {
                    row <- row + 1
                    values <- as.list(M[i, ])
                    values[is.na(values)] <- ""         # empty cells
                    names(values) <- columns
                    table$setRow(rowNo = row, values = values)
                }
            }
        },
        .fillCovTable = function(table, X, res) {
            private$.fillMatrices(table, list(res$covW, stats::cov(X)))
            table$setNote("df", jmvcore::format(
                .("Degrees of freedom: {pooled} for the pooled within-group matrix, {total} for the total matrix"),
                pooled = res$n - res$g, total = res$n - 1), init = FALSE)
        },
        .fillGroupCovTable = function(table, X, group) {
            covs <- list()      # one covariance matrix per group
            for (aGroup in levels(group)) {
                groupX <- X[group == aGroup, , drop = FALSE]
                covs[[aGroup]] <- stats::cov(groupX)        # NA for a group of one observation
            }
            private$.fillMatrices(table, covs)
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
        .fillClassFunTable = function(table, coef) {
            colnames(coef) <- paste0("coef:", colnames(coef))
            for (i in seq_len(nrow(coef)))
                table$setRow(rowNo = i, values = as.list(coef[i, ]))
        },
        # predicted: group index for each observation (NA: not classified)
        .fillConfusionTable = function(table, group, predicted) {
            ok <- !is.na(predicted)
            predicted <- factor(predicted[ok], levels = seq_len(nlevels(group)))
            counts <- unclass(base::table(group[ok], predicted))
            correct <- c(diag(counts), sum(diag(counts)))
            counts <- rbind(counts, colSums(counts))
            colnames(counts) <- paste0("pred:", levels(group))
            for (i in seq_len(nrow(counts))) {
                n <- sum(counts[i, ])
                table$setRow(rowNo = i, values = c(as.list(counts[i, ]), list(n = n, pct = if (n > 0) correct[i] / n else "")))
            }

            if (any(!ok))
                table$setNote("excluded", jmvcore::format(
                    .("{n} observation(s) could not be classified without being used in the model."), n = sum(!ok)), init = FALSE)
        },
        # obs: row names, group: actual groups (NA: none), posterior: one column per group
        .fillObservationTable = function(table, obs, group, posterior, typicality, nFun) {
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
            colnames(posterior) <- paste0("post:", levels(group))
            table$deleteRows()
            for (i in rows)
                table$addRow(rowKey = as.character(i), values = c(
                    list(obs = obs[i], group = actual[i], predicted = label[i], dist2 = typicality$dist2[i], p = typicality$p[i]),
                    as.list(posterior[i, ])))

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
        # M: matrix with one column per function, written in the columns "prefix:1", "prefix:2", etc.
        .fillFunctionTable = function(table, M, prefix = "fun") {
            columns <- paste0(prefix, ":", seq_len(ncol(M)))
            for (i in seq_len(nrow(M))) {
                values <- as.list(M[i, ])
                names(values) <- columns
                table$setRow(rowNo = i, values = values)
            }
        },

        #### Saved columns ####

        # Columns added to the data. obs: row names, one row per complete observation
        .saveOutputs = function(obs, scores, posterior, typicality, groups) {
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
                           description, keys = groups)
            vijSaveColumns(self, "distanceOV", list(typicality$dist2, typicality$p), obs, c("D²", "P(>D²)"), description)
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
