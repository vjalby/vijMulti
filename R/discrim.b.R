
# This file is a generated template, your changes will not be overwritten

discrimClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "discrimClass",
    inherit = discrimBase,
    private = list(
        .getVarName = function(aVar) {
            if (self$options$descAsVarName && !is.null(aVar)) {
                aVarName <- attr(self$data[[aVar]], "jmv-desc", TRUE)
                if (!is.null(aVarName))
                    return(aVarName)
                else
                    return(aVar)
            } else {
                return(aVar)
            }
        },
        .isReady = function() {
            length(self$options$vars) > 0 && !is.null(self$options$groupVar)
        },
        .init = function() {
            if (!private$.isReady())
                return()
            # Layout from the declared levels. .run() rebuilds the rows and hides the extra columns
            # when fewer groups or functions are left
            groups <- levels(self$data[[self$options$groupVar]])
            nFun <- max(1, min(length(groups) - 1, length(self$options$vars)))
            private$.initColumns(nFun)
            private$.initRows(groups, nFun)
        },
        .run = function() {
            if (!private$.isReady() || nrow(self$data) == 0)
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

            used <- complete & hasGroup
            X <- as.matrix(data[used, vars, drop = FALSE])
            group <- droplevels(data[[groupVar]][used])

            private$.checkData(X, group, allGroups = levels(data[[groupVar]]))

            #### Computation ####

            res <- private$.cda(X, group)

            #### Tables ####

            descriptives <- self$results$descriptives
            matrices <- self$results$matrices
            functions <- self$results$functions
            scores <- self$results$scores

            private$.initRows(levels(group), res$nFun)
            private$.hideExtraColumns(res$nFun)

            if (self$options$showGroupStats)
                private$.fillGroupStatsTable(descriptives$groupStatsTable, X, group)
            if (self$options$showGroupMeansTest)
                private$.fillGroupMeansTable(descriptives$groupMeansTable, X, group)
            if (self$options$showCorrelations)
                private$.fillMatrices(matrices$corMatTable, list(stats::cov2cor(private$.pooledCov(X, group)), stats::cor(X)))
            if (self$options$showCovariances)
                private$.fillCovTable(matrices$covTable, X, group)
            if (self$options$showGroupCovariances)
                private$.fillGroupCovTable(matrices$groupCovTable, X, group)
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
                private$.fillFunctionTable(scores$centroidsTable, list(fun = res$centroids))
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

        #### Computation ####

        .centerByGroup = function(M, group) {
            M - apply(M, 2, function(x) stats::ave(x, group))
        },
        # Pooled within-group covariance matrix
        .pooledCov = function(X, group) {
            crossprod(private$.centerByGroup(X, group)) / (nrow(X) - nlevels(group))
        },
        # Canonical discriminant analysis: n observations, g groups, p variables
        .cda = function(X, group) {
            n <- nrow(X)
            p <- ncol(X)
            g <- nlevels(group)

            # Variables standardized by their pooled within-group sd: the coefficients of lda() are
            # then the standardized ones, and its absolute tolerance doesn't depend on the units
            sdW <- sqrt(colSums(private$.centerByGroup(X, group)^2) / (n - g))
            m <- colMeans(X)
            Z <- scale(X, center = m, scale = sdW)

            # Same criterion as lda(), which only warns and drops the null directions: the
            # coefficients would not be unique
            sv <- svd(private$.centerByGroup(Z, group) / sqrt(n - g), nu = 0, nv = 0)$d
            if (min(sv) <= 1e-4)
                vijErrorMessage(self, .("The variables are collinear within groups: at least one of them is a linear combination of the others and must be removed."))

            # The prior must stay proportional to the group sizes (default): in lda(), it also
            # changes the functions and the eigenvalues
            fit <- tryCatch(MASS::lda(Z, grouping = group), error = function(e) NULL)
            if (is.null(fit) || length(fit$svd) == 0)
                vijErrorMessage(self, .("Unable to compute the discriminant functions: the group means may be identical."))

            stdCoef <- unname(fit$scaling)
            nFun <- ncol(stdCoef)
            centroids <- rowsum(Z %*% stdCoef, group) / as.vector(table(group))

            # Signs are arbitrary in the computation: on each function, the group farthest from the
            # origin is positive (the first one when tied, e.g. two groups of the same size)
            flip <- apply(centroids, 2, function(x) {
                sign(x[which(abs(x) >= max(abs(x)) * (1 - sqrt(.Machine$double.eps)))[1]])
            })
            stdCoef <- sweep(stdCoef, 2, flip, "*")
            centroids <- sweep(centroids, 2, flip, "*")
            scores <- Z %*% stdCoef

            rawCoef <- stdCoef / sdW
            rawCoef <- rbind(rawCoef, -colSums(m * rawCoef))

            eigenvalues <- fit$svd[seq_len(nFun)]^2 * (g - 1) / (n - g)     # of W^-1 B

            list(
                n = n, p = p, g = g, nFun = nFun,
                eigenvalues = eigenvalues,
                eta2 = eigenvalues / (1 + eigenvalues),                     # eigenvalues of T^-1 B
                stdCoef = stdCoef,
                rawCoef = rawCoef,                                          # last row: constant
                totalCor = stats::cor(X, scores),
                withinCor = stats::cor(private$.centerByGroup(X, group), private$.centerByGroup(scores, group)),
                centroids = centroids
            )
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

        #### Tables ####

        .addFunctionColumns = function(table, nFun, prefix = "fun", superTitle = .("Function")) {
            for (i in seq_len(nFun))
                table$addColumn(paste0(prefix, ":", i), title = as.character(i), superTitle = superTitle, type = "number")
        },
        .getVarNames = function() {
            vapply(self$options$vars, private$.getVarName, FUN.VALUE = character(1), USE.NAMES = FALSE)
        },
        .initColumns = function(nFun) {
            matrices <- self$results$matrices
            functions <- self$results$functions
            scores <- self$results$scores
            varNames <- private$.getVarNames()
            for (table in list(matrices$corMatTable, matrices$covTable, matrices$groupCovTable)) {
                for (i in seq_along(varNames))
                    table$addColumn(paste0("var:", i), title = varNames[i], type = "number")
            }
            private$.addFunctionColumns(functions$stdCoefTable, nFun)
            private$.addFunctionColumns(functions$rawCoefTable, nFun)
            private$.addFunctionColumns(scores$centroidsTable, nFun)
            if (self$options$showTotalCor)
                private$.addFunctionColumns(functions$corTable, nFun, "total", .("Total Correlations"))
            if (self$options$showWithinCor)
                private$.addFunctionColumns(functions$corTable, nFun, "within", .("Pooled Within-Group Correlations"))
        },
        .hideExtraColumns = function(nFun) {
            functions <- self$results$functions
            scores <- self$results$scores
            for (table in list(functions$stdCoefTable, functions$rawCoefTable,
                               scores$centroidsTable, functions$corTable)) {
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
            scores <- self$results$scores

            setRows <- function(table, n) {
                if (table$rowCount == n)
                    return()
                table$deleteRows()
                for (i in seq_len(n))
                    table$addRow(rowKey = i)
            }
            varNames <- private$.getVarNames()
            nVars <- length(varNames)

            setRows(self$results$casesTable, 5)
            setRows(descriptives$groupMeansTable, nVars)
            setRows(functions$stdCoefTable, nVars)
            setRows(functions$rawCoefTable, nVars + 1)
            setRows(functions$corTable, nVars)
            for (i in seq_len(nVars)) {
                for (table in list(descriptives$groupMeansTable, functions$stdCoefTable,
                                   functions$rawCoefTable, functions$corTable))
                    table$setRow(rowNo = i, values = list(var = varNames[i]))
            }
            functions$rawCoefTable$setRow(rowNo = nVars + 1, values = list(var = .("(Constant)")))

            setRows(scores$centroidsTable, length(groups))
            for (i in seq_along(groups))
                scores$centroidsTable$setRow(rowNo = i, values = list(group = groups[i]))

            rowGroups <- c(groups, .("Total"))
            nRows <- length(rowGroups)
            table <- descriptives$groupStatsTable
            setRows(table, nVars * nRows)
            for (i in seq_len(nVars)) {
                for (j in seq_len(nRows))
                    table$setRow(rowNo = (i - 1) * nRows + j, values = list(var = varNames[i], group = rowGroups[j]))
                table$addFormat(rowNo = (i - 1) * nRows + 1, col = 1, format = jmvcore::Cell.BEGIN_GROUP)
            }

            # One block of rows per matrix
            setBlocks <- function(table, col, blocks) {
                setRows(table, length(blocks) * nVars)
                for (j in seq_along(blocks)) {
                    for (i in seq_len(nVars))
                        table$setRow(rowNo = (j - 1) * nVars + i,
                                     values = stats::setNames(list(blocks[j], varNames[i]), c(col, "var")))
                    table$addFormat(rowNo = (j - 1) * nVars + 1, col = 1, format = jmvcore::Cell.BEGIN_GROUP)
                }
            }
            matrixNames <- c(.("Pooled within-group"), .("Total"))
            setBlocks(matrices$corMatTable, "matrix", matrixNames)
            setBlocks(matrices$covTable, "matrix", matrixNames)
            setBlocks(matrices$groupCovTable, "group", groups)

            setRows(functions$eigenTable, nFun)
            setRows(functions$wilksTable, nFun)
            for (i in seq_len(nFun)) {
                functions$eigenTable$setRow(rowNo = i, values = list(fun = as.character(i)))
                tested <- if (i == nFun) as.character(i) else jmvcore::format(.("{first} to {last}"), first = i, last = nFun)
                functions$wilksTable$setRow(rowNo = i, values = list(fun = tested))
            }
        },
        .fillCasesTable = function(table, complete, hasGroup) {
            n <- c(length(complete), sum(!complete), sum(complete), sum(complete & hasGroup), sum(complete & !hasGroup))
            labels <- c(
                .("Total"),
                .("Excluded (missing values in the variables)"),
                .("Complete"),
                .("Complete, with a group (used)"),
                .("Complete, without a group (not used)")
            )
            for (i in seq_along(n))
                table$setRow(rowNo = i, values = list(cases = labels[i], n = n[i], pct = n[i] / n[1]))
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
        .fillGroupMeansTable = function(table, X, group) {
            df1 <- nlevels(group) - 1
            df2 <- nrow(X) - nlevels(group)
            ssw <- colSums(private$.centerByGroup(X, group)^2)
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
        .fillCovTable = function(table, X, group) {
            private$.fillMatrices(table, list(private$.pooledCov(X, group), stats::cov(X)))
            table$setNote("df", jmvcore::format(
                .("Degrees of freedom: {pooled} for the pooled within-group matrix, {total} for the total matrix"),
                pooled = nrow(X) - nlevels(group), total = nrow(X) - 1))
        },
        .fillGroupCovTable = function(table, X, group) {
            # A group of one observation has no covariance (NA)
            covs <- lapply(split(seq_len(nrow(X)), group), function(i) stats::cov(X[i, , drop = FALSE]))
            private$.fillMatrices(table, unname(covs))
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
        # blocks: named list (column prefix) of matrices with one column per function
        .fillFunctionTable = function(table, blocks) {
            for (prefix in names(blocks)) {
                M <- blocks[[prefix]]
                for (i in seq_len(nrow(M)))
                    table$setRow(rowNo = i, values = stats::setNames(as.list(unname(M[i, ])), paste0(prefix, ":", seq_len(ncol(M)))))
            }
        }
    )
)
