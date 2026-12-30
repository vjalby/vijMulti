# Canonical Discriminant Analysis (AFD) - prototype, sans la partie classement
#
#   source("dev/cda.R")
#   cda(iris)
#
# df    : data frame
# group : nom de la variable de groupe (par défaut, la première colonne non numérique)
# vars  : noms des variables explicatives (par défaut, toutes les colonnes numériques)
#
# Renvoie une liste de data frames :
#   observations, groups, descriptives (liste, voir cdaDescriptives), eigenvalues, wilks, variables, rawCoefficients, centroids, scores

cda <- function(df, group = NULL, vars = NULL) {
    df <- as.data.frame(df)
    isNum <- vapply(df, is.numeric, logical(1))
    if (is.null(group)) {
        if (all(isNum)) stop("Aucune colonne non numérique : préciser 'group'.")
        group <- names(df)[!isNum][1]
    }
    if (is.null(vars)) vars <- setdiff(names(df)[isNum], group)
    if (length(vars) < 1) stop("Aucune variable explicative numérique.")

    #### Observations conservées / actives / supplémentaires ####

    grp <- as.character(df[[group]])
    grp[!is.na(grp) & grp == ""] <- NA
    lev <- if (is.factor(df[[group]])) levels(df[[group]]) else sort(unique(grp))
    kept <- stats::complete.cases(df[, vars, drop = FALSE])
    active <- kept & !is.na(grp)

    X <- as.matrix(df[active, vars, drop = FALSE])
    y <- droplevels(factor(grp[active], levels = lev))
    n <- nrow(X)
    g <- nlevels(y)
    if (g < 2) stop("Il faut au moins deux groupes.")
    if (n <= g) stop("Pas assez d'observations.")

    N <- c(nrow(df), sum(!kept), sum(kept), n, sum(kept & is.na(grp)))
    observations <- data.frame(
        N = N, pct = 100 * N / nrow(df),
        row.names = c("Total", "Exclues", "Conservées", "- avec groupe", "- sans groupe")
    )
    nk <- as.vector(table(y))
    groups <- data.frame(N = nk, pct = 100 * nk / n, row.names = levels(y))

    #### Calcul ####

    centerByGroup <- function(M) M - apply(M, 2, function(v) stats::ave(v, y))

    constant <- apply(X, 2, function(v) all(tapply(v, y, function(x) min(x) == max(x))))
    if (any(constant))
        stop("Variable(s) constante(s) dans tous les groupes : ", paste(vars[constant], collapse = ", "))

    descriptives <- cdaDescriptives(X, y)

    # Réduction par l'écart-type intragroupe : les coefficients de lda() sont alors les
    # coefficients standardisés
    sdW <- sqrt(colSums(centerByGroup(X)^2) / (n - g))
    m <- colMeans(X)
    Z <- scale(X, center = m, scale = sdW)

    p <- qr(centerByGroup(Z))$rank
    if (p < length(vars)) warning("Variables colinéaires : les coefficients ne sont pas uniques.")

    # A priori proportionnels aux effectifs (défaut de lda), indispensable pour les valeurs propres
    fit <- MASS::lda(Z, y)
    std <- unname(fit$scaling)
    nAxes <- ncol(std)
    axes <- paste0("Axe", seq_len(nAxes))
    F <- Z %*% std

    #### Valeurs propres et tests ####

    mu <- fit$svd^2 * (g - 1) / (n - g)     # W^-1 B
    eta2 <- mu / (1 + mu)                   # T^-1 B
    eigenvalues <- data.frame(
        eigenvalue = mu, pct = 100 * mu / sum(mu), cumPct = 100 * cumsum(mu) / sum(mu),
        canonicalCor = sqrt(eta2),
        eta2 = eta2,
        row.names = axes
    )

    i <- seq_len(nAxes)
    lambda <- rev(cumprod(rev(1 - eta2)))
    w <- n - 1 - (p + g) / 2
    pi <- p - i + 1
    qi <- g - i
    df1 <- pi * qi

    # F de Rao (Stata, SAS) : exact si min(pi, qi) <= 2, approché sinon
    s <- ifelse(pi^2 + qi^2 > 5, sqrt(pmax(df1^2 - 4, 0) / (pi^2 + qi^2 - 5)), 1)
    s[pmin(pi, qi) == 1] <- 1
    df2 <- w * s - (df1 - 2) / 2
    Fval <- (lambda^(-1 / s) - 1) * df2 / df1

    # Khi-deux de Bartlett (SPSS) : approché
    chisq <- -w * log(lambda)

    wilks <- data.frame(
        lambda = lambda,
        F = Fval, df1 = df1, df2 = df2, pF = stats::pf(Fval, df1, df2, lower.tail = FALSE),
        exact = pmin(pi, qi) <= 2,
        chisq = chisq, df = df1, pChisq = stats::pchisq(chisq, df1, lower.tail = FALSE),
        row.names = if (nAxes == 1) "1" else c(paste(i[-nAxes], "à", nAxes), nAxes)
    )

    #### Variables ####

    variables <- data.frame(std, stats::cor(X, F), stats::cor(centerByGroup(X), centerByGroup(F)))
    dimnames(variables) <- list(vars, paste(rep(c("coef", "corTot", "corIntra"), each = nAxes), axes, sep = "."))

    raw <- std / sdW
    rawCoefficients <- as.data.frame(rbind(raw, -colSums(m * raw)))
    dimnames(rawCoefficients) <- list(c(vars, "(Constante)"), axes)

    #### Centroïdes et coordonnées ####

    centroids <- as.data.frame(rowsum(F, y) / nk)
    names(centroids) <- axes

    # Toutes les observations conservées, y compris celles sans groupe
    allF <- scale(as.matrix(df[kept, vars, drop = FALSE]), center = m, scale = sdW) %*% std
    scores <- data.frame(factor(grp[kept], levels = levels(y)), allF, row.names = rownames(df)[kept])
    names(scores) <- c("group", axes)

    list(observations = observations, groups = groups, descriptives = descriptives,
         eigenvalues = eigenvalues, wilks = wilks,
         variables = variables, rawCoefficients = rawCoefficients, centroids = centroids, scores = scores)
}

# Statistiques préalables (comme SPSS), sur les observations actives
# X : matrice des variables explicatives, y : facteur des groupes, sans valeur manquante
#
# Renvoie une liste :
#   groupStats        : effectif, moyenne, écart-type par variable et par groupe
#   equalityOfMeans   : ANOVA à un facteur de chaque variable
#   pooledCovariance, pooledCorrelation : matrices intragroupes combinées
#   covariances       : liste des matrices de covariance de chaque groupe, et totale
#   logDeterminants, boxM : test de Box d'égalité des matrices de covariance
cdaDescriptives <- function(X, y) {
    vars <- colnames(X)
    p <- ncol(X)
    n <- nrow(X)
    g <- nlevels(y)
    nk <- as.vector(table(y))

    #### Moyennes et écarts-types ####

    groupStats <- do.call(rbind, lapply(vars, function(v) {
        x <- c(split(X[, v], y), list(Total = X[, v]))
        data.frame(variable = v, group = names(x), N = lengths(x),
                   mean = vapply(x, mean, 0), sd = vapply(x, stats::sd, 0), row.names = NULL)
    }))

    #### Egalité des moyennes, variable par variable ####

    R <- X - apply(X, 2, function(v) stats::ave(v, y))
    ssw <- colSums(R^2)
    sst <- colSums(scale(X, scale = FALSE)^2)
    Fval <- ((sst - ssw) / (g - 1)) / (ssw / (n - g))
    equalityOfMeans <- data.frame(
        lambda = ssw / sst, F = Fval, df1 = g - 1, df2 = n - g,
        p = stats::pf(Fval, g - 1, n - g, lower.tail = FALSE), eta2 = 1 - ssw / sst,
        row.names = vars
    )

    #### Matrices de covariance ####

    pooled <- crossprod(R) / (n - g)
    # Une seule observation : pas de covariance (NA)
    covs <- lapply(split(seq_len(n), y), function(i) stats::cov(X[i, , drop = FALSE]))

    #### Test de Box ####

    logdet <- function(S) {
        if (anyNA(S) || qr(stats::cov2cor(S))$rank < p) return(NA_real_)
        as.numeric(determinant(S)$modulus)
    }
    ld <- vapply(covs, function(S) if (anyNA(S) || any(diag(S) == 0)) NA_real_ else logdet(S), 0)
    ldPooled <- if (any(diag(pooled) == 0)) NA_real_ else logdet(pooled)
    logDeterminants <- data.frame(N = c(nk, n), logDet = c(ld, ldPooled),
                                  row.names = c(levels(y), "Intragroupe combinée"))

    # NA si la matrice d'un groupe est singulière (effectif <= nombre de variables, par exemple)
    v <- nk - 1
    M <- (n - g) * ldPooled - sum(v * ld)
    df1 <- p * (p + 1) * (g - 1) / 2
    c1 <- (sum(1 / v) - 1 / (n - g)) * (2 * p^2 + 3 * p - 1) / (6 * (p + 1) * (g - 1))
    c2 <- (sum(1 / v^2) - 1 / (n - g)^2) * (p - 1) * (p + 2) / (6 * (g - 1))
    df2 <- (df1 + 2) / abs(c2 - c1^2)
    if (is.na(M)) {
        FM <- df2 <- NA_real_
    } else if (c2 > c1^2) {
        FM <- M * (1 - c1 - df1 / df2) / df1
    } else {
        b <- df2 / (1 - c1 + 2 / df2)
        FM <- df2 * M / (df1 * (b - M))
    }
    boxM <- data.frame(M = M, F = FM, df1 = df1, df2 = df2,
                       p = stats::pf(FM, df1, df2, lower.tail = FALSE), row.names = "Box")

    list(groupStats = groupStats, equalityOfMeans = equalityOfMeans,
         pooledCovariance = pooled, pooledCorrelation = stats::cov2cor(pooled),
         covariances = c(covs, list(Total = stats::cov(X))),
         logDeterminants = logDeterminants, boxM = boxM)
}
