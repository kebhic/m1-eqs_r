# =====================================================================
#  commun/R/fonctions_acm.R -- l'ACM en R de base (analyse des données)
#  Notations de l'ACM :
#    p variables qualitatives (indice j), la variable j a m_j modalités ;
#    m = somme des m_j modalités (indice s), n individus (indice i) ;
#    X = (x_is) tableau disjonctif complet n x m, X 1_m = p 1_n ;
#    n_s effectif de la modalité s ;
#    tableau de Burt  B = X^t X (noté \Burt dans les textes), diag(B) = diag(n_s) ;
#    l'ACM est l'AFC de X : D_I = (1/n) I_n, matrice à diagonaliser (1/p) diag(n_s)^-1 B
#    (valeur propre triviale 1) ; valeurs propres mu_k, k = 1, ..., m - p ;
#    coordonnées F_ik (individus), G_sk (modalités), axes F1, F2... ;
#    relation barycentrique F_ik = (1 / sqrt(mu_k)) (1/p) somme_{s dans i} G_sk,
#                           G_sk = (1 / sqrt(mu_k)) (1/n_s) somme_{i dans s} F_ik ;
#    inertie totale Phi^2 = m/p - 1 ; rapports de corrélation eta2(j, F_k), mu_k = moyenne des eta2.
#  Sorties : F, G, Gsup, Csup, ctrL, ctrC, ctrV, cos2L, cos2C, eta2, tau, tau_benz.
#  Le calcul passe par afc_base() appliquée à X (même orientation des axes,
#  par orienter()) ; les colonnes de X portent le nom de la modalité, préfixé
#  du nom de la variable quand deux variables ont une modalité de même nom
#  (comme FactoMineR::MCA()).
# =====================================================================

# --- Tableau disjonctif complet -------------------------------------------
disjonctif <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = TRUE)
  df[] <- lapply(df, function(v) if (is.factor(v)) droplevels(v) else factor(v))
  niv <- unlist(lapply(df, levels))
  double <- niv[duplicated(niv)]
  blocs <- lapply(names(df), function(v) {
    f <- df[[v]]; B <- outer(as.integer(f), seq_along(levels(f)), "==") * 1
    colnames(B) <- ifelse(levels(f) %in% double, paste0(v, "_", levels(f)), levels(f))
    B
  })
  X <- do.call(cbind, blocs); rownames(X) <- rownames(df)
  attr(X, "variable") <- rep(names(df), sapply(df, nlevels))
  X
}

# --- ACM complète en R de base ---------------------------------------------
# df : individus en lignes, variables qualitatives actives en colonnes
# quali_sup : data.frame de variables qualitatives supplémentaires (barycentres dilatés)
# quanti_sup : data.frame de variables quantitatives supplémentaires (corrélations)
acm_base <- function(df, quali_sup = NULL, quanti_sup = NULL) {
  X <- disjonctif(df)
  res <- acm_tdc(X, attr(X, "variable"), quali_sup = quali_sup, quanti_sup = quanti_sup)
  res$df <- df
  res
}

# --- ACM d'un tableau disjonctif complet déjà construit --------------------
# X : matrice 0/1 (n x m) ; variable : nom de la variable de chaque colonne
# (longueur m), ou nombre p de variables (les blocs sont alors retrouvés :
# un bloc se ferme quand chaque individu y a coché exactement une modalité)
acm_tdc <- function(X, variable, quali_sup = NULL, quanti_sup = NULL) {
  X <- as.matrix(X); n <- nrow(X); m <- ncol(X)
  if (is.null(colnames(X))) colnames(X) <- paste0("s", seq_len(m))
  if (is.null(rownames(X))) rownames(X) <- paste0("i", seq_len(n))
  if (length(variable) == 1) {
    p0 <- variable; var <- character(m); j <- 1; cum <- rep(0, n)
    for (s in seq_len(m)) {
      cum <- cum + X[, s]; var[s] <- paste0("V", j)
      if (all(cum == 1)) { j <- j + 1; cum <- rep(0, n) }
    }
    if (j - 1 != p0) stop("acm_tdc() : ", j - 1, " blocs trouvés, ", p0, " annoncés")
    variable <- var
  }
  var <- variable; p <- length(unique(var)); K <- m - p
  if (any(rowSums(X) != p)) stop("acm_tdc() : ce n'est pas un tableau disjonctif complet")
  ns <- colSums(X)                                # effectifs n_s
  if (any(ns == 0)) stop("acm_tdc() : modalité sans individu")
  a0 <- afc_base(X)                               # l'ACM est l'AFC de X
  mu <- a0$lam[seq_len(K)]; axes <- paste0("F", seq_len(K)); names(mu) <- axes
  a <- a0$F[, seq_len(K), drop = FALSE]; b <- a0$G[, seq_len(K), drop = FALSE]
  U <- a0$U[, seq_len(K), drop = FALSE]
  d2I <- rowSums(sweep(X, 2, n / ns, "*")) / p - 1           # d^2(i, G_I)
  d2M <- n / ns - 1                                           # d^2(s, G_J)
  ctrM <- sweep(ns / (n * p) * b^2, 2, mu, "/")               # CTR(s, F_k)
  ctrI <- sweep(a^2 / n, 2, mu, "/")                          # CTR(i, F_k)
  ctrV <- rowsum(ctrM, var)[unique(var), , drop = FALSE]      # CTR(j, F_k)
  eta2 <- rowsum(ns / n * b^2, var)[unique(var), , drop = FALSE]   # eta^2(j, F_k)
  benz <- ifelse(mu > 1 / p, (p / (p - 1))^2 * (mu - 1 / p)^2, 0)
  res <- list(X = X, variable = var, n = n, p = p, m = m, ns = ns,
              Burt = crossprod(X), P = a0$P, r = a0$r, c = a0$c, S = a0$S,
              mu = mu, U = U, F = a, G = b, d2L = d2I, d2C = d2M,
              ctrL = ctrI, ctrC = ctrM, ctrV = ctrV, eta2 = eta2,
              cos2L = a^2 / d2I, cos2C = b^2 / d2M,
              inertie = m / p - 1, benz = benz, tau = 100 * mu / (m / p - 1), tau_benz = 100 * benz / sum(benz))
  # variables qualitatives supplémentaires : barycentres dilatés des individus
  if (!is.null(quali_sup)) {
    Xs <- disjonctif(quali_sup)
    res$Gsup <- sweep(sweep(t(Xs) %*% a, 1, colSums(Xs), "/"), 2, sqrt(mu), "/")
    colnames(res$Gsup) <- axes
  }
  # variables quantitatives supplémentaires : corrélations avec les a_k
  if (!is.null(quanti_sup)) {
    res$Csup <- stats::cor(as.matrix(quanti_sup), a, use = "pairwise.complete.obs")   # valeurs manquantes écartées
    colnames(res$Csup) <- axes
  }
  res
}

# --- Parts d'inertie brutes et corrigées (Benzécri) -------------------------
tab_acm <- function(x, K = length(x$mu)) {
  T0 <- data.frame(mu = x$mu, part = 100 * x$mu / x$inertie,
                   cumul = cumsum(100 * x$mu / x$inertie), benzecri = x$tau_benz)[seq_len(K), ]
  T0
}

# --- Aides à l'interprétation des modalités (contributions en %) ------------
aides_acm <- function(x, axes = 1:2) {
  T0 <- cbind(effectif = x$ns, x$G[, axes, drop = FALSE], 100 * x$ctrC[, axes, drop = FALSE],
              x$cos2C[, axes, drop = FALSE])
  colnames(T0) <- c("effectif", paste0("F", axes), paste0("CTR", axes, " (%)"), paste0("cos2_", axes))
  T0
}

# --- Plan des modalités de l'ACM --------------------------------------------
# une couleur par variable active ; modalités supplémentaires en gris
plan_acm <- function(x, axes = c(1, 2), cex.lab = 0.8, sup = TRUE, relier = FALSE) {
  co <- couleurs_add()
  B <- x$G[, axes, drop = FALSE]
  Bs <- if (sup && !is.null(x$Gsup)) x$Gsup[, axes, drop = FALSE] else NULL
  tout <- rbind(B, Bs)
  rx <- range(tout[, 1], 0); ry <- range(tout[, 2], 0)
  mx <- 0.18 * diff(rx) + 0.02; my <- 0.18 * diff(ry) + 0.02
  pc <- 100 * x$mu / x$inertie
  graphics::plot(tout[, 1], tout[, 2], type = "n", asp = 1,
                 xlim = rx + c(-mx, mx), ylim = ry + c(-my, my),
                 xlab = sprintf("F%d (%s)", axes[1], pct(pc[axes[1]])),
                 ylab = sprintf("F%d (%s)", axes[2], pct(pc[axes[2]])))
  graphics::abline(h = 0, v = 0, col = co$grille, lty = 2)
  vars <- unique(x$variable); cols <- rep(co$pal, length.out = length(vars))
  colv <- cols[match(x$variable, vars)]
  if (relier) for (v in vars) {
    i <- which(x$variable == v); graphics::lines(B[i, 1], B[i, 2], col = cols[match(v, vars)], lty = 3)
  }
  graphics::points(B[, 1], B[, 2], pch = 17, cex = 1.3, col = colv)
  px <- B[, 1]; py <- B[, 2]; lab <- rownames(B); col <- colv; fo <- rep(2, nrow(B))
  if (!is.null(Bs)) {
    graphics::points(Bs[, 1], Bs[, 2], pch = 5, cex = 1.3, col = co$sup)
    px <- c(px, Bs[, 1]); py <- c(py, Bs[, 2]); lab <- c(lab, rownames(Bs))
    col <- c(col, rep(co$sup, nrow(Bs))); fo <- c(fo, rep(3, nrow(Bs)))
  }
  w <- graphics::strwidth(lab, cex = cex.lab); h <- graphics::strheight(lab, cex = cex.lab)
  cy <- repousser(px, py + 1.2 * h, w / 2 + 0.01 * diff(rx), 0.6 * h)
  graphics::text(px, cy, lab, cex = cex.lab, col = col, font = fo, xpd = TRUE)
  invisible(NULL)
}
