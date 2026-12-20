# =====================================================================
#  commun/R/fonctions_acp.R -- l'ACP en R de base (analyse des données)
#  Notations :
#    X = (x_ij) n x p ; D = diag(p_i) ; g = X^T D 1_n ; Y = X - 1_n g^T ;
#    V = Y^T D Y ; D_{1/s} ; Z = Y D_{1/s} ; R = Z^T D Z ;
#    lambda_k ; facteurs u_k (colonnes de U) ; composantes c_k = Y u_k
#    (ACP non normée) ou Z u_k (ACP normée) : F = (F_ik), axes F_k ;
#    corrélations des variables r(X_j, F_k) (matrice C).
#    Noms des sorties : F, C, U, lam.
#  Convention : variances et covariances divisées par n (poids 1/n) ;
#  var(), sd() et cov() de R divisent par n - 1.
#  Signe des vecteurs propres : orienter() (la même règle partout).
# =====================================================================

# --- Orientation des vecteurs propres --------------------------------------
# Un vecteur propre n'est défini qu'au signe près. Règle : la somme des
# composantes est positive ; si elle est nulle, la plus grande composante
# en valeur absolue est positive (la dernière d'entre elles en cas d'égalité).
orienter <- function(U) {
  U <- as.matrix(U)
  for (k in seq_len(ncol(U))) {
    s <- sum(U[, k])
    if (abs(s) < 1e-8) {
      m <- max(abs(U[, k]))
      j <- max(which(abs(abs(U[, k]) - m) < 1e-8))
      s <- U[j, k]
    }
    if (s < 0) U[, k] <- -U[, k]
  }
  U
}

# --- ACP complète en R de base ---------------------------------------------
# X : individus en lignes, variables quantitatives en colonnes
# normee = TRUE  : métrique M = D_{1/s^2} (on diagonalise R, F = Z U)
# normee = FALSE : métrique M = I_p (on diagonalise V, F = Y U)
# poids = NULL   : p_i = 1/n ; sinon poids positifs ramenés à une somme de 1
acp_base <- function(X, normee = TRUE, poids = NULL) {
  X  <- as.matrix(X)
  n  <- nrow(X); p <- ncol(X)
  pw <- if (is.null(poids)) rep(1 / n, n) else poids / sum(poids)
  D  <- diag(pw, n)                         # D = diag(p_i)
  un <- rep(1, n)                           # 1_n
  g  <- drop(t(X) %*% D %*% un)             # g = X^T D 1_n
  Y  <- X - un %*% t(g)                     # Y = X - 1_n g^T
  V  <- t(Y) %*% D %*% Y                    # V = Y^T D Y
  s  <- sqrt(diag(V))                       # s_j = sqrt(v_jj)
  Ds <- diag(1 / s, p)                      # D_{1/s}
  Z  <- Y %*% Ds                            # Z = Y D_{1/s}
  R  <- t(Z) %*% D %*% Z                    # R = Z^T D Z
  dimnames(Y) <- dimnames(Z) <- dimnames(X)
  dimnames(V) <- dimnames(R) <- list(colnames(X), colnames(X))
  A  <- if (normee) R else V                # matrice diagonalisée
  e  <- eigen(A, symmetric = TRUE)
  lam <- e$values
  lam[abs(lam) < 1e-10 * max(abs(lam))] <- 0
  axes <- paste0("F", seq_len(p))
  U  <- orienter(e$vectors)                 # facteurs principaux u_k
  dimnames(U) <- list(colnames(X), axes)
  T0 <- if (normee) Z else Y                # tableau projeté
  C  <- T0 %*% U                            # coordonnées : F = Z U ou Y U
  dimnames(C) <- list(rownames(X), axes)
  # r(c_k ; x^j) = sqrt(lambda_k) u_jk (normée) ; / s_j en plus (non normée)
  corr <- U %*% diag(sqrt(lam), p)
  if (!normee) corr <- diag(1 / s, p) %*% corr
  dimnames(corr) <- list(colnames(X), axes)
  d2   <- rowSums(T0^2)                     # d^2(e_i, g) dans la métrique M
  cos2 <- C^2 / ifelse(d2 > 1e-12, d2, NA)
  ctr  <- sweep(pw * C^2, 2, ifelse(lam > 1e-12, lam, NA), "/")
  names(lam) <- axes
  list(X = X, n = n, p = p, D = D, un = un, g = g, Y = Y, V = V, s = s,
       Ds = Ds, Z = Z, R = R, lam = lam, U = U, F = C, C = corr,
       d2 = d2, cos2 = cos2, ctr = ctr, inertie = sum(diag(A)),
       normee = normee, poids = pw)
}

# --- Projection d'individus supplémentaires ---------------------------------
# xs : matrice (ou vecteur) des individus supplémentaires, mêmes colonnes que X ;
# on utilise g et s des individus actifs : c*_k = sum_j z*_j u_jk
acp_supplementaires <- function(a, xs) {
  xs <- if (is.null(dim(xs))) matrix(xs, nrow = 1, dimnames = list(NULL, names(xs))) else as.matrix(xs)
  ys <- sweep(xs, 2, a$g)
  ts <- if (a$normee) sweep(ys, 2, a$s, "/") else ys
  cs <- ts %*% a$U
  dimnames(cs) <- list(rownames(xs), colnames(a$U))
  cs
}

# --- Tableau des valeurs propres -------------------------------------------
tab_valeurs_propres <- function(lam) {
  p <- 100 * lam / sum(lam)
  data.frame(lambda = round(lam, 4), pourcentage = round(p, 2),
             cumul = round(cumsum(p), 2), row.names = names(lam) %||% paste0("F", seq_along(lam)))
}
`%||%` <- function(a, b) if (is.null(a)) b else a

# --- Étiquette d'un axe : « Axe 1 (46.7 %) » ---------------------------------
etiquette_axe <- function(lam, k) paste0("F", k, " (", pct(100 * lam[k] / sum(lam)), ")")

# --- Éboulis des valeurs propres -------------------------------------------
eboulis <- function(lam, kaiser = TRUE) {
  co <- couleurs_add()
  p  <- 100 * lam / sum(lam)
  b  <- graphics::barplot(lam, names.arg = seq_along(lam), col = co$barre, border = NA,
                          ylim = c(0, max(lam) * 1.18), ylab = "Valeur propre", xlab = "Axe")
  graphics::lines(b, lam, col = co$ligne, lwd = 2)
  graphics::points(b, lam, pch = 19, col = co$point, cex = 1.1)
  graphics::text(b, lam, pct(p), pos = 3, cex = 0.8, col = co$texte, xpd = TRUE)
  if (kaiser) graphics::abline(h = 1, lty = 2, col = co$kaiser, lwd = 1.5)
  invisible(b)
}

# --- Écarter des étiquettes qui se chevauchent (R de base) ------------------
repousser <- function(cx, cy, lx, ly, iter = 200) {
  for (it in seq_len(iter)) {
    bouge <- FALSE
    for (i in seq_along(cx)) for (j in seq_along(cx)) if (i < j) {
      dx <- cx[j] - cx[i]; dy <- cy[j] - cy[i]
      if (abs(dx) < lx[i] + lx[j] && abs(dy) < ly[i] + ly[j]) {
        d <- (ly[i] + ly[j] - abs(dy)) / 2 + 1e-4
        sg <- if (dy > 0 || (dy == 0 && j > i)) 1 else -1
        cy[i] <- cy[i] - sg * d; cy[j] <- cy[j] + sg * d; bouge <- TRUE
      }
    }
    if (!bouge) break
  }
  cy
}

# --- Cercle des corrélations -------------------------------------------------
# corr : r(X_j, F_k) (a$C) ; corr_sup : variables supplémentaires (pointillés)
cercle_correlations <- function(corr, lam, axes = c(1, 2), cex.lab = 0.9, corr_sup = NULL) {
  co <- couleurs_add()
  graphics::plot(0, 0, type = "n", asp = 1, xlim = c(-1.15, 1.15), ylim = c(-1.15, 1.15),
                 xlab = etiquette_axe(lam, axes[1]), ylab = etiquette_axe(lam, axes[2]))
  t <- seq(0, 2 * pi, length.out = 300)
  graphics::lines(cos(t), sin(t), col = co$doux, lwd = 1.2)
  graphics::abline(h = 0, v = 0, col = co$grille, lty = 3)
  x <- corr[, axes[1]]; y <- corr[, axes[2]]
  graphics::arrows(0, 0, x, y, length = 0.08, col = co$fleche, lwd = 1.8)
  lab <- rownames(corr); colet <- rep(co$etiq, length(x))
  if (!is.null(corr_sup)) {
    graphics::arrows(0, 0, corr_sup[, axes[1]], corr_sup[, axes[2]], length = 0.06,
                     col = co$sup, lwd = 1.2, lty = 2)
    x <- c(x, corr_sup[, axes[1]]); y <- c(y, corr_sup[, axes[2]])
    lab <- c(lab, rownames(corr_sup)); colet <- c(colet, rep(co$sup, nrow(corr_sup)))
  }
  droite <- x >= 0
  w  <- graphics::strwidth(lab, cex = cex.lab, font = 2)
  h  <- graphics::strheight(lab, cex = cex.lab, font = 2)
  cx <- ifelse(droite, x + 0.04 + w / 2, x - 0.04 - w / 2)
  cy <- repousser(cx, y, w / 2 + 0.01, 0.6 * h + 0.01)
  graphics::text(cx, cy, lab, font = 2, col = colet, cex = cex.lab, xpd = TRUE)
  invisible(NULL)
}

# --- Plan factoriel des individus --------------------------------------------
# C : coordonnées F_ik (a$F) ; etiquettes : individus à nommer (défaut : tous)
plan_individus <- function(C, lam, axes = c(1, 2), groupe = NULL, cex.lab = 0.8,
                           etiquettes = NULL) {
  co <- couleurs_add()
  x <- C[, axes[1]]; y <- C[, axes[2]]
  rx <- range(x); ry <- range(y)
  mx <- 0.15 * diff(rx) + 0.3; my <- 0.15 * diff(ry) + 0.3
  ylim <- ry + c(-my, my)
  if (is.null(groupe)) colp <- co$point else {
    groupe <- factor(groupe); colp <- co$pal[as.integer(groupe)]
    ylim[1] <- ylim[1] - 0.18 * diff(ylim)
  }
  graphics::plot(x, y, type = "n", xlim = rx + c(-mx, mx), ylim = ylim,
                 xlab = etiquette_axe(lam, axes[1]), ylab = etiquette_axe(lam, axes[2]))
  graphics::abline(h = 0, v = 0, col = co$grille, lty = 2)
  graphics::points(x, y, pch = 18, cex = 1.5, col = colp)
  garde <- if (is.null(etiquettes)) rep(TRUE, length(x)) else rownames(C) %in% etiquettes
  lab <- rownames(C)[garde]; xl <- x[garde]; yl <- y[garde]
  w <- graphics::strwidth(lab, cex = cex.lab); h <- graphics::strheight(lab, cex = cex.lab)
  cy <- repousser(xl, yl + 1.1 * h, w / 2 + 0.02 * diff(rx), 0.6 * h)
  graphics::text(xl, cy, lab, cex = cex.lab, col = co$texte, xpd = TRUE)
  if (!is.null(groupe))
    graphics::legend("bottom", legend = levels(groupe), pch = 18, horiz = TRUE,
                     col = co$pal[seq_along(levels(groupe))], bty = "n",
                     text.col = co$texte, cex = 0.8)
  invisible(NULL)
}
