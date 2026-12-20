# =====================================================================
#  commun/R/fonctions_tableau.R -- outils du chapitre 1 (tableau, poids,
#  covariance, corrélation, inertie), utilisés dans tout le module.
#  Variance EMPIRIQUE : division par n (ou pondération par les p_i), alors que
#  var(), sd() et cor() de R divisent par n - 1.
#  Notations (commun/notations.md, section 8.2) : X, D = diag(p_i), g, Y, V,
#  D_{1/s}, R, M, I_g = tr(V M).
# =====================================================================

# V = Y^T D Y : covariance empirique (poids w, 1/n par défaut)
covEmp <- function(X, w = NULL) {
  X <- as.matrix(X); n <- nrow(X)
  if (is.null(w)) w <- rep(1 / n, n)
  g <- colSums(w * X)                       # g = X^T D 1_n
  Y <- sweep(X, 2, g)                       # Y = X - 1_n g^T
  crossprod(Y * w, Y)                       # Y^T D Y
}

# R = D_{1/s} V D_{1/s} : corrélation (identique à cor(), qui ne dépend pas du diviseur)
corEmp <- function(X, w = NULL) {
  V <- covEmp(X, w); S1 <- diag(1 / sqrt(diag(V)))
  R <- S1 %*% V %*% S1
  dimnames(R) <- list(colnames(X), colnames(X)); R
}

# I_g = tr(V M) : inertie totale (métrique identité par défaut)
inertie <- function(X, w = NULL, M = NULL) {
  V <- covEmp(X, w)
  if (is.null(M)) M <- diag(ncol(V))
  sum(diag(V %*% M))
}
