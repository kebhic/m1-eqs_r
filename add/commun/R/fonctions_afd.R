# =====================================================================
#  commun/R/fonctions_afd.R -- l'analyse factorielle discriminante en R de base
#  (analyse des données)
#  Notations de l'AFD :
#    n individus e_i de poids p_i (1/n par défaut), lignes du tableau X (n x p) ;
#    K groupes E_1, ..., E_K connus (indice l), de poids q_l et de centres g_l ;
#    V = W + B : covariances totale, intra-groupes et inter-groupes (empiriques, en 1/n) ;
#    facteurs discriminants u_k : V^{-1} B u_k = lambda_k u_k, u_k' V u_k = 1 ;
#    axes discriminants a_k = V u_k ; rho_k = lambda_k / (1 - lambda_k) (valeurs propres de W^{-1} B) ;
#    scores F_ik = (e_i - g)^t u_k (sortie F), centres projetés (sortie Fg) ;
#    distance de Mahalanobis D2(x, g_l) = (x - g_l)^t W^{-1} (x - g_l).
#  Fonctions : afd_base(), fisher_deux(), mahalanobis_centres(), affecter_afd(),
#  confusion_afd(), afd_loo() (validation croisée « leave-one-out »).
#  MASS::lda() estime W avec le facteur n - K : mêmes axes, mêmes affectations
#  avec des probabilités a priori égales ; une affectation limite peut changer
#  avec des probabilités a priori inégales.
# =====================================================================

# --- AFD complète --------------------------------------------------------------
# X : tableau (n x p) ; groupe : facteur des groupes connus ; w : poids p_i
# Orientation : le premier coefficient non nul de chaque facteur u_k est positif
# (le signe d'un vecteur propre est arbitraire) ; signes = c(1, -1, ...) le retourne.
afd_base <- function(X, groupe, w = NULL, signes = NULL) {
  X <- as.matrix(X); n <- nrow(X); p <- ncol(X)
  if (is.null(w)) w <- rep(1 / n, n)
  groupe <- droplevels(factor(groupe)); K <- nlevels(groupe)
  ic <- inerties_classes(X, groupe, w)                     # g, q, centres, V, W, B
  V <- ic$V; W <- ic$W; B <- ic$B
  r <- min(K - 1, p)
  # problème symétrique : S = V^{-1/2} B V^{-1/2}, puis u = V^{-1/2} b
  e <- eigen(V, symmetric = TRUE)
  Vmd <- e$vectors %*% diag(1 / sqrt(e$values), p) %*% t(e$vectors)
  s <- eigen(Vmd %*% B %*% Vmd, symmetric = TRUE)
  lambda <- pmin(pmax(s$values[seq_len(r)], 0), 1)
  U <- Vmd %*% s$vectors[, seq_len(r), drop = FALSE]
  for (k in seq_len(r)) {
    j <- which(abs(U[, k]) > 1e-10)[1]
    if (U[j, k] < 0) U[, k] <- -U[, k]
    if (!is.null(signes)) U[, k] <- signes[k] * U[, k]
  }
  dimnames(U) <- list(colnames(X), paste0("F", seq_len(r)))
  A <- V %*% U                                             # axes discriminants a_k = V u_k
  Y <- sweep(X, 2, ic$g)
  scores <- Y %*% U; rownames(scores) <- rownames(X)
  sc_centres <- sweep(ic$centres, 2, ic$g) %*% U
  Wi <- solve(W)
  D2 <- outer(seq_len(K), seq_len(K), Vectorize(function(a, b) {
    d <- ic$centres[a, ] - ic$centres[b, ]; as.numeric(t(d) %*% Wi %*% d) }))
  dimnames(D2) <- list(levels(groupe), levels(groupe))
  eta2 <- diag(B) / diag(V)                                # rapports de corrélation univariés
  list(g = ic$g, q = ic$q, centres = ic$centres, V = V, W = W, B = B,
       lambda = lambda, rho = lambda / (1 - lambda), U = U, A = A,
       F = scores, Fg = sc_centres, D2 = D2, eta2 = eta2,
       corr = cor(X, scores), groupe = groupe, Wi = Wi)
}

# --- Deux groupes : la fonction de Fisher ------------------------------------------
# u proportionnel à W^{-1}(g_1 - g_2) ; normalisations u'Wu = 1 (score intra réduit)
# et u'Vu = 1 (Saporta) ; seuil géométrique : score du milieu des centres.
fisher_deux <- function(X, groupe, w = NULL) {
  X <- as.matrix(X); groupe <- droplevels(factor(groupe))
  stopifnot(nlevels(groupe) == 2)
  ic <- inerties_classes(X, groupe, w)
  delta <- ic$centres[1, ] - ic$centres[2, ]
  brut <- as.vector(solve(ic$W, delta)); names(brut) <- colnames(X)   # W^{-1} delta
  D2 <- sum(delta * brut)
  rho <- prod(ic$q) * D2; lambda <- rho / (1 + rho)
  uW <- brut / sqrt(as.numeric(t(brut) %*% ic$W %*% brut))
  uV <- brut / sqrt(as.numeric(t(brut) %*% ic$V %*% brut))
  seuil_brut <- sum(brut * (ic$centres[1, ] + ic$centres[2, ])) / 2
  list(delta = delta, brut = brut, uW = uW, uV = uV, D2 = D2, rho = rho, lambda = lambda,
       score_brut = as.vector(X %*% brut), seuil_brut = seuil_brut,
       centres = ic$centres, W = ic$W, B = ic$B, V = ic$V, q = ic$q)
}

# --- Distances de Mahalanobis aux centres ----------------------------------------
# Xn : points à affecter (m x p) ; renvoie la matrice m x K des d2(x, g_l)
mahalanobis_centres <- function(Xn, afd) {
  Xn <- matrix(as.matrix(Xn), ncol = ncol(afd$W), dimnames = list(rownames(as.matrix(Xn)), colnames(afd$W)))
  D <- sapply(seq_len(nrow(afd$centres)), function(l) {
    Yl <- sweep(Xn, 2, afd$centres[l, ]); rowSums((Yl %*% afd$Wi) * Yl) })
  D <- matrix(D, nrow = nrow(Xn), dimnames = list(rownames(Xn), rownames(afd$centres)))
  D
}

# --- Règle d'affectation ---------------------------------------------------------
# prior = NULL : règle géométrique (centre le plus proche au sens de Mahalanobis) ;
# prior = vecteur des probabilités a priori : règle bayésienne, min de d2/2 - ln(pi_l)
affecter_afd <- function(Xn, afd, prior = NULL) {
  D <- mahalanobis_centres(Xn, afd)
  crit <- if (is.null(prior)) D else sweep(D / 2, 2, log(prior))
  factor(colnames(D)[max.col(-crit, ties.method = "first")], levels = colnames(D))
}

# --- Matrice de confusion et taux d'erreur ---------------------------------------
confusion_afd <- function(reel, predit) {
  m <- table(reel = reel, predit = predit)
  list(matrice = m, erreur = 1 - sum(diag(m)) / sum(m))
}

# --- Validation croisée « leave-one-out » ------------------------------------------
# chaque individu est affecté par la règle construite sur les n - 1 autres
afd_loo <- function(X, groupe, prior = NULL) {
  X <- as.matrix(X); groupe <- droplevels(factor(groupe)); n <- nrow(X)
  pred <- sapply(seq_len(n), function(i) {
    a <- afd_base(X[-i, , drop = FALSE], groupe[-i])
    as.character(affecter_afd(X[i, , drop = FALSE], a, prior))
  })
  factor(pred, levels = levels(groupe))
}
