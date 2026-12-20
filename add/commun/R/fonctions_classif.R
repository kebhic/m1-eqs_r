# =====================================================================
#  commun/R/fonctions_classif.R -- la classification en R de base
#  (analyse des données)
#  Notations :
#    n individus de poids p_i (1/n par défaut), lignes x_i du tableau X (n x p) ;
#    K classes E_1, ..., E_K (indice l), de poids q_l et de centres g_l ;
#    V = W + B : covariances totale, intra-classes et inter-classes ;
#    I = I_W + I_B (Huygens), I_W = tr W, I_B = tr B, R2 = I_B / I ;
#    critère de Ward : Delta(A, B) = q_A q_B / (q_A + q_B) ||g_A - g_B||^2.
#  Fonctions : inerties_classes(), cah_lw() (CAH par Lance-Williams, objet
#  hclust), kmeans_lloyd() (centres mobiles pas à pas), silhouette_base(),
#  vtest_quanti() (valeurs-test des moyennes de classe).
# =====================================================================

# --- Décomposition de l'inertie d'une partition ---------------------------
# X : tableau (n x p) ; classe : vecteur des classes (1..K ou facteur) ; w : poids p_i
inerties_classes <- function(X, classe, w = NULL) {
  X <- as.matrix(X); n <- nrow(X)
  if (is.null(w)) w <- rep(1 / n, n)
  classe <- factor(classe)
  g <- colSums(w * X)
  q <- as.vector(tapply(w, classe, sum)); names(q) <- levels(classe)   # poids des classes q_l
  G <- rowsum(w * X, classe) / q                                # centres g_l (K x p)
  V <- covEmp(X, w)
  Yw <- X - G[as.integer(classe), , drop = FALSE]               # écarts aux centres
  W <- crossprod(Yw * w, Yw)                                    # covariance intra-classes
  Gc <- sweep(G, 2, g)
  B <- crossprod(Gc * as.vector(q), Gc)                         # covariance inter-classes
  dimnames(W) <- dimnames(B) <- dimnames(V)
  I <- sum(diag(V)); IW <- sum(diag(W)); IB <- sum(diag(B))
  list(g = g, q = q, centres = G, V = V, W = W, B = B,
       I = I, IW = IW, IB = IB, R2 = IB / I)
}

# --- CAH par la formule de Lance-Williams ---------------------------------
# methode : "ward" (indice = perte d'inertie inter-classes Delta, sur les poids w),
# "single" (saut minimal), "complete" (saut maximal), "average" (saut moyen) ;
# les trois dernières travaillent sur les distances euclidiennes d(i, i').
# Renvoie un objet "hclust" (plot(), cutree() fonctionnent) et la table des fusions.
cah_lw <- function(X, methode = c("ward", "single", "complete", "average"), w = NULL) {
  methode <- match.arg(methode)
  X <- as.matrix(X); n <- nrow(X)
  if (is.null(w)) w <- rep(1 / n, n)
  noms <- if (is.null(rownames(X))) as.character(seq_len(n)) else rownames(X)
  D2 <- as.matrix(stats::dist(X))^2
  Dl <- if (methode == "ward") outer(w, w) / outer(w, w, "+") * D2 else sqrt(D2)
  diag(Dl) <- Inf
  actif <- rep(TRUE, n); masse <- w; taille <- rep(1, n); id <- -seq_len(n)
  merge <- matrix(0L, n - 1, 2); h <- numeric(n - 1); fus <- character(n - 1)
  membres <- as.list(seq_len(n))
  for (e in seq_len(n - 1)) {
    Dm <- Dl; Dm[!actif, ] <- Inf; Dm[, !actif] <- Inf
    k <- which(Dm == min(Dm), arr.ind = TRUE)
    k <- k[k[, 1] < k[, 2], , drop = FALSE][1, ]               # première paire minimale
    a <- k[1]; b <- k[2]; h[e] <- Dl[a, b]
    merge[e, ] <- c(id[a], id[b])
    fus[e] <- paste0("{", paste(noms[membres[[a]]], collapse = ","), "} + {",
                     paste(noms[membres[[b]]], collapse = ","), "}")
    for (c in which(actif)) if (c != a && c != b) {             # mise à jour de Lance-Williams
      nv <- switch(methode,
        ward = ((masse[a] + masse[c]) * Dl[a, c] + (masse[b] + masse[c]) * Dl[b, c] -
                  masse[c] * Dl[a, b]) / (masse[a] + masse[b] + masse[c]),
        single = min(Dl[a, c], Dl[b, c]),
        complete = max(Dl[a, c], Dl[b, c]),
        average = (taille[a] * Dl[a, c] + taille[b] * Dl[b, c]) / (taille[a] + taille[b]))
      Dl[a, c] <- Dl[c, a] <- nv
    }
    masse[a] <- masse[a] + masse[b]; taille[a] <- taille[a] + taille[b]
    membres[[a]] <- c(membres[[a]], membres[[b]]); actif[b] <- FALSE; id[a] <- e
  }
  ordre <- function(e) unlist(lapply(merge[e, ], function(m) if (m < 0) -m else ordre(m)))
  res <- list(merge = merge, height = h, order = ordre(n - 1), labels = noms,
              method = methode, call = match.call(), dist.method = "euclidean",
              fusions = data.frame(etape = seq_len(n - 1), fusion = fus, indice = h))
  class(res) <- "hclust"
  res
}

# --- Centres mobiles (algorithme de Lloyd) pas à pas ------------------------
# centres : matrice K x p des centres initiaux (par exemple X[c(1, 4), ])
kmeans_lloyd <- function(X, centres, iter = 20, w = NULL) {
  X <- as.matrix(X); n <- nrow(X); centres <- as.matrix(centres); K <- nrow(centres)
  if (is.null(w)) w <- rep(1 / n, n)
  hist <- data.frame(); classe0 <- rep(0L, n)
  for (t in seq_len(iter)) {
    d2 <- sapply(seq_len(K), function(l) rowSums(sweep(X, 2, centres[l, ])^2))
    classe <- max.col(-matrix(d2, n), ties.method = "first")   # affectation
    centres <- rowsum(w * X, factor(classe, levels = seq_len(K))) /
               as.vector(tapply(w, factor(classe, levels = seq_len(K)), sum))   # recentrage
    IW <- sum(w * rowSums((X - centres[classe, , drop = FALSE])^2))
    hist <- rbind(hist, data.frame(iteration = t, classes = paste(classe, collapse = ""), I_W = IW))
    if (all(classe == classe0)) break
    classe0 <- classe
  }
  names(classe) <- rownames(X)
  list(classe = classe, centres = centres, IW = IW, historique = hist)
}

# --- Silhouette de chaque individu ------------------------------------------
silhouette_base <- function(X, classe) {
  D <- as.matrix(stats::dist(as.matrix(X))); classe <- as.vector(classe)
  s <- sapply(seq_len(nrow(D)), function(i) {
    meme <- classe == classe[i] & seq_along(classe) != i
    if (!any(meme)) return(0)                                    # classe réduite à i
    a <- mean(D[i, meme])
    b <- min(sapply(setdiff(unique(classe), classe[i]), function(l) mean(D[i, classe == l])))
    (b - a) / max(a, b)
  })
  names(s) <- rownames(D); s
}

# --- Valeurs-test des moyennes de classe (variables quantitatives) ---------
# v = (moyenne de la classe - moyenne générale) / sqrt(((n - n_l) / (n - 1)) * s^2 / n_l),
# s^2 variance empirique ; |v| > 2 : variable caractéristique de la classe (au seuil de 5 %)
vtest_quanti <- function(X, classe) {
  X <- as.matrix(X); n <- nrow(X); classe <- factor(classe)
  m <- colMeans(X); s2 <- colMeans(sweep(X, 2, m)^2)
  t(sapply(levels(classe), function(l) {
    i <- classe == l; nl <- sum(i)
    (colMeans(X[i, , drop = FALSE]) - m) / sqrt((n - nl) / (n - 1) * s2 / nl)
  }))
}

# --- Indice de Rand entre deux partitions ------------------------------------
# part des paires d'individus classées de la même façon (ensemble ou séparés) par les deux
rand_index <- function(a, b) {
  m <- outer(a, a, "==") == outer(b, b, "==")
  mean(m[upper.tri(m)])
}
