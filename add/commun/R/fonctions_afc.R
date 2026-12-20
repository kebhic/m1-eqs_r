# =====================================================================
#  commun/R/fonctions_afc.R -- l'AFC en R de base (analyse des données)
#  Notations de l'AFC :
#    N = (n_ij) I x J, marges n_i., n_.j, effectif n ; P = N / n ;
#    masses r = (p_i.), c = (p_.j) ; D_I = diag(r), D_J = diag(c) ;
#    profils-lignes D_I^-1 P, profils-colonnes D_J^-1 P^t ;
#    T = S^t S (valeurs propres lambda_k, K = min(I, J) - 1 axes) ;
#    coordonnées F_ik (lignes), G_jk (colonnes), axes F1, F2... ;
#    transition G = D_J^-1 P^t F / sqrt(lambda), F = D_I^-1 P G / sqrt(lambda) ;
#    Phi^2 = chi^2 / n = somme des lambda_k.
#  Sorties : F, G, Fsup, Gsup, ctrL, ctrC, cos2L, cos2C, DI, DJ.
#  Le calcul passe par la matrice symétrique S^T S (résidus standardisés
#  S = (P - r c^T) / sqrt(r c^T), P = N / n), qui a les mêmes valeurs propres
#  non triviales ; ses vecteurs propres sont orientés par orienter().
# =====================================================================

afc_base <- function(N, lignes_sup = NULL, colonnes_sup = NULL) {
  N <- as.matrix(N)
  if (any(N < 0)) stop("afc_base() : effectifs négatifs")
  n  <- sum(N); m1 <- nrow(N); m2 <- ncol(N)
  ni <- rowSums(N); nj <- colSums(N)             # marges n_i. et n_.j
  P  <- N / n; r <- ni / n; cc <- nj / n         # fréquences et masses
  DI <- diag(r, m1); DJ <- diag(cc, m2)          # D_I, D_J
  E  <- outer(r, cc)                             # indépendance
  S  <- (P - E) / sqrt(E)                        # résidus standardisés
  STS <- t(S) %*% S                              # m2 x m2, symétrique
  e  <- eigen(STS, symmetric = TRUE)
  K  <- min(m1, m2) - 1                          # nombre d'axes non triviaux
  lam <- e$values[seq_len(K)]; lam[abs(lam) < 1e-12] <- 0
  axes <- paste0("F", seq_len(K))
  U  <- orienter(e$vectors[, seq_len(K), drop = FALSE])
  dimnames(U) <- list(colnames(N), axes)
  sl <- sqrt(lam)
  b  <- sweep(U, 2, sl, "*") / sqrt(cc)          # colonnes b_jk
  a  <- (S %*% U) / sqrt(r)                      # lignes a_ik
  dimnames(a) <- list(rownames(N), axes); dimnames(b) <- list(colnames(N), axes)
  PL <- N / ni                                   # profils-lignes D1^-1 N
  PC <- t(N) / nj                                # profils-colonnes D2^-1 N^T
  d2L <- rowSums(sweep(PL, 2, cc)^2 / rep(cc, each = m1))   # chi2(i, g_L)
  d2C <- rowSums(sweep(PC, 2, r)^2 / rep(r, each = m2))     # chi2(j, g_C)
  nz <- lam > 0
  ctrL <- matrix(0, m1, K, dimnames = dimnames(a)); ctrC <- matrix(0, m2, K, dimnames = dimnames(b))
  ctrL[, nz] <- sweep(r * a[, nz, drop = FALSE]^2, 2, lam[nz], "/")
  ctrC[, nz] <- sweep(cc * b[, nz, drop = FALSE]^2, 2, lam[nz], "/")
  names(lam) <- axes
  res <- list(N = N, n = n, ni = ni, nj = nj, DI = DI, DJ = DJ, P = P, r = r, c = cc,
              PL = PL, PC = PC, S = S, Tm = STS, lam = lam, U = U, F = a, G = b,
              d2L = d2L, d2C = d2C, ctrL = ctrL, ctrC = ctrC,
              cos2L = a^2 / d2L, cos2C = b^2 / d2C,
              khi2 = n * sum(lam), Phi2 = sum(lam), inertie = sum(lam))
  # éléments supplémentaires : formules de transition
  if (!is.null(lignes_sup)) {
    Ls <- as.matrix(lignes_sup); Ls <- Ls / rowSums(Ls)
    res$Fsup <- sweep(Ls %*% b, 2, sl, "/"); colnames(res$Fsup) <- axes
  }
  if (!is.null(colonnes_sup)) {
    Cs <- as.matrix(colonnes_sup); Cs <- t(t(Cs) / colSums(Cs))
    res$Gsup <- sweep(t(Cs) %*% a, 2, sl, "/"); colnames(res$Gsup) <- axes
  }
  res
}

# --- Test du khi-deux d'indépendance (comme chisq.test, sans correction) --
khi2_test <- function(N) {
  N <- as.matrix(N); n <- sum(N)
  E <- outer(rowSums(N), colSums(N)) / n
  k2 <- sum((N - E)^2 / E)
  ddl <- (nrow(N) - 1) * (ncol(N) - 1)
  list(khi2 = k2, ddl = ddl, p_valeur = stats::pchisq(k2, ddl, lower.tail = FALSE),
       Phi2 = k2 / n, effectifs_theoriques = E)
}

# --- Plan factoriel de l'AFC (représentation simultanée) -------------------
# lignes en losanges, colonnes en triangles, supplémentaires en gris ;
# etiquettes : lignes à nommer (NULL : toutes) ; fleches : trajectoire d'une
# ligne supplémentaire vers la ligne active de même nom (ex. 2010 -> 2016)
plan_afc <- function(x, axes = c(1, 2), cex.lab = 0.8, sup = TRUE, lignes = TRUE,
                     colonnes = TRUE, etiquettes = NULL, fleches = FALSE) {
  co <- couleurs_add()
  L <- x$F[, axes, drop = FALSE]; C <- x$G[, axes, drop = FALSE]
  Ls <- if (sup && !is.null(x$Fsup)) x$Fsup[, axes, drop = FALSE] else NULL
  Cs <- if (sup && !is.null(x$Gsup)) x$Gsup[, axes, drop = FALSE] else NULL
  tout <- rbind(if (lignes) L, if (colonnes) C, Ls, Cs)
  rx <- range(tout[, 1], 0); ry <- range(tout[, 2], 0)
  mx <- 0.18 * diff(rx) + 0.02; my <- 0.18 * diff(ry) + 0.02
  graphics::plot(tout[, 1], tout[, 2], type = "n", asp = 1,
                 xlim = rx + c(-mx, mx), ylim = ry + c(-my, my),
                 xlab = etiquette_axe(x$lam, axes[1]), ylab = etiquette_axe(x$lam, axes[2]))
  graphics::abline(h = 0, v = 0, col = co$grille, lty = 2)
  blocs <- list(if (lignes) list(L, co$point, 18, 1), if (colonnes) list(C, co$fleche, 17, 2),
                list(Ls, co$sup, 5, 1), list(Cs, co$sup, 2, 3))
  px <- py <- numeric(0); lab <- character(0); col <- character(0); fo <- numeric(0)
  if (fleches && !is.null(Ls)) {
    if (!is.null(etiquettes)) Ls <- Ls[rownames(Ls) %in% etiquettes, , drop = FALSE]
    blocs[[3]] <- list(Ls, co$sup, 5, 1)
    q <- intersect(rownames(Ls), rownames(L))
    graphics::arrows(Ls[q, 1], Ls[q, 2], L[q, 1], L[q, 2], length = 0.07, col = co$sup, lwd = 1.2)
  }
  for (bl in blocs) if (!is.null(bl) && !is.null(bl[[1]]) && nrow(bl[[1]]) > 0) {
    B <- bl[[1]]
    graphics::points(B[, 1], B[, 2], pch = bl[[3]], cex = 1.4, col = bl[[2]])
    if (!is.null(etiquettes) && bl[[3]] %in% c(18, 5)) B <- B[rownames(B) %in% etiquettes, , drop = FALSE]
    if ((fleches && bl[[3]] == 5) || nrow(B) == 0) next
    px <- c(px, B[, 1]); py <- c(py, B[, 2]); lab <- c(lab, rownames(B))
    col <- c(col, rep(bl[[2]], nrow(B))); fo <- c(fo, rep(bl[[4]], nrow(B)))
  }
  w <- graphics::strwidth(lab, cex = cex.lab); h <- graphics::strheight(lab, cex = cex.lab)
  cy <- repousser(px, py + 1.2 * h, w / 2 + 0.01 * diff(rx), 0.6 * h)
  graphics::text(px, cy, lab, cex = cex.lab, col = col, font = fo, xpd = TRUE)
  invisible(NULL)
}

# --- Aides à l'interprétation (contributions en %) --------------------------
aides_afc <- function(x, cote = c("lignes", "colonnes"), axes = 1:2) {
  cote <- match.arg(cote)
  T0 <- if (cote == "lignes")
    cbind(masse = x$r, x$F[, axes, drop = FALSE], 100 * x$ctrL[, axes, drop = FALSE], x$cos2L[, axes, drop = FALSE])
  else
    cbind(masse = x$c, x$G[, axes, drop = FALSE], 100 * x$ctrC[, axes, drop = FALSE], x$cos2C[, axes, drop = FALSE])
  colnames(T0) <- c("masse", paste0("F", axes), paste0("CTR", axes, " (%)"), paste0("cos2_", axes))
  T0
}
