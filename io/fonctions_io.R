# Fonctions de la rubrique « Analyse input-output » (R de base).

# lire_tes() : lit un tableau de l'ONS et rend une liste d'objets matriciels.
lire_tes <- function(annee, dossier = "io/donnees/tes") {
  T <- read.csv(file.path(dossier, sprintf("tes_dz_%d.csv", annee)), row.names = 1)
  b <- rownames(T)[1:19]
  ligne <- function(code) unlist(T[code, b])
  list(annee = annee, branches = b, libelle = T[b, "libelle"], tableau = T,
       Z = 1.0 * as.matrix(T[b, b]), PB = ligne("PB"), VA = ligne("VA"), CI = ligne("CI"),
       IMP = ligne("IMP"), RES = ligne("RES"),
       f = setNames(T[b, "EMP_FIN"], b), export = setNames(T[b, "EXPORT"], b))
}

# modele_domestique() : du tableau total au modèle de Leontief domestique.
modele_domestique <- function(t) {
  delta <- ifelse(t$RES > 1, t$PB / t$RES, 1)          # part domestique ; 1 si les ressources sont nulles
  Zd <- delta * t$Z                                    # chaque ligne i est multipliée par delta_i
  A  <- sweep(Zd, 2, t$PB, "/")                        # chaque colonne j est divisée par x_j
  L  <- solve(diag(nrow(A)) - A); dimnames(L) <- dimnames(A)
  fd <- delta * t$f
  fd[t$RES <= 1] <- t$PB[t$RES <= 1]                   # branche commerce
  c(t, list(delta = delta, Zd = Zd, A = A, L = L, fd = fd,
            c_va = t$VA / t$PB, c_imp = colSums((1 - delta) * t$Z) / t$PB))
}

rayon <- function(A) max(Mod(eigen(A)$values))
