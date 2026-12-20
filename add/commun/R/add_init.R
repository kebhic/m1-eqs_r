# =====================================================================
#  commun/R/add_init.R -- initialisation commune des documents d'Analyse
#  des données. Source unique : on corrige ici.
#
#  Chargé dans la cellule « setup » de chaque document :
#     source(chemin_commun("R/add_init.R"), local = knitr::knit_global(), encoding = "UTF-8")
#  ou, depuis un document placé à deux niveaux sous la racine :
#     source("../../commun/R/add_init.R", local = knitr::knit_global(), encoding = "UTF-8")
#
#  Il définit l'écriture des nombres (point décimal),
#  la palette des figures selon le thème (options(add.theme = "clair") ou "sombre"), puis charge les fonctions
#  de l'ACP, de l'AFC, de l'ACM, de la classification et de l'AFD
#  (fonctions_acp.R, fonctions_afc.R, fonctions_acm.R, fonctions_classif.R, fonctions_afd.R).
#  Règle : aucune de ces fonctions n'est redéfinie dans un document.
# =====================================================================

# --- Où est commun/ ? On remonte depuis le dossier de travail -------------
.commun <- local({
  d <- normalizePath(getwd())
  repeat {
    if (file.exists(file.path(d, "commun", "R", "add_init.R"))) break
    parent <- dirname(d)
    if (parent == d) stop("add_init.R : dossier commun/ introuvable au-dessus de ", getwd())
    d <- parent
  }
  file.path(d, "commun")
})
chemin_commun <- function(...) file.path(.commun, ...)

# --- Chemin d'un fichier de données : toujours commun/data -----------------
chemin_donnees <- function(fichier) {
  p <- chemin_commun("data", fichier)
  if (!file.exists(p)) stop("Fichier de données absent de commun/data : ", fichier)
  p
}

# --- Nombres : point décimal partout ---------
# fr(x, d) : x arrondi à d décimales, écrit avec un point (texte et formules)
fr <- function(x, d = 2) {
  x <- round(x, d); x[abs(x) < 0.5 * 10^-d] <- 0
  formatC(x, format = "f", digits = d)
}
# pct(x, d) : pourcentage, écrit « 46.7 % » (espace avant %)
pct <- function(x, d = 1) paste0(fr(x, d), " %")
# fraction exacte quand elle est simple (14/3), sinon décimal
fraction <- function(x, d = 4, max_den = 200) {
  f <- MASS::fractions(x, max.denominator = max_den)
  ok <- abs(eval(parse(text = paste0("c(", paste(as.character(f), collapse = ","), ")"))) - x) < 1e-9
  ifelse(ok, as.character(f), fr(x, d))
}

# --- Matrices et vecteurs écrits en LaTeX ----------------------------------
mat_tex <- function(A, d = 2) {
  A <- as.matrix(A)
  lignes <- apply(A, 1, function(r) paste(fr(r, d), collapse = " & "))
  paste0("\\begin{pmatrix}", paste(lignes, collapse = "\\\\ "), "\\end{pmatrix}")
}
vec_tex <- function(v, d = 2) mat_tex(matrix(v, ncol = 1), d)
# formule entière produite par R : aucun code R entre deux $ dans les sources
M  <- function(...) paste0("$", ..., "$")
DM <- function(...) paste0("$$", ..., "$$")

# --- Thème des figures -----------------------------------------------------
theme_courant <- function() {
  if (exists("params", envir = globalenv()) && !is.null(get("params", envir = globalenv())$theme))
    get("params", envir = globalenv())$theme
  else getOption("add.theme", "clair")
}
couleurs_add <- function(theme = theme_courant()) {
  if (identical(theme, "sombre"))
    list(texte = "#F4F6F8", doux = "#B4BECB", grille = "#5A6577",
         barre = "#00E5FF", ligne = "#FFD60A", point = "#FFD60A",
         kaiser = "#FF6F61", fleche = "#00E5FF", etiq = "#FFD60A",
         sup = "#B4BECB",
         pal = c("#FFD60A", "#00E5FF", "#39FF88", "#FF6F61", "#C3A0FF", "#FF9F1C"))
  else
    list(texte = "#111827", doux = "#4B5563", grille = "#9CA3AF",
         barre = "#0B57D0", ligne = "#8A5A00", point = "#8A5A00",
         kaiser = "#B91C1C", fleche = "#0B57D0", etiq = "#8A5A00",
         sup = "#4B5563",
         pal = c("#0B57D0", "#B91C1C", "#0A7D32", "#8A5A00", "#6D28D9", "#C2410C"))
}
# À appeler avant une figure : fond transparent, couleurs du thème
.avant_figure <- function() {
  co <- couleurs_add()
  graphics::par(bg = "transparent", fg = co$texte, col.axis = co$texte,
                col.lab = co$texte, col.main = co$texte, las = 1,
                mar = c(3.4, 3.8, 1.2, 0.8), mgp = c(2.2, 0.6, 0), tcl = -0.35)
  grDevices::palette(co$pal)
}

# --- Fonctions de l'analyse des données ------------------------------------
for (.f in c("fonctions_tableau.R", "fonctions_acp.R", "fonctions_afc.R", "fonctions_acm.R", "fonctions_classif.R", "fonctions_afd.R"))
  source(chemin_commun("R", .f), local = TRUE, encoding = "UTF-8")   # dans l environnement appelant
rm(.f)
