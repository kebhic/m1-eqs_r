# TP 13 - Script à corriger
# Croissance du produit national en valeur, fichier data/longley.csv
# Ce script contient QUATRE défauts. Ne les corrigez pas au hasard :
# appliquez la méthode du chapitre 14.

longley <- read.csv("data/longley.csv")
pnb <- longley$GNP
n <- length(pnb)

# 1. Taux de croissance annuels, en pourcentage
croissance <- diff(pnb) / pnb[-1] * 100
round(croissance, 2)

# 2. Année de la plus forte croissance
annee_max <- longley$Year[which.max(croissance)]
annee_max

# 3. Emploi moyen sur la période
emploi_moyen <- mean(longley$employed)
emploi_moyen

# 4. Tableau des résultats
tableau <- data.frame(annee = longley$Year, croissance = round(croissance, 2))
tableau
