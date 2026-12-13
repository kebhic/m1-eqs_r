# Objet  : valeur acquise d'un capital place a interets composes (TP 1)
# Auteur : Prenom Nom
# Date   : a completer

# Entrees
capital <- 150000              # capital place, en dinars
taux    <- 0.05                # taux annuel
annees  <- 3                   # duree du placement

# Calcul pas a pas : une multiplication par annee
valeur <- capital
for (k in 1:annees) {
  valeur <- valeur * (1 + taux)
}

# Sortie
valeur

# Verification par la formule directe
capital * (1 + taux)^annees
