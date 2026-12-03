library(hecmulti)
library(dplyr)
data(avarice, package = "hecmulti")
avarice <- avarice |>
  select(q1:q30) |>
  mutate(q12 = -q12, q13 = -q13, q25 = -q25)
# On travaille avec la matrice de corrélation, mais on pourrait utiliser la matrice de covariance ici
covm <- cor(avarice)
# Visualiser la matrice de corrélation
corrplot::corrplot(
  covm,
  order = "hclust",
  hclust.method = "ward.D2"
)

# L'article vise à créer une échelle, avec uniquement une variable

# Diagramme d'éboulis
eboulis(princomp(covm))
# Suggère deux facteurs

# On ajuste d'abord le modèle avec deux facteurs
# en prenant la méthode des composantes principales
fact2 <- factocp(
  avarice,
  nfact = 2
)
# Le but de l'article était de créer un seul facteur
fact1 <- factocp(
  avarice,
  nfact = 1
)
print(fact1, cut = 0.3)
creation_echelles(
  chargements = fact1$loadings,
  data = avarice,
  seuil = 0.3
)


# Ajustement par maximum de vraisemblance pour plusieurs facteurs
facto_emv <- ajustement_factanal(
  covmat = covm, # matrice de corrélation
  factors = 1:10, # candidats pour nb de facteurs
  n.obs = nrow(avarice)
)
# Ajuster le modèle avec deux facteurs
#  par maximum de vraisemblance
mod <- factanal(
  covmat = covm,
  n.obs = nrow(avarice),
  factors = which.min(facto_emv$BIC)
)
# Imprimer les chargements
print(mod, cutoff = 0.3)
