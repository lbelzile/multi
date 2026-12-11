library(hecmulti)
library(dplyr)
## Code pour la sélection de variables
set.seed(60602)
# Diviser les bases de données
# en échantillons d'apprentissage
# et de validation
data(dbm, package = "hecmulti")
# On débute par la conversion de variables binaires en facteurs (x1 et x5)
# et on change les étiquettes pour éviter d'avoir des noms illogiques pour
# les interactions, par exemple x23 pour x2 niveau 3.
dbm <- dbm |>
  dplyr::mutate(
    x1 = factor(x1, labels = LETTERS[1:2]),
    x3 = factor(x3, labels = LETTERS[1:3]),
    x4 = factor(x4, labels = LETTERS[1:5]),
    x5 = factor(x5, labels = LETTERS[1:2])
  )
valid <- dbm[dbm$test == 1, ] |>
  dplyr::select(!c(ymontant, test))
appr <- dbm[dbm$test == 0, ] |>
  dplyr::select(!c(ymontant, test))
# Formule du modèle avec toutes les interactions
# d'ordre 2 (.^2) et les termes quadratiques I(x^2)
formule <- formula(
  yachat ~
    .^2 +
      I(x2^2) +
      I(x6^2) +
      I(x7^2) +
      I(x8^2) +
      I(x9^2) +
      I(x10^2)
)
# Nouvelles bases de données avec toutes ces variables
# On retire la première colonne (1, ordonnée à l'origine)
appr_c <- data.frame(
  cbind(model.matrix(formule, data = appr)[, -1]),
  y = as.integer(appr$yachat)
)
valid_c <- data.frame(
  cbind(model.matrix(formule, data = valid)[, -1]),
  y = as.integer(valid$yachat)
)
valid_ymontant <- with(dbm, ymontant[test == 1L])

# Ajustement des différents modèles

# Modèle avec toutes les variables principales
base <- glm(yachat ~ ., data = appr, family = binomial)
# Calcul du point de coupe optimal
#  (par validation croisée)
base_coupe <- hecmulti::select_pcoupe(
  modele = base,
  c00 = 0,
  c01 = 0,
  c10 = -10,
  c11 = 57
)
# Performance sur données de validation
base_pred <-
  predict(object = base, newdata = valid, type = "response") > base_coupe$optim
base_perfo <-
  -10 * sum(base_pred) + sum(valid_ymontant[base_pred], na.rm = TRUE)

# Modèle avec toutes les variables + interactions
# Ajustement
complet <- glm(formula = formule, data = appr, family = binomial)
# Sélection du point de coupure
complet_coupe <- hecmulti::select_pcoupe(
  modele = complet,
  c00 = 0,
  c01 = 0,
  c10 = -10,
  c11 = 57
)
# Performance sur données de validation
complet_pred <-
  predict(object = complet, newdata = valid, type = "response") >
    complet_coupe$optim
# Revenu
complet_perfo <-
  -10 * sum(complet_pred) + sum(valid_ymontant[complet_pred], na.rm = TRUE)

# Sélection de modèle avec algorithme glouton
# Recherche séquentielle (AIC)
seqAIC <- step(
  object = complet,
  direction = "both", # séquentielle
  k = 2, # AIC
  trace = 0
)
seqAIC_coupe <-
  hecmulti::select_pcoupe(
    modele = seqAIC,
    c00 = 0,
    c01 = 0,
    c10 = -10,
    c11 = 57
  )
seqAIC_pred <-
  predict.glm(object = seqAIC, newdata = valid, type = "response") >
    seqAIC_coupe$optim
seqAIC_perfo <-
  -10 * sum(seqAIC_pred) + sum(valid_ymontant[seqAIC_pred], na.rm = TRUE)
# Recherche séquentielle (BIC)
seqBIC <- step(
  object = complet,
  direction = "both", # séquentielle
  k = log(nobs(complet)), #BIC
  trace = 0
)
seqBIC_coupe <- hecmulti::select_pcoupe(
  modele = seqBIC,
  c00 = 0,
  c01 = 0,
  c10 = -10,
  c11 = 57
)
seqBIC_pred <-
  predict.glm(object = seqBIC, newdata = valid, type = "response") >
    seqBIC_coupe$optim
seqBIC_perfo <-
  -10 * sum(seqBIC_pred) + sum(valid_ymontant[seqBIC_pred], na.rm = TRUE)

# Recherche exhaustive par algorithm génétique
# avec moins de variables
appr_r <- data.frame(
  cbind(model.matrix(seqAIC)[, -1], y = appr$yachat)
)
valid_r <- data.frame(
  model.matrix(formula(seqAIC), data = valid)[, -1]
)
library(glmulti)
exgen <- glmulti::glmulti(
  y = y ~ .,
  #nombre de variables limitées
  data = appr_r,
  level = 1, # sans interaction
  method = "g", # recherche génétique
  crit = "bic", # critère (AIC, BIC, ...)
  confsetsize = 1, # meilleur modèle uniquement
  plotty = FALSE,
  report = FALSE, # sans graphique ou rapport
  fitfunction = "glm"
)
# Redéfinir le modèle via "glm"
exgen_modele <-
  glm(exgen@objects[[1]]$formula, data = appr_r, family = binomial)
exgen_coupe <-
  hecmulti::select_pcoupe(
    modele = exgen_modele,
    c00 = 0,
    c01 = 0,
    c10 = -10,
    c11 = 57
  )
exgen_pred <-
  predict(exgen_modele, newdata = valid_r, type = "response") >
    exgen_coupe$optim
exgen_perfo <-
  -10 * sum(exgen_pred) + sum(valid_ymontant[exgen_pred], na.rm = TRUE)

## Calcul avec LASSO
# On doit créer manuellement la matrice du modèle
# comme on a une pénalité, on peut ajuster le modèle
# avec tous les niveaux sans problème de surajustement
# Cela permet d'avoir un modèle invariant au choix de la
# catégorie de référence
formule <-
  formula(
    ~ 0 + # retirer l'ordonnée à l'origine
      (x1 + x2 + x3 + x4 + x5 + x6 + x7 + x8 + x9 + x10)^2 +
      I(x2^2) +
      I(x6^2) +
      I(x7^2) +
      I(x8^2) +
      I(x9^2) +
      I(x10^2)
  )

xmat_train_log <- Matrix::sparse.model.matrix(
  formule,
  contrasts.arg = lapply(
    dbm[, sapply(data.frame(dbm), is.factor)],
    contrasts,
    contrasts = FALSE
  ),
  data = dbm[dbm$test == 0, ]
)
dim(xmat_train_log)
xmat_train_lm <- xmat_train_log[!is.na(dbm$ymontant[1:1000]), ]
dim(xmat_train_lm)
# On a 162 variables explicatives, plusieurs collinéaires
y_train_lm <- with(dbm, na.omit(ymontant[test == 0]))
y_train_log <- with(dbm, yachat[test == 0])


xmat_test <- Matrix::sparse.model.matrix(
  formule,
  contrasts.arg = lapply(
    dbm[, sapply(data.frame(dbm), is.factor)],
    contrasts,
    contrasts = FALSE
  ),
  data = dbm[dbm$test == 1, ]
)
# Créer une grille de pénalités
lambda_seq <- seq(from = 0.01, to = 5, by = 0.01)
cv_lasso_lm <- glmnet::cv.glmnet(
  # Attention: la fonction `glmnet` prend une matrice de modèle
  # et un vecteur de réponses
  x = xmat_train_lm,
  y = y_train_lm,
  alpha = 1, # garder cette valeur fixe à un pour le lasso
  lambda = lambda_seq
)
# Pénalité qui minimise l'EQM de validation croisée
lambopt_lm <- cv_lasso_lm$lambda.min #ou cv_output$lambda.1se
lasso_lm <-
  glmnet::glmnet(
    x = xmat_train_lm,
    y = y_train_lm,
    alpha = 1,
    lambda = lambopt_lm
  )

pred_ymontant_lasso <- predict(
  lasso_lm, # modèle duquel prédire
  s = lambopt_lm, # valeur de la pénalité optimale
  newx = xmat_test
)
# Validation croisée pour trouver le critère
cvfit_log <- glmnet::cv.glmnet(
  x = xmat_train_log,
  y = y_train_log,
  family = "binomial"
)
lambda_opt_log <- cvfit_log$lambda.min
# Le critère par défaut est la déviance (-2ll)
# Ajuster modèle avec pénalisation
lasso_log <- glmnet::glmnet(
  x = xmat_train_log,
  y = y_train_log,
  family = "binomial",
  lambda = lambda_opt_log
)
# Prédire sur l'échantillon test (probabilités)
probs_lasso <- predict(
  lasso_log,
  newx = xmat_test,
  s = lambda_opt_log,
  type = "resp"
)
# Trouver les individus avec un profit moyen supérieur à 10$
decision <- probs_lasso * pred_ymontant_lasso > 10
# Envoyer échantillon si profit > 10
# Calcul du profit (revenus moins coûts)
lasso_perfo <- sum(dbm$ymontant[dbm$test == 1] * decision, na.rm = TRUE) -
  10 * sum(decision)
print(lasso_perfo)

classif <- rbind(
  c(table(base_pred, valid$yachat)),
  c(table(complet_pred, valid$yachat)),
  c(table(seqAIC_pred, valid$yachat)),
  c(table(seqBIC_pred, valid$yachat)),
  c(table(exgen_pred, valid$yachat))
)
colnames(classif) <- c("VN", "FN", "FP", "VP")
sensibilite <- c(1, classif[, "VP"] / (classif[, "VP"] + classif[, "FN"]))
tauxbonneclassif <- c(
  0.232,
  (classif[, "VP"] + classif[, "VN"]) / rowSums(classif)
)

datf <- data.frame(
  modele = paste0("(", letters[1:6], ")"),
  ncoef = c(
    NA,
    length(coef(base)),
    length(coef(complet)),
    length(coef(seqAIC)),
    length(coef(seqBIC)),
    length(coef(exgen_modele))
  ) -
    1L, # retirer l'ordonnée à l'origine
  pcoupe = c(
    NA,
    base_coupe$optim,
    complet_coupe$optim,
    seqAIC_coupe$optim,
    seqBIC_coupe$optim,
    exgen_coupe$optim
  ),
  classif = tauxbonneclassif,
  sensibilite = sensibilite,
  gain = c(
    601212,
    base_perfo,
    complet_perfo,
    seqAIC_perfo,
    seqBIC_perfo,
    exgen_perfo
  )
)
# Imprimer le tableau
knitr::kable(
  datf,
  col.names = c(
    "modèle",
    "no. variables",
    "pt. coupure",
    "sensibilité",
    "taux bonne classif.",
    "profit"
  ),
  row.names = FALSE,
  booktabs = TRUE,
  longtable = FALSE,
  align = paste0(c("l", rep("r", 5)), collapse = ""),
  round = c(0, 0, 2, 2, 3),
  escape = FALSE
)
