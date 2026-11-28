# ========================================================================
# TP standardisation - Standardisation : effet de la greffe sur le décès à 1 an
# ========================================================================
#
# Énoncé et explications : page « Standardisation : effet de la greffe sur le décès à 1 an » du TP en ligne
# https://eusebe.github.io/standardisation/standardisation.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# Les données (df.RData) sont dans le dossier de travail.
# La correction est dans correction/correction.R.
# ========================================================================

## Préparation (déjà faite dans la page web)
library(marginaleffects)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL


# ------------------------------------------------------------------------
# Objectif
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Un modèle de régression ajusté
# ------------------------------------------------------------------------

# Estimez un modèle de régression logistique du décès à 1 an (deces1an), avec
# en variables explicatives le traitement (trt), l'âge (age), le sexe
# (sexe.f), le tabac (tabac.f), l'alcool (alcool.f) et la bilirubine
# (logbili). Stockez ce modèle dans un objet mod.adj, puis affichez l'odds
# ratio associé au traitement.
## À vous :




# ------------------------------------------------------------------------
# Estimation de l'ATE par standardisation
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Étape 1 : un modèle par groupe de traitement
# ------------------------------------------------------------------------

# Estimez deux modèles de régression logistique du décès à 1 an, ajustés sur
# les cinq variables précédentes (sans le traitement) : l'un chez les
# individus traités (trt == 1), stocké dans mod1, l'autre chez les individus
# non traités (trt == 0), stocké dans mod0. Vous pouvez utiliser l'option
# data = subset(df, trt == 1).
## À vous :




# ------------------------------------------------------------------------
# Étape 2 : prédire les devenirs potentiels de chaque individu
# ------------------------------------------------------------------------

# Pour chaque individu de df (traité ou non), prédisez sa probabilité de
# décès à 1 an s'il était traité (à partir de mod1) et s'il n'était pas
# traité (à partir de mod0). Utilisez la fonction predict(..., newdata = df,
# type = "response"). Stockez ces prédictions dans y1 et y0, puis
# affichez-les pour les 6 premiers individus, à côté de leur traitement et de
# leur devenir observés.
## À vous :




# ------------------------------------------------------------------------
# Étape 3 : moyenner les prédictions
# ------------------------------------------------------------------------

# Calculez la moyenne de y1 et la moyenne de y0 : ce sont les estimations de
# Pr(Y^1 = 1) et Pr(Y^0 = 1). Stockez-les dans p1 et p0.
## À vous :




# ------------------------------------------------------------------------
# Étape 4 : estimer la mesure d'association
# ------------------------------------------------------------------------

# Estimez la différence de risques (DR), le risque relatif (RR) et l'odds
# ratio (OR) marginaux.
## À vous :



# Comparez la différence de risques standardisée à la différence de risques
# brute obtenue dans la partie précédente. Comparez aussi l'odds ratio
# marginal à l'odds ratio conditionnel du modèle mod.adj.

# ------------------------------------------------------------------------
# Estimation de l'ATT
# ------------------------------------------------------------------------

# Estimez la différence de risques marginale chez les traités (ATT), en
# moyennant y1 et y0 uniquement chez les individus traités (df$trt == 1).
## À vous :




# ------------------------------------------------------------------------
# Avec le package marginaleffects
# ------------------------------------------------------------------------

library(marginaleffects)
mod.int <- glm(deces1an ~ trt * (age + sexe.f + tabac.f + alcool.f + logbili),
               data = df, family = binomial)

## ATE (différence de risques)
avg_comparisons(mod.int, variables = "trt")

## ATT (différence de risques chez les traités)
avg_comparisons(mod.int, variables = "trt", newdata = subset(df, trt == 1))

## ATE sous la forme d'un log(RR)
avg_comparisons(mod.int, variables = "trt", comparison = "lnratioavg")

# Vérifiez que vous retrouvez les estimations obtenues "à la main". La
# différence de risques est-elle statistiquement significative ?
