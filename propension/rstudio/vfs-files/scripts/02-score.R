# ========================================================================
# TP score de propension - Estimation du score de propension
# ========================================================================
#
# Énoncé et explications : page « Estimation du score de propension » du TP en ligne
# https://eusebe.github.io/propension/score.html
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
library(cobalt)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL


# ------------------------------------------------------------------------
# Objectif
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Modèle de propension
# ------------------------------------------------------------------------

# Estimez le modèle de propension, avec la greffe (trt) comme variable à
# expliquer, et l'âge, le sexe, le tabac, l'alcool et la bilirubine comme
# variables explicatives. Stockez ce modèle dans un objet mod.trt.
## À vous :




# ------------------------------------------------------------------------
# Score de propension
# ------------------------------------------------------------------------

# Lancez, sans la modifier, la commande predict(mod.trt)[1:5] dans le bloc de
# code interactif ci-dessous.
## Ne fonctionne que si vous avez créé mod.trt plus haut
predict(mod.trt)[1:5]

# Lisez l'aide de la fonction ?predict.glm, en particulier les explications
# sur l'argument type. Relancez la commande predict(mod.trt, type = ...) en
# remplaçant ... par l'option produisant le score de propension estimé.
# Stockez le résultat dans une nouvelle colonne score de la dataframe df.
## À vous :




# ------------------------------------------------------------------------
# Distribution du score de propension
# ------------------------------------------------------------------------

library(cobalt)
bal.plot(x = df, var.name = "score", treat = df$trt.f, type = "density")
bal.plot(x = df, var.name = "score", treat = df$trt.f, type = "histogram", mirror = TRUE)

# Que pensez-vous de ces distributions ? Que pouvez-vous en conclure sur
# l'hypothèse de positivité ?
