# ========================================================================
# TP g-methods - Estimation par pondération
# ========================================================================
#
# Énoncé et explications : page « Estimation par pondération » du TP en ligne
# https://eusebe.github.io/gmethods/partie2.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# Les données (data.RData) sont dans le dossier de travail.
# La correction est dans correction/correction.R.
# ========================================================================

## Préparation (déjà faite dans la page web)
library(WeightIt)
load("data.RData")


# ------------------------------------------------------------------------
# Objectifs
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Estimation des poids
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Dénominateur
# ------------------------------------------------------------------------


# 1) A partir de la dataframe df, estimez trois modèles de régression
# logistique. Pour le premier, la variable à expliquer sera A0 et la variable
# explicative sera L0. Pour le deuxième, la variable à expliquer sera A1 et
# les variables explicatives seront A0 et L1. Pour le troisième, la variable
# à expliquer sera A2 et les variables explicatives seront A1 et L2. Stockez
# les résultats dans des objets nommés fitA0_den, fitA1_den et fitA2_den,
# respectivement.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS : Comment faire à partir de la dataframe au format long ldf
# ------------------------------------------------------------------------


# 2) A partir de ces 3 modèles et à l'aide de la fonction predict, estimez
# les probabilités d'être exposé à chaque visite. Vous stockerez ces
# estimations dans la dataframe df, dans des colonnes nommées predA0_den,
# predA1_den et predA2_den, respectivement.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS : Comment faire à partir de la dataframe au format long ldf
# ------------------------------------------------------------------------


# 3) Estimez les probabilités de l'exposition effectivement observée à chaque
# temps. Si un individu est effectivement exposé à la première visite, cette
# probabilité est directement celle contenue dans la colonne predA0_den. Si
# cet individu est non exposé, cette probabilité est 1-predA0_den. Vous
# stockerez ces estimations dans la dataframe df, dans des colonnes nommées
# p0_den, p1_den et p2_den, respectivement. Enfin, créez une colonne nommée
# den (pour "dénominateur") contenant, pour chaque individu, le produit de
# ces trois probabilités.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS : Comment faire à partir de la dataframe au format long ldf
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Numérateur
# ------------------------------------------------------------------------


# 1) A partir de la dataframe df, estimez trois modèles de régression
# logistique. Pour le premier, la variable à expliquer sera A0 et il n'y aura
# aucune variable explicative (juste un intercept). Pour le deuxième, la
# variable à expliquer sera A1 et la variable explicative sera A0. Pour le
# troisième, la variable à expliquer sera A2 et la variable explicative sera
# A1. Stockez les résultats dans des objets nommés fitA0_num, fitA1_num et
# fitA2_num, respectivement.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS : Comment faire à partir de la dataframe au format long ldf
# ------------------------------------------------------------------------


# 2) A partir de ces 3 modèles et à l'aide de la fonction predict, estimez
# les probabilités d'être exposé à chaque visite. Vous stockerez ces
# estimations dans la dataframe df, dans des colonnes nommées predA0_num,
# predA1_num et predA2_num, respectivement.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS : Comment faire à partir de la dataframe au format long ldf
# ------------------------------------------------------------------------


# 3) Estimez les probabilités de l'exposition effectivement observée à chaque
# temps. Si un individu est effectivement exposé à la première visite, cette
# probabilité est directement celle contenue dans la colonne predA0_num. Si
# cet individu est non exposé, cette probabilité est 1-predA0_num. Vous
# stockerez ces estimations dans la dataframe df, dans des colonnes nommées
# p0_num, p1_num et p2_num, respectivement. Enfin, créez une colonne nommée
# num (pour "numérateur") contenant, pour chaque individu, le produit de ces
# trois probabilités.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS : Comment faire à partir de la dataframe au format long ldf
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Calcul des poids
# ------------------------------------------------------------------------

# A partir de la dataframe df, estimez le rapport entre la colonne num et la
# colonne den, et stockez le résultat dans une colonne nommée sw (pour
# "stabilized weights"). Créez également une colonne nommée w et contenant
# les poids non stabilisés.
## A vous de jouer !


# ------------------------------------------------------------------------
# Distribution des poids
# ------------------------------------------------------------------------

# Décrivez la distribution des poids non stabilisés w et des poids stabilisés
# sw (fonction summary).
## A vous de jouer !

# 1. Que valent, approximativement, la moyenne des poids non stabilisés et
# celle des poids stabilisés ? Comment l'expliquer ?
#
# Votre réponse :
#


# ------------------------------------------------------------------------
# Estimation pondérée du MSM
# ------------------------------------------------------------------------

# A partir de la dataframe df, estimez les paramètres du modèle marginal
# structural visé à l'aide d'une régression linéaire pondérée. Vous
# utiliserez alternativement la pondération stockée dans la colonne w et
# celle stockée dans la colonne sw.
## A vous de jouer !


# ------------------------------------------------------------------------
# Analyse avec les poids non stabilisés
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Analyse avec les poids stabilisés
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) -- Pondération avec le package WeightIt
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous, et comparez les poids et les estimations
# obtenus à ceux de cette partie (il faut avoir créé auparavant les colonnes
# w et sw de df).
library(WeightIt)
## Modèles du dénominateur
den.list <- list(A0 ~ L0,
                 A1 ~ A0 + L1,
                 A2 ~ A1 + L2)

## Poids non stabilisés (stabilize = FALSE par défaut)
W <- weightitMSM(den.list, data = df, method = "glm")
max(abs(W$weights - df$w))  # écart avec les poids w calculés à la main

## Poids stabilisés : modèles du numérateur identiques à ceux de cette partie
## (A0 ~ 1, A1 ~ A0, A2 ~ A1)
Ws <- weightitMSM(den.list, data = df, method = "glm",
                  stabilize = list(~ 1, ~ A0, ~ A1))
max(abs(Ws$weights - df$sw))  # écart avec les poids sw calculés à la main

## MSM pondéré par les poids stabilisés, avec écarts-types robustes
fit <- glm_weightit(Y ~ A0 + A1 + A2, data = df, weightit = Ws)
summary(fit)

