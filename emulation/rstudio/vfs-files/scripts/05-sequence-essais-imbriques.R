# ========================================================================
# TP émulation d'essai cible - Séquence d'essais imbriqués : initier le traitement versus ne pas (encore) l'initier
# ========================================================================
#
# Énoncé et explications : page « Séquence d'essais imbriqués : initier le traitement versus ne pas (encore) l'initier » du TP en ligne
# https://eusebe.github.io/emulation/partie4.html
#
# Exécutez le code avec Ctrl+Entrée (Cmd+Entrée sur Mac).
# Attention, contrairement à Rstudio : si une commande est écrite sur
# plusieurs lignes, Ctrl+Entrée sur sa première ligne renvoie une erreur
# (commande incomplète). Sélectionnez d'abord toute la commande (ou tout
# le bloc) à la souris, puis faites Ctrl+Entrée (Cmd+Entrée sur Mac).
# Vos modifications sont gardées dans votre navigateur.
# Les données (df.csv) sont dans le dossier de travail.
# La correction est dans correction/correction.R.
# ========================================================================

## Préparation (déjà faite dans la page web)
library(dplyr)
library(survival)
df <- read.csv("df.csv")
df$A0 <- ave(df$A, df$id, FUN = function(x) x[1])
df$L0 <- ave(df$L, df$id, FUN = function(x) x[1])
mod.treat <- glm(A0 ~ X + L0, data = df[df$T.start == 0, ], family = "binomial")
df$ps <- predict(mod.treat, newdata = df, type = "response")
df$iptw <- (df$A0 == 1)/df$ps + (df$A0 == 0)/(1 - df$ps)
km.iptw <- survfit(Surv(T.start, T.stop, D) ~ A0, data = df, weights = iptw)
df <- df[, c("id", "visit", "T.start", "T.stop", "D", "X", "L", "A")]


# ------------------------------------------------------------------------
# Objectif
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Création des essais séquentiels émulés
# ------------------------------------------------------------------------


# 1) Créez une dataframe nommée dft0, copie de la dataframe df. Conservez
# toutes les colonnes, et ajoutez les colonnes trial (numéro de l'essai,
# valeur 0), A0 (exposition à la première visite, c'est-à-dire au démarrage
# de l'essai 0) et L0 (valeur de L à la première visite).
## A vous de jouer !


# 2) Créez une dataframe nommée dft1, ne comportant que les individus non
# exposés au traitement à la première visite. Pour chaque individu, supprimez
# la ligne correspondant à la première visite (visit == 0) : les individus
# qui ne sont plus suivis à la deuxième visite disparaissent ainsi de cet
# essai. La dataframe devra comporter les mêmes colonnes que dft0 (avec trial
# à la valeur 1). Les colonnes A0 et L0 contiendront cette fois-ci les
# valeurs de A et L à la deuxième visite (visit == 1), et les colonnes
# T.start et T.stop devront indiquer l'écoulement du temps depuis la deuxième
# visite.
## A vous de jouer !


# 3) Créez de la même manière une dataframe nommée dft2, ne comportant que
# les individus non exposés au traitement aux deux premières visites
# (c'est-à-dire non exposés au début de l'essai 1), sans les lignes des deux
# premières visites, avec trial à la valeur 2, et le temps mesuré depuis la
# troisième visite.
## A vous de jouer !


# 4) Utilisez la fonction rbind() pour créer une dataframe nommée dfpool
# empilant les dataframes dft0, dft1 et dft2. Affichez les lignes des
# individus 19, 2 et 4, et vérifiez qu'elles correspondent à la figure
# ci-dessus.
## A vous de jouer !


# 5) Combien d'individus sont inclus dans chaque essai, et combien d'entre
# eux initient le traitement au début de l'essai ? Combien d'individus
# distincts, et combien d'initiateurs du traitement, contribuent à l'ensemble
# des essais ? Comparez avec l'essai unique de la partie 1.
# NB : utilisez une seule ligne par individu et par essai, par exemple la
# ligne de début d'essai (T.start == 0).
## A vous de jouer !


# ------------------------------------------------------------------------
# Analyse en analogue ITT
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Modèle de Cox sur les essais empilés
# ------------------------------------------------------------------------


# 6) Estimez le modèle de Cox défini ci-dessus à l'aide de la fonction
# coxph() et de la dataframe dfpool, avec une variance robuste. Vous
# stockerez le résultat dans un objet appelé mod.
## A vous de jouer !
mod <- coxph(...)


# ------------------------------------------------------------------------
# Courbes de survie marginales
# ------------------------------------------------------------------------


# 7) Estimez les courbes de survie marginales "si tous les individus avaient
# initié le traitement" et "si aucun individu n'avait initié le traitement",
# dans la population de l'essai 0, pour des temps allant de 0 à 3 ans par pas
# de 0.01. Tracez les deux courbes. Obtenez les probabilités de survie à 3
# ans, ainsi que la différence de survie.
# Aide : la fonction basehaz(mod, centered = FALSE) renvoie le risque de base
# cumulé de chaque strate (colonnes hazard, time et strata), et stepfun()
# permet d'en faire une fonction du temps. Les coefficients du modèle sont
# obtenus avec coef(mod).
## A vous de jouer !

## A vous de jouer !


# ------------------------------------------------------------------------
# Comparaison avec l'essai unique de la partie 1
# ------------------------------------------------------------------------


# 8) Estimez le même modèle de Cox à partir des seules données de l'essai 0
# (objet mod0). Comparez l'estimation et l'erreur-type du coefficient de A0
# avec celles du modèle mod. Puis comparez les probabilités de survie à 3 ans
# obtenues par standardisation à partir de mod0 à celles obtenues dans la
# partie 1 (km.iptw).
## A vous de jouer !


# ------------------------------------------------------------------------
# Analyse en analogue PP
# ------------------------------------------------------------------------


# 9) Dans la dataframe dfpool, créez une variable switchA indiquant, pour
# chaque individu et chaque essai, si l'individu a dévié de la stratégie
# initiée au début de l'essai (traitement différent de A0). Conservez les
# lignes jusqu'à et y compris la première déviation, et stockez le résultat
# dans une nouvelle dataframe nommée dfpoolpp.
## A vous de jouer !


# 10) Ajustez un modèle de régression logistique poolée sur l'ensemble des
# essais (comme dans l'exemple de l'ECMO), avec switchA comme variable à
# expliquer, et comme variables explicatives la visite (T.start, en
# catégoriel), le numéro de l'essai (en catégoriel), X et L de la même ligne,
# et leurs interactions avec A0 (les déviations n'ont pas les mêmes
# déterminants chez les initiateurs et les non-initiateurs). Comme la
# déviation est impossible au début d'un essai (T.start == 0), ajustez ce
# modèle avec les seules lignes où T.start > 0, et fixez la probabilité de ne
# pas dévier à 1 au début de chaque essai. Stockez la probabilité de NE PAS
# dévier dans une variable wt.denom.
## A vous de jouer !

# NB : dans l'essai 2, aucune déviation n'est possible (il n'y a pas de
# visite ultérieure où la stratégie pourrait être modifiée).

# 11) Supprimez les lignes où switchA == 1, puis calculez les poids de
# censure artificielle wt (produit cumulé de 1/wt.denom, par individu et par
# essai).
## A vous de jouer !


# 12) Estimez le modèle de Cox stratifié sur l'essai, pondéré par wt, avec
# une variance robuste (objet modw). Puis estimez par standardisation les
# courbes de survie marginales dans la population de l'essai 0, comme à la
# question 7). Tracez-les avec celles de l'analyse en analogue ITT, et
# obtenez les probabilités de survie à 3 ans ainsi que la différence de
# survie.
## A vous de jouer !

## A vous de jouer !


# ------------------------------------------------------------------------
# Synthèse
# ------------------------------------------------------------------------


# 13) Rassemblez dans un tableau les principaux résultats : pour l'essai
# unique de la partie 1 (pondération IPTW), pour l'essai 0 seul analysé par
# modèle de Cox et standardisation, et pour la séquence d'essais en analogue
# ITT et en analogue PP. Indiquez le nombre d'inclusions, le nombre
# d'initiateurs du traitement, le hazard ratio conditionnel (avec son
# intervalle de confiance à 95 %), et les probabilités de survie à 3 ans.
## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) : intervalles de confiance par bootstrap
# ------------------------------------------------------------------------

## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS (facultatif, à lire chez vous) : pondération plutôt que standardisation
# ------------------------------------------------------------------------

## A vous de jouer !

