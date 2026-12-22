# ========================================================================
# TP émulation d'essai cible - Comparaison de la stratégie 'traitement à au moins une visite' versus la stratégie 'traitement à aucune visite'
# ========================================================================
#
# Énoncé et explications : page « Comparaison de la stratégie 'traitement à au moins une visite' versus la stratégie 'traitement à aucune visite' » du TP en ligne
# https://eusebe.github.io/emulation/partie3.html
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
library(splines)
library(survival)
df <- read.csv("df.csv")
df$A0 <- ave(df$A, df$id, FUN=function(x) x[1])
df$L0 <- ave(df$L, df$id, FUN=function(x) x[1])

km.unwt <- survfit(Surv(T.start, T.stop,D) ~ A0, data = df)
mod.treat <- glm(A0 ~ X + L0, data = df[df$T.start == 0, ], family = "binomial")
df$ps <- predict(mod.treat, newdata = df, type = "response")
df$iptw <- (df$A0 == 1)/df$ps + (df$A0 == 0)/(1 - df$ps)
km.iptw <- survfit(Surv(T.start, T.stop,D) ~ A0, data = df, weights = iptw)

df.1 <- df[df$A0 == 1, ]
df.0 <- df[df$A0 == 0, ]
df.1$cumsumA <- ave(df.1$A == 1, df.1$id, FUN = cumsum)
df.1$switchA <- ifelse(df.1$cumsumA == df.1$T.start+1, 0, 1)
df.1$switchA <- ave(df.1$switchA, df.1$id, FUN = cumsum)
df.1<-df.1[df.1$switchA<=1, ]

df.0$cumsumA <- ave(df.0$A == 0, df.0$id, FUN = cumsum)
df.0$switchA <- ifelse(df.0$cumsumA == df.0$T.start+1, 0, 1)
df.0$switchA <- ave(df.0$switchA, df.0$id, FUN = cumsum)
df.0<-df.0[df.0$switchA<=1, ]

wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", data = df.1)
df.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", newdata = df.1)
df.1 <- df.1[df.1$switchA == 0, ]
df.1$wt <- 1/df.1$wt.denom
df.1$wt <- ave(df.1$wt, df.1$id, FUN = cumprod)

wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", data = df.0)
df.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", newdata = df.0)
df.0 <- df.0[df.0$switchA == 0, ]
df.0$wt <- 1/df.0$wt.denom
df.0$wt <- ave(df.0$wt, df.0$id, FUN = cumprod)

dfpp <- rbind(df.1, df.0)
km.dfpp <- survfit(Surv(T.start, T.stop, D) ~ A0, data = dfpp, weights = wt)
dfpp$comb.wt <- dfpp$iptw*dfpp$wt
km.dfpp2 <- survfit(Surv(T.start, T.stop, D) ~ A0, data = dfpp, weights = comb.wt)

clone.1 <- df
clone.1$Atheo <- 1
clone.0 <- df
clone.0$Atheo <- 0

clone.1$cumsumA <- ave(clone.1$A == 1, clone.1$id, FUN = cumsum)
clone.1$switchA <- ifelse(clone.1$cumsumA == clone.1$T.start+1, 0, 1)
clone.1$switchA <- ave(clone.1$switchA, clone.1$id, FUN = cumsum)
clone.1<-clone.1[clone.1$switchA<=1, ]

clone.0$cumsumA <- ave(clone.0$A == 0, clone.0$id, FUN = cumsum)
clone.0$switchA <- ifelse(clone.0$cumsumA == clone.0$T.start+1, 0, 1)
clone.0$switchA <- ave(clone.0$switchA, clone.0$id, FUN = cumsum)
clone.0<-clone.0[clone.0$switchA<=1, ]

wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", data = clone.1)
clone.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", newdata = clone.1)
clone.1 <- clone.1[clone.1$switchA == 0, ]
clone.1$wt <- 1/clone.1$wt.denom
clone.1$wt <- ave(clone.1$wt, clone.1$id, FUN = cumprod)

wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", data = clone.0)
clone.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", newdata = clone.0)
clone.0 <- clone.0[clone.0$switchA == 0, ]
clone.0$wt <- 1/clone.0$wt.denom
clone.0$wt <- ave(clone.0$wt, clone.0$id, FUN = cumprod)

clonepp <- rbind(clone.1, clone.0)
km.clonepp <- survfit(Surv(T.start, T.stop, D) ~ Atheo, data = clonepp, weights = wt)


# ------------------------------------------------------------------------
# Objectif
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Application de l'approche clonage-censure-pondération
# ------------------------------------------------------------------------


# 1) Créez une copie des données contenues dans df. Nommez cette copie
# clone.2 (pour la stratégie a_0 = 1 \cup a_1 = 1 \cup a_2 = 1). Créez une
# nouvelle variable nommée Atheo représentant la stratégie théoriquement
# suivie par chaque clone, et donnez-lui la valeur 2 (c'est-à-dire une valeur
# différente de celles de clone.0 et clone.1 ; pour mémoire, Atheo = 0 dans
# clone.0, et Atheo = 1 dans clone.1). Cette nouvelle variable ne sera
# utilisée que dans la dernière étape de l'analyse.
## A vous de jouer !


# 2) Dans la dataframe clone.2, créez une nouvelle variable indiquant si une
# personne a dévié de la stratégie a_0 = 1 \cup a_1 = 1 \cup a_2 = 1. Notez
# qu'aucun clone ne dévie de cette stratégie immédiatement : si un clone ne
# reçoit pas de traitement à la première visite, il a toujours la possibilité
# d'en recevoir à l'une des visites suivantes (notion de période de grâce).
# Conservez toutes les lignes de données jusqu'à et y compris la ligne où le
# clone a dévié pour la première fois de la stratégie a_0 = 1 \cup a_1 = 1
# \cup a_2 = 1, et supprimez les lignes après celle où le clone a dévié pour
# la première fois. Nommez cette nouvelle variable switchA.
# NB : Plus tard, nous supprimerons la ligne de déviation, mais nous devons
# la conserver pour l'instant afin d'estimer les poids de censure
# artificielle.
## A vous de jouer !


# 3) À partir de la dataframe clone.2, ajustez un modèle de régression
# logistique avec switchA comme variable à expliquer et les variables X et L
# de la même ligne comme variables explicatives. Comme la déviation ne peut
# survenir qu'à la troisième visite, ce modèle ne doit être ajusté qu'avec
# les lignes de cette visite (T.start == 2) : aux visites précédentes, la
# probabilité de ne pas dévier vaut 1. En déduire l'estimation de la
# probabilité de NE PAS dévier. Notez que ce modèle est, comme précédemment,
# estimé à partir des clones de l'ensemble des individus de la base de
# données originale.
# NB : Si vous incluez la visite comme variable catégorielle avec toutes les
# lignes, comme dans la partie 2, R signale que l'algorithme n'a pas
# convergé : aucune déviation n'est observée aux deux premières visites, et
# le coefficient correspondant tend vers -\infty (les probabilités prédites
# sont alors quasiment les mêmes).
## A vous de jouer !


# 4) Supprimez les lignes où switchA = 1 (nous en avons maintenant terminé
# avec cette variable).
## A vous de jouer !


# 5) Utilisez les prédictions de l'étape 3) pour obtenir les poids de censure
# artificielle (nommez la nouvelle variable wt). Le poids dans une ligne
# donnée est l'inverse de la probabilité qu'une personne soit restée non
# censurée jusqu'à cette ligne (c'est-à-dire qu'elle n'ait pas dévié de la
# stratégie de traitement d'intérêt) : $W(t) = \prod_{k=0}^{t}
# \frac{1}{P(switchA_k = 0 | X, L_k)}, \quad t = 0, 1, 2$
## A vous de jouer !


# 6) Empilez les dataframes clone.0, clone.1 et clone.2 avec rbind(). Nommez
# la nouvelle dataframe cloneall.
## A vous de jouer !


# 7) Effectuez une analyse de Kaplan-Meier pondérée sur la variable wt, en
# fonction de la stratégie de traitement suivie par chaque clone (Atheo), à
# partir de la dataframe cloneall. Tracez les courbes de survie estimées.
# Obtenez les probabilités de survie estimées au temps 3, ainsi que la
# différence de survie.
## A vous de jouer !


# ------------------------------------------------------------------------
# Conclusion
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous)
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# BONUS (facultatif, à lire chez vous)
# ------------------------------------------------------------------------

