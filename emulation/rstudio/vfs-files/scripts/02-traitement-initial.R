# ========================================================================
# TP émulation d'essai cible - Impact du traitement initial
# ========================================================================
#
# Énoncé et explications : page « Impact du traitement initial » du TP en ligne
# https://eusebe.github.io/emulation/partie1.html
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


# ------------------------------------------------------------------------
# Objectif
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Création des variables A_0 et L_0
# ------------------------------------------------------------------------

# Créez deux nouvelles variables nommées A0 et L0 contenant les valeurs
# initiales des variables A et L pour chaque individu.
## A vous de jouer !


# ------------------------------------------------------------------------
# Analyse non ajustée
# ------------------------------------------------------------------------

# Effectuez une analyse de Kaplan-Meier non pondérée (c'est-à-dire non
# ajustée) selon le traitement initial, A_0, et tracez les courbes de survie
# estimées (c'est-à-dire S(t | a_0=1) = P(T > t | a_0=1) et S(t | a_0=0) =
# P(T > t | a_0=0)). Obtenez les probabilités de survie estimées au temps 3,
# ainsi que la différence de survie.
# NB : Vous devez tenir compte du format long des données en utilisant
# Surv(T.start, T.stop, D) avec survfit.
## A vous de jouer !

## A vous de jouer !


# ------------------------------------------------------------------------
# Analyse pondérée
# ------------------------------------------------------------------------


# 1) À l'aide d'un modèle logistique, estimez les poids de la forme : $iptw =
# \frac{A_0}{P(A_0=1|X,L_0)}+\frac{1-A_0}{P(A_0=0|X,L_0)}$
# Appelez iptw la variable contenant les poids de chaque individu.
# NB : ce modèle ne doit utiliser que les données de la première visite de
# chaque individu.
## A vous de jouer !

## A vous de jouer !


# 2) Effectuez une analyse de Kaplan-Meier pondérée selon le traitement
# initial, A_0, et tracez les courbes de survie estimées. Obtenez les
# probabilités de survie estimées au temps 3, ainsi que la différence de
# survie.
## A vous de jouer !

## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous)
# ------------------------------------------------------------------------


# 1) Générez une colonne indiquant la survenue d'une censure non
# administrative (c'est-à-dire ici d'une censure avant que la colonne T.stop
# atteigne la valeur 3).
df$censored <- ave(df$D, df$id, FUN = function(x) {
  ifelse(cumsum(x) == rep(0, length(x)), c(rep(0, length(x)-1), 1), rep(0, length(x)))
})
df$censored <-ifelse(df$T.stop == 3 & df$D == 0, 0, df$censored)
head(df)


# 2) Estimez un modèle logistique en utilisant la variable de censure non
# administrative comme variable à expliquer, et les variables A, X et L comme
# variables explicatives. Incluez la visite (T.start) comme une variable
# catégorielle dans le modèle.
cwfit <- glm(censored ~ as.factor(T.start) + A + X + L, family = "binomial", data = df)

## NB : Dans la littérature, ce modèle de régression logistique estimée 
## à partir d'une base de données au format 'long' et incluant le temps 
## de visite comme une covariable s'appelle une régression logistique poolée


# 3) À partir de ce modèle, estimez les poids de la forme : $ipcw(t) =
# \prod_{k=0}^{t} \frac{1}{P(C_k=0 \mid C_{k-1} = 0, A_k, X, L_k)} où C_k
# indique la survenue d'une censure (non administrative) au cours de
# l'intervalle débutant à la visite k$.
## Prédiction des probabilité de censure à chaque temps
cprob <- predict(cwfit, newdata = df, type = "response")
## Estimation des poids 
df$ipcw <- 1/(1-cprob)
df$ipcw <- ave(df$ipcw, df$id, FUN = cumprod)


# 4) Générez un poids "combiné", en multipliant le poids IPTW par le poids
# IPCW, puis effectuez une analyse de Kaplan-Meier pondérée en fonction du
# traitement initial (A_0).
## Poids combiné
df$comb.wt <- df$ipcw*df$iptw

## Analyse de Kaplan-Meier
km.wt <- survfit(Surv(T.start, T.stop, D) ~ A0, data = df, weights = comb.wt)
plot(km.wt, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, main = "Analyse pondérée IPTW x IPCW")
legend(x = "bottomleft", c("a0=0", "a0=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.wt, times = 3)
## Différence de survie
diff(summary(km.wt, times = 3)$surv)


# ------------------------------------------------------------------------
# BONUS 2 (facultatif, à faire chez vous)
# ------------------------------------------------------------------------

df.split <- survSplit(Surv(T.start, T.stop,D) ~ ., data = df, cut = seq(0, 3, 0.1))
df.split$censored <- ave(df.split$D, df.split$id, FUN = function(x){
  ifelse(cumsum(x)==rep(0, length(x)), c(rep(0, length(x)-1), 1), rep(0, length(x)))
})
df.split$censored <- ifelse(df.split$T.stop == 3 & df.split$D == 0, 0, df.split$censored)
head(df.split)

library(splines) ## pour la fonction 'ns()'
cwfit2 <- glm(censored ~ ns(T.start, df = 4) + A + X + L, family = "binomial", 
              data = df.split)
cprob2 <- predict(cwfit2, newdata = df.split, type = "response")

df.split$ipcw <- 1/(1-cprob2)
df.split$ipcw <- ave(df.split$ipcw, df.split$id, FUN = cumprod)

df.split$comb.wt <- df.split$ipcw*df.split$iptw

km.wt2 <- survfit(Surv(T.start,T.stop,D) ~ A0, data = df.split, weights = comb.wt)
plot(km.wt2, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse pondérée IPTW x IPCW")
legend(x = "bottomleft", c("a0=0", "a0=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.wt2, times = 3)
## Différence de survie
diff(summary(km.wt2, times = 3)$surv)

