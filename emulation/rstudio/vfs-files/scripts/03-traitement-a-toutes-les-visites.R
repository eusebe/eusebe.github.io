# ========================================================================
# TP émulation d'essai cible - Comparaison de la stratégie 'traitement à toutes les visites' versus la stratégie 'traitement à aucune visite'
# ========================================================================
#
# Énoncé et explications : page « Comparaison de la stratégie 'traitement à toutes les visites' versus la stratégie 'traitement à aucune visite' » du TP en ligne
# https://eusebe.github.io/emulation/partie2.html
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


# ------------------------------------------------------------------------
# Objectif
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Application de l'approche combinant IPCW et IPTW
# ------------------------------------------------------------------------


# 1) Sélectionnez les individus initiant le traitement A au temps zéro (df$A0
# == 1) d'une part, et ceux n'initiant pas le traitement A au temps zéro
# (df$A0 == 0) d'autre part. Stockez ces deux groupes d'individus dans des
# objets différents nommés df.1 et df.0, respectivement.
## A vous de jouer !


# 2) Dans la dataframe df.1, créez une nouvelle variable indiquant si une
# personne a dévié de la stratégie a_0 = a_1 = a_2 = 1. Conservez toutes les
# lignes de données jusqu'à et y compris la ligne où l'individu a dévié pour
# la première fois de la stratégie a_0 = a_1 = a_2 = 1, et supprimez les
# lignes après celle où l'individu a dévié pour la première fois. Nommez
# cette nouvelle variable switchA.
# NB : Plus tard, nous supprimerons la ligne de déviation, mais nous devons
# la conserver pour l'instant afin d'estimer les poids de censure
# artificielle.
## A vous de jouer !


# 3) Répétez toute l'étape précédente avec la dataframe df.0, en modifiant le
# code pour l'adapter à la stratégie a_0 = a_1 = a_2 = 0.
## A vous de jouer !


# 4) A partir de la dataframe df.1, ajustez un modèle de régression
# logistique avec switchA comme variable à expliquer et les variables X et L
# de la même ligne comme variables explicatives. Incluez la visite (T.start)
# comme une variable catégorielle. Ce modèle peut être ajusté en utilisant
# toutes les lignes de la dataframe même si certaines appartiennent au même
# individu (on appelle ce type de modèle "régression logistique poolée"). En
# déduire l'estimation de la probabilité de NE PAS dévier. Notez que ce
# modèle est estimé à partir des individus ayant initié le traitement à la
# première visite uniquement.
## A vous de jouer !


# 5) Supprimez les lignes où switchA = 1 (nous en avons maintenant terminé
# avec cette variable).
## A vous de jouer !


# 6) Utilisez les prédictions de l'étape 4) pour obtenir les poids de censure
# artificielle (nommez la nouvelle variable wt). Le poids dans une ligne
# donnée est l'inverse de la probabilité qu'une personne soit restée non
# censurée jusqu'à cette ligne (c'est-à-dire qu'elle n'ait pas changé de
# stratégie de traitement) : $W(t) = \prod_{k=0}^{t} \frac{1}{P(switchA_k = 0
# | X, L_k)}, \quad t = 0, 1, 2$
## A vous de jouer !


# 7) Répétez les étapes 4) à 6) avec la dataframe df.0, puis empilez les
# dataframes df.1 et df.0 avec la fonction rbind(). Nommez la nouvelle
# dataframe dfpp ('pp' pour 'per-protocol').
## A vous de jouer !


# 8) Effectuez une analyse de Kaplan-Meier pondérée sur la variable wt, en
# fonction du traitement initial, à partir de la dataframe dfpp. Tracez les
# courbes de survie estimées. Obtenez les probabilités de survie estimées au
# temps 3, ainsi que la différence de survie. Qu'en pensez-vous ? L'analyse
# nécessite-t-elle une étape supplémentaire ?
## A vous de jouer !


# 9) Générez un poids "combiné", en multipliant le poids IPTW estimé lors de
# la première partie du TP par le poids IPCW estimé dans cette partie du TP,
# et refaites l'analyse de survie.
## À vous :



## A vous de jouer !


# ------------------------------------------------------------------------
# Application de l'approche clonage-censure-pondération
# ------------------------------------------------------------------------


# 1) Créez deux copies des données contenues dans df, correspondant chacune à
# l'une des deux stratégies de traitement d'intérêt. Nommez ces copies
# clone.1 (pour la stratégie a_0 = a_1 = a_2 = 1) et clone.0 (pour la
# stratégie a_0 = a_1 = a_2 = 0). Dans chacune de ces deux dataframes, créez
# une nouvelle variable nommée Atheo représentant la stratégie théoriquement
# suivie par chaque clone (Atheo = 1 dans clone.1, et Atheo = 0 dans
# clone.0). Cette nouvelle variable ne sera utilisée que dans la dernière
# étape de l'analyse.
## A vous de jouer !


# 2) Dans la dataframe clone.1, créez une nouvelle variable indiquant si une
# personne a dévié de la stratégie a_0 = a_1 = a_2 = 1. Notez que certains
# clones dévient de cette stratégie immédiatement parce qu’ils ont A = 0 dans
# leur première ligne. Conservez toutes les lignes de données jusqu'à et y
# compris la ligne où le clone a dévié pour la première fois de la stratégie
# a_0 = a_1 = a_2 = 1, et supprimez les lignes après celle où le clone a
# dévié pour la première fois. Nommez cette nouvelle variable switchA.
# NB : Plus tard, nous supprimerons la ligne de déviation, mais nous devons
# la conserver pour l'instant afin d'estimer les poids de censure
# artificielle.
## A vous de jouer !


# 3) Répétez toute l'étape précédente avec la dataframe clone.0, en modifiant
# le code pour l'adapter à la stratégie a_0 = a_1 = a_2 = 0.
## A vous de jouer !


# 4) A partir de la dataframe clone.1, ajustez un modèle de régression
# logistique avec switchA comme variable à expliquer et les variables X et L
# de la même ligne comme variables explicatives. Incluez la visite (T.start)
# comme une variable catégorielle. Ce modèle peut être ajusté en utilisant
# toutes les lignes de la dataframe. En déduire l'estimation de la
# probabilité de NE PAS dévier. Notez que ce modèle est estimé à partir des
# clones de l'ensemble des individus de la base de données originale.
## A vous de jouer !


# 5) Supprimez les lignes où switchA = 1 (nous en avons maintenant terminé
# avec cette variable). Notez que les clones ayant dévié dès la première
# visite (A = 0 à la première ligne) sont ainsi exclus du reste de l'analyse
# (ils n'ont servi que pour l'estimation de wt).
## A vous de jouer !


# 6) Utilisez les prédictions de l'étape 4) pour obtenir les poids de censure
# artificielle (nommez la nouvelle variable wt). Le poids dans une ligne
# donnée est l'inverse de la probabilité qu'une personne soit restée non
# censurée jusqu'à cette ligne (c'est-à-dire qu'elle n'ait pas changé de
# stratégie de traitement) : $W(t) = \prod_{k=0}^{t} \frac{1}{P(switchA_k = 0
# | X, L_k)}, \quad t = 0, 1, 2$
## A vous de jouer !


# 7) Répétez les étapes 4) à 6) avec la dataframe clone.0, puis empilez les
# deux dataframes clone.1 et clone.0 avec rbind(). Nommez la nouvelle
# dataframe clonepp ('pp' pour 'per-protocol').
## A vous de jouer !


# 8) Effectuez une analyse de Kaplan-Meier pondérée sur la variable wt, en
# fonction de la stratégie de traitement suivie par chaque clone (Atheo), à
# partir de la dataframe clonepp. Tracez les courbes de survie estimées.
# Obtenez les probabilités de survie estimées au temps 3, ainsi que la
# différence de survie. Qu'en pensez-vous ? L'analyse nécessite-t-elle une
# étape supplémentaire ?
## A vous de jouer !


# ------------------------------------------------------------------------
# Équivalence entre les deux approches
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous)
# ------------------------------------------------------------------------

## 1) estimation des poids IPCW tenant compte de la censure informative "standard", même code que dans la partie précédente
## NB : la pondération iptw a déjà été estimée, variable iptw
df.split <- survSplit(Surv(T.start, T.stop,D) ~ ., data = df, cut = seq(0, 3, 0.1))
df.split$censored <- ave(df.split$D, df.split$id, FUN = function(x){
  ifelse(cumsum(x)==rep(0, length(x)), c(rep(0, length(x)-1), 1), rep(0, length(x)))
})
df.split$censored <- ifelse(df.split$T.stop == 3 & df.split$D == 0, 
                            0, df.split$censored)

library(splines) ## fonction 'ns()'
cwfit2 <- glm(censored ~ ns(T.start, df = 4) + A + X + L, family = "binomial", 
              data = df.split)
cprob2 <- predict(cwfit2, df.split, type = "response")

df.split$ipcw <- 1/(1-cprob2)
df.split$ipcw <- ave(df.split$ipcw, df.split$id, FUN = cumprod) # ipcw : pondération 
                                                                # de censure "standard"

df.split$comb.wt <- df.split$ipcw*df.split$iptw

## 2) application de l'approche combinant iptw et ipcw 
df.split.1 <- df.split[df.split$A0 == 1, ]
df.split.0 <- df.split[df.split$A0 == 0, ]

df.split.1$cumsumA <- ave(df.split.1$A == 1, df.split.1$id, FUN = cumsum)
df.split.1$rownum <- ave(rep(1, nrow(df.split.1)), df.split.1$id, FUN = cumsum)
df.split.1$switchA <- ifelse(df.split.1$cumsumA == df.split.1$rownum, 0, 1)
df.split.1$switchA <- ave(df.split.1$switchA, df.split.1$id, FUN = cumsum)
df.split.1<-df.split.1[df.split.1$switchA<=1, ]

df.split.0$cumsumA <- ave(df.split.0$A == 0, df.split.0$id, FUN = cumsum)
df.split.0$rownum <- ave(rep(1, nrow(df.split.0)), df.split.0$id, FUN = cumsum)
df.split.0$switchA <- ifelse(df.split.0$cumsumA == df.split.0$rownum, 0, 1)
df.split.0$switchA <- ave(df.split.0$switchA, df.split.0$id, FUN = cumsum)
df.split.0<-df.split.0[df.split.0$switchA<=1, ]

wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = df.split.1)
df.split.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", 
                                   newdata = df.split.1)
df.split.1 <- df.split.1[df.split.1$switchA == 0, ]
df.split.1$wt <- 1/df.split.1$wt.denom
df.split.1$wt <- ave(df.split.1$wt, df.split.1$id, FUN = cumprod)

wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = df.split.0)
df.split.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", 
                                   newdata = df.split.0)
df.split.0 <- df.split.0[df.split.0$switchA == 0, ]
df.split.0$wt <- 1/df.split.0$wt.denom
df.split.0$wt <- ave(df.split.0$wt, df.split.0$id, FUN = cumprod)

dfpp.split <- rbind(df.split.1, df.split.0)
dfpp.split$comb.wt <- dfpp.split$ipcw*dfpp.split$iptw*dfpp.split$wt

km.dfpp.split <- survfit(Surv(T.start,T.stop,D) ~ A0, data = dfpp.split, 
                         weights = comb.wt)
plot(km.dfpp.split, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse en analogue PP \n IPCW (standard et artificielle) x IPTW")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.dfpp.split, times = 3)
## Différence de survie
diff(summary(km.dfpp.split, times = 3)$surv)

## Application de l'approche clonage-censure-pondération
## NB : la pondération iptw a déjà été estimé, variable iptw
## NB : la pondération ipcw pour la prise en compte de la censure standard a déjà été estimée, variable ipcw

clone.split.1 <- df.split
clone.split.0 <- df.split

clone.split.1$cumsumA <- ave(clone.split.1$A == 1, clone.split.1$id, FUN = cumsum)
clone.split.1$rownum <- ave(rep(1, nrow(clone.split.1)), clone.split.1$id, FUN = cumsum)
clone.split.1$switchA <- ifelse(clone.split.1$cumsumA == clone.split.1$rownum, 0, 1)
clone.split.1$switchA <- ave(clone.split.1$switchA, clone.split.1$id, FUN = cumsum)
clone.split.1<-clone.split.1[clone.split.1$switchA<=1, ]

clone.split.0$cumsumA <- ave(clone.split.0$A == 0, clone.split.0$id, FUN = cumsum)
clone.split.0$rownum <- ave(rep(1, nrow(clone.split.0)), clone.split.0$id, FUN = cumsum)
clone.split.0$switchA <- ifelse(clone.split.0$cumsumA == clone.split.0$rownum, 0, 1)
clone.split.0$switchA <- ave(clone.split.0$switchA, clone.split.0$id, FUN = cumsum)
clone.split.0<-clone.split.0[clone.split.0$switchA<=1, ]

wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = clone.split.1)
clone.split.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", 
                                      newdata = clone.split.1)
clone.split.1 <- clone.split.1[clone.split.1$switchA == 0, ]
clone.split.1$wt <- 1/clone.split.1$wt.denom
clone.split.1$wt <- ave(clone.split.1$wt, clone.split.1$id, FUN = cumprod)

wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = clone.split.0)
clone.split.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", 
                                      newdata = clone.split.0)
clone.split.0 <- clone.split.0[clone.split.0$switchA == 0, ]
clone.split.0$wt <- 1/clone.split.0$wt.denom
clone.split.0$wt <- ave(clone.split.0$wt, clone.split.0$id, FUN = cumprod)

clonepp.split <- rbind(clone.split.1, clone.split.0)
clonepp.split$comb.wt <- clonepp.split$ipcw*clonepp.split$wt

km.clonepp.split <- survfit(Surv(T.start,T.stop,D) ~ A0, data = clonepp.split, 
                            weights = comb.wt)
plot(km.clonepp.split, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE,
     main = "Analyse en analogue PP 
     Clonage-censure-pondération (standard et artificielle)")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.clonepp.split, times = 3)
## Différence de survie
diff(summary(km.clonepp.split, times = 3)$surv)


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous)
# ------------------------------------------------------------------------

## Copie de la base (pour ne pas modifier df)
dfmsm <- df
## Traitement à la visite précédente (0 à la première visite)
dfmsm$Alag <- ave(dfmsm$A, dfmsm$id, FUN = function(x) c(0, x[-length(x)]))
## Modèle logistique sur la probabilité de traitement
wt.mod.denom <- glm(A ~ as.factor(T.start) + Alag + X + L, family = "binomial",
                    data = dfmsm)
## Probabilité de traitement et poids
dfmsm$predA.denom <- predict(wt.mod.denom, type = "response", newdata = dfmsm)
dfmsm$p.denom <- ifelse(dfmsm$A == 1, dfmsm$predA.denom, 1 - dfmsm$predA.denom)
dfmsm$pcum.denom <- ave(dfmsm$p.denom, dfmsm$id, FUN = cumprod)
dfmsm$wt <- 1/dfmsm$pcum.denom
## Modèle de Cox pondéré
mod <- coxph(Surv(T.start, T.stop, D) ~ A, data = dfmsm, weights = wt)
## Estimation des probabilités de survie à partir de la fonction de risque cumulé
cumhaz <- basehaz(mod, centered = FALSE) ## Risque de base
fcumhaz <- with(cumhaz, stepfun(time, c(0, hazard))) ## Fonction de risque cumulé
tau <- seq(0, 3, 0.01) ## Temps où on veut obtenir une estimation
coefs <- mod$coefficients ## Coefficient du modèle de Cox
surv1 <- exp(-exp(coefs["A"]*1)*fcumhaz(tau)) ## Probabilités de survie si tjs traité
surv0 <- exp(-exp(coefs["A"]*0)*fcumhaz(tau)) ## Probabilités de survie si jamais traité
## Survie au temps 3 dans chaque groupe
c(surv0[tau == 3], surv1[tau == 3])
diff(c(surv0[tau == 3], surv1[tau == 3]))
## Comparaison avec les courbes obtenues par clonage-censure-pondération
plot(km.clonepp, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE)
lines(tau, surv1, col = "blue", lwd = 2, lty = 2)
lines(tau, surv0, col = "red", lwd = 2, lty = 2)
legend(x = "bottomleft", c("Clonage-censure-pondération", "MSM estimé par pondération"),
       lty = 1:2, lwd = 2, bty = "n")

