# ========================================================================
# TP score de propension - BONUS (facultatif, à faire chez vous)
# ========================================================================
#
# Énoncé et explications : page « BONUS (facultatif, à faire chez vous) » du TP en ligne
# https://eusebe.github.io/propension/bonus.html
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
library(boot)
library(survival)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL


# ------------------------------------------------------------------------
# Intervalle de confiance par bootstrap
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous. La fonction fct réalise toutes les étapes de
# l'analyse, et la fonction boot du package boot l'applique à une série
# d'échantillons bootstrap.
fct <- function(data, i) {
  databoot <- data[i, ] # échantillon bootstrap (lignes d'indices i)
  ## 1) Modèle de propension
  mod.trt <- glm(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                 data = databoot, family = binomial)
  ## 2) Score de propension
  databoot$score <- predict(mod.trt, type = "response")
  ## 3) Pondération
  databoot$wate <- ifelse(databoot$trt == 1, 1 / databoot$score, 1 / (1 - databoot$score))
  ## 4) Estimation pondérée du paramètre d'intérêt
  km.wate <- survfit(Surv(time, status) ~ trt, data = databoot, weights = wate)
  diff(summary(km.wate, times = 10)$surv)
}

library(boot)
set.seed(123)
boot.res <- boot(data = df, statistic = fct, R = 100)
## NB : seulement 100 répétitions pour limiter le temps de calcul

theta0 <- boot.res$t0       # estimation dans l'échantillon d'origine
theta0
sd(boot.res$t)              # écart-type bootstrap
theta0 - 1.96 * sd(boot.res$t) # borne inférieure de l'IC à 95 %
theta0 + 1.96 * sd(boot.res$t) # borne supérieure de l'IC à 95 %


# ------------------------------------------------------------------------
# Comparaison avec la standardisation
# ------------------------------------------------------------------------

