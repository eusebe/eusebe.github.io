# ========================================================================
# TP standardisation - BONUS (facultatif, à faire chez vous)
# ========================================================================
#
# Énoncé et explications : page « BONUS (facultatif, à faire chez vous) » du TP en ligne
# https://eusebe.github.io/standardisation/bonus.html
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
library(survival)
library(boot)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL


# ------------------------------------------------------------------------
# Intervalle de confiance par bootstrap
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous. La fonction fct réalise toutes les étapes de
# la standardisation, et la fonction boot du package boot l'applique à une
# série d'échantillons bootstrap.
fct <- function(data, i) {
  databoot <- data[i, ] # échantillon bootstrap (lignes d'indices i)
  mod1 <- glm(deces1an ~ age + sexe.f + tabac.f + alcool.f + logbili,
              data = subset(databoot, trt == 1), family = binomial)
  mod0 <- glm(deces1an ~ age + sexe.f + tabac.f + alcool.f + logbili,
              data = subset(databoot, trt == 0), family = binomial)
  mean(predict(mod1, newdata = databoot, type = "response")) -
    mean(predict(mod0, newdata = databoot, type = "response"))
}

library(boot)
set.seed(123)
boot.res <- boot(data = df, statistic = fct, R = 200)

theta0 <- boot.res$t0       # estimation dans l'échantillon d'origine
theta0
sd(boot.res$t)              # écart-type bootstrap
theta0 - 1.96 * sd(boot.res$t) # borne inférieure de l'IC à 95 %
theta0 + 1.96 * sd(boot.res$t) # borne supérieure de l'IC à 95 %

# Comparez cet intervalle de confiance à celui obtenu avec marginaleffects.

# ------------------------------------------------------------------------
# Standardisation avec un critère de jugement censuré
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Modèle de Cox
# ------------------------------------------------------------------------

# Estimez un modèle de Cox incluant le traitement et les cinq variables
# d'ajustement. Stockez le résultat dans un objet cox.adj.
## À vous :




# ------------------------------------------------------------------------
# Courbes de survie standardisées (ATE)
# ------------------------------------------------------------------------

# Créez deux copies de df, l'une où tout le monde est traité (df.1, avec trt
# = 1), l'autre où personne ne l'est (df.0, avec trt = 0). Prédisez ensuite
# la courbe de survie de chaque individu dans chaque situation avec
# survfit(cox.adj, newdata = ..., censor = FALSE), puis moyennez ces courbes
# à chaque temps (fonction rowMeans appliquée à l'élément $surv du résultat).
# Tracez les deux courbes standardisées.
## À vous :




# ------------------------------------------------------------------------
# Différence de survie à 10 ans
# ------------------------------------------------------------------------

# Estimez les probabilités de survie standardisées à 10 ans dans les deux
# situations, ainsi que leur différence (ATE). Vous pouvez utiliser
# summary(surv.1, times = 10)$surv, qui contient la probabilité de survie à
# 10 ans de chaque individu.
## À vous :



# Comment obtiendriez-vous l'ATT ?
