# ========================================================================
# TP g-methods - Estimation par g-estimation
# ========================================================================
#
# Énoncé et explications : page « Estimation par g-estimation » du TP en ligne
# https://eusebe.github.io/gmethods/partie4.html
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
library(boot)
library(DTRreg)
load("data.RData")


# ------------------------------------------------------------------------
# Objectifs
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Le modèle structural emboîté
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Application de la g-estimation étape par étape
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Étape 1 : les scores de propension
# ------------------------------------------------------------------------

# A partir de la dataframe df, estimez trois modèles de régression
# logistique : A0 en fonction de L0, A1 en fonction de A0 et L1, et A2 en
# fonction de A1 et L2. Stockez les probabilités prédites dans trois
# nouvelles colonnes de df, nommées P0, P1 et P2.
## A vous de jouer !


# ------------------------------------------------------------------------
# Étape 2 : l'effet de A_2 (dernier temps)
# ------------------------------------------------------------------------

# Estimez ce modèle de régression linéaire, et stockez le coefficient associé
# à A2 dans un objet nommé psi2.
## A vous de jouer !


# ------------------------------------------------------------------------
# Du test à une formule
# ------------------------------------------------------------------------

# Calculez \hat{\psi}_2 avec cette formule, et comparez le résultat au
# coefficient obtenu par régression.
## A vous de jouer !


# ------------------------------------------------------------------------
# Étape 3 : retirer l'effet de A_2
# ------------------------------------------------------------------------

# Créez dans df une colonne H1 égale à Y - psi2 * A2.
## A vous de jouer !


# ------------------------------------------------------------------------
# Étape 4 : l'effet de A_1
# ------------------------------------------------------------------------

# Estimez une régression linéaire de H1 en fonction de A1, P1, A0, L0 et L1.
# Stockez le coefficient associé à A1 dans un objet nommé psi1, puis créez
# dans df une colonne H0 égale à H1 - psi1 * A1.
## A vous de jouer !


# ------------------------------------------------------------------------
# Étape 5 : l'effet de A_0
# ------------------------------------------------------------------------

# Faites de même au temps 0 : estimez une régression linéaire de H0 en
# fonction de A0, P0 et L0, stockez le coefficient associé à A0 dans un objet
# nommé psi0, puis créez dans df une colonne Hm1 égale à H0 - psi0 * A0.
## A vous de jouer !


# ------------------------------------------------------------------------
# Étape 6 : le devenir sans aucune exposition
# ------------------------------------------------------------------------

# Calculez la moyenne de Hm1.
## A vous de jouer !


# ------------------------------------------------------------------------
# Vérification : le pronostic retrouvé est équilibré
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous, et comparez le coefficient associé à Y
# (devenir observé) à celui associé à Hm1 dans le modèle de A2.
## Le devenir observé Y est associé à A2, sachant le passé (effet de A2)
round(summary(glm(A2 ~ A1 + L2 + Y, data = df, family = "binomial"))$coef, 3)
## Le pronostic retrouvé Hm1 ne l'est plus
round(summary(glm(A2 ~ A1 + L2 + Hm1, data = df, family = "binomial"))$coef, 3)


# ------------------------------------------------------------------------
# Comparaison des trois méthodes
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) -- Intervalles de confiance par bootstrap
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous, qui regroupe les étapes 1 à 6 dans une
# fonction, puis l'applique à 200 échantillons bootstrap. Calculez ensuite un
# intervalle de confiance à 95 % pour chaque paramètre (estimation \pm 1{,}96
# \times écart-type bootstrap).
gest_boot <- function(data, i) {
  d <- data[i, ] # échantillon bootstrap (lignes d'indices i)
  ## Étape 1 : scores de propension
  d$P0 <- predict(glm(A0 ~ L0, data = d, family = "binomial"), type = "response")
  d$P1 <- predict(glm(A1 ~ A0 + L1, data = d, family = "binomial"), type = "response")
  d$P2 <- predict(glm(A2 ~ A1 + L2, data = d, family = "binomial"), type = "response")
  ## Étapes 2 à 5 : en remontant le temps
  psi2 <- coef(lm(Y ~ A2 + P2 + A0 + A1 + L0 + L1 + L2, data = d))["A2"]
  d$H1 <- d$Y - psi2 * d$A2
  psi1 <- coef(lm(H1 ~ A1 + P1 + A0 + L0 + L1, data = d))["A1"]
  d$H0 <- d$H1 - psi1 * d$A1
  psi0 <- coef(lm(H0 ~ A0 + P0 + L0, data = d))["A0"]
  ## Étape 6 : devenir sans aucune exposition
  alpha <- mean(d$H0 - psi0 * d$A0)
  c(alpha, psi0, psi1, psi2)
}

library(boot)
set.seed(123)
boot.res <- boot(data = df, statistic = gest_boot, R = 200)
boot.res

## A vous de jouer !


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) -- Double robustesse
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous, et comparez les estimations obtenues dans les
# quatre situations aux valeurs théoriques.
gest_dr <- function(data, score_L = TRUE, devenir_L = TRUE) {
  d <- data
  ## Modèles de l'exposition, avec ou sans les L
  if (score_L) {
    d$P0 <- predict(glm(A0 ~ L0, data = d, family = "binomial"), type = "response")
    d$P1 <- predict(glm(A1 ~ A0 + L1, data = d, family = "binomial"), type = "response")
    d$P2 <- predict(glm(A2 ~ A1 + L2, data = d, family = "binomial"), type = "response")
  } else {
    d$P0 <- predict(glm(A0 ~ 1, data = d, family = "binomial"), type = "response")
    d$P1 <- predict(glm(A1 ~ A0, data = d, family = "binomial"), type = "response")
    d$P2 <- predict(glm(A2 ~ A1, data = d, family = "binomial"), type = "response")
  }
  ## Modèles du devenir, avec ou sans les L
  L2 <- if (devenir_L) " + L0 + L1 + L2" else ""
  L1 <- if (devenir_L) " + L0 + L1" else ""
  L0 <- if (devenir_L) " + L0" else ""
  psi2 <- coef(lm(as.formula(paste("Y ~ A2 + P2 + A0 + A1", L2)), data = d))["A2"]
  d$H1 <- d$Y - psi2 * d$A2
  psi1 <- coef(lm(as.formula(paste("H1 ~ A1 + P1 + A0", L1)), data = d))["A1"]
  d$H0 <- d$H1 - psi1 * d$A1
  psi0 <- coef(lm(as.formula(paste("H0 ~ A0 + P0", L0)), data = d))["A0"]
  round(c(alpha = mean(d$H0 - psi0 * d$A0), psi0 = unname(psi0),
          psi1 = unname(psi1), psi2 = unname(psi2)), 3)
}

rbind("Deux modèles corrects"         = gest_dr(df),
      "Modèle du devenir faux"        = gest_dr(df, devenir_L = FALSE),
      "Score faux"                    = gest_dr(df, score_L = FALSE),
      "Deux modèles faux"             = gest_dr(df, score_L = FALSE, devenir_L = FALSE),
      "Valeurs théoriques"            = theo)


# ------------------------------------------------------------------------
# BONUS (facultatif, à faire chez vous) -- g-estimation avec le package DTRreg
# ------------------------------------------------------------------------

# Exécutez le code ci-dessous, et comparez les estimations aux \hat{\psi}_k
# obtenus à la main, et leurs intervalles de confiance à ceux du BONUS
# bootstrap.
library(DTRreg)
## Un modèle par temps (liste dans l'ordre chronologique : temps 0, 1, 2)
blip  <- list(~ 1, ~ 1, ~ 1)                       # blip psi_k * A_k, sans modification d'effet
treat <- list(A0 ~ L0, A1 ~ A0 + L1, A2 ~ A1 + L2) # modèles de l'exposition (scores)
tf    <- list(~ L0,                                # modèles du devenir (le passé de A_k)
              ~ A0 + L0 + L1,
              ~ A0 + A1 + L0 + L1 + L2)
set.seed(123)
res_dtr <- DTRreg(df$Y, blip.mod = blip, treat.mod = treat, tf.mod = tf, data = df,
                  method = "gest", treat.type = "bin", weight = "none",
                  dtr = FALSE, var.estim = "bootstrap")
res_dtr

