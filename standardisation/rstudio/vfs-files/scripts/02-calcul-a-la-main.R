# ========================================================================
# TP standardisation - La standardisation à la main
# ========================================================================
#
# Énoncé et explications : page « La standardisation à la main » du TP en ligne
# https://eusebe.github.io/standardisation/calcul.html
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


# ------------------------------------------------------------------------
# Le contexte
# ------------------------------------------------------------------------

## Vous pouvez utiliser ce bloc comme calculatrice, par exemple :
45 / 590


# ------------------------------------------------------------------------
# Analyse brute
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Analyse stratifiée
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Standardisation : ATE
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Standardisation : ATT
# ------------------------------------------------------------------------

# Pourquoi l'ATT est-il plus faible (en valeur absolue) que l'ATE ?

# ------------------------------------------------------------------------
# Le lien avec la suite du TP
# ------------------------------------------------------------------------

## Base individuelle : une ligne par personne
tab <- data.frame(L = c(0, 0, 1, 1, 2, 2), A = c(1, 0, 1, 0, 1, 0),
                  n = c(400, 100, 150, 150, 40, 160),
                  y = c(20, 10, 15, 30, 10, 64))
vac <- do.call(rbind, lapply(1:6, function(i)
  data.frame(L = factor(tab$L[i]), A = tab$A[i],
             Y = rep(c(1, 0), c(tab$y[i], tab$n[i] - tab$y[i])))))
nrow(vac)

## Étape 1 : un modèle dans chaque groupe
mod1 <- glm(Y ~ L, data = subset(vac, A == 1), family = binomial)
mod0 <- glm(Y ~ L, data = subset(vac, A == 0), family = binomial)
## Étape 2 : prédictions pour toute la population
y1 <- predict(mod1, newdata = vac, type = "response")
y0 <- predict(mod0, newdata = vac, type = "response")
## Étapes 3 et 4 : moyennes et différence (ATE)
mean(y1)
mean(y0)
mean(y1) - mean(y0)
## ATT : moyennes chez les vaccinés seulement
mean(y1[vac$A == 1]) - mean(y0[vac$A == 1])

