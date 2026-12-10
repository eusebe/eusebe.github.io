# ========================================================================
# TP score de propension - La pondération à la main
# ========================================================================
#
# Énoncé et explications : page « La pondération à la main » du TP en ligne
# https://eusebe.github.io/propension/calcul.html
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
# Rappel : le contexte
# ------------------------------------------------------------------------

## Vous pouvez utiliser ce bloc comme calculatrice, par exemple :
400 / 500


# ------------------------------------------------------------------------
# Score de propension
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Poids visant l'ATE
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Estimation dans la pseudo-population
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Poids visant l'ATT
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Vérification avec R
# ------------------------------------------------------------------------

## Base individuelle : une ligne par personne
tab <- data.frame(L = c(0, 0, 1, 1, 2, 2), A = c(1, 0, 1, 0, 1, 0),
                  n = c(400, 100, 150, 150, 40, 160),
                  y = c(20, 10, 15, 30, 10, 64))
vac <- do.call(rbind, lapply(1:6, function(i)
  data.frame(L = factor(tab$L[i]), A = tab$A[i],
             Y = rep(c(1, 0), c(tab$y[i], tab$n[i] - tab$y[i])))))

## Score de propension
mod.vac <- glm(A ~ L, data = vac, family = binomial)
vac$score <- predict(mod.vac, type = "response")
tapply(vac$score, vac$L, mean) # un score par strate

## Poids
vac$wate <- ifelse(vac$A == 1, 1 / vac$score, 1 / (1 - vac$score))
vac$watt <- ifelse(vac$A == 1, 1, vac$score / (1 - vac$score))

## Taille des pseudo-populations (poids ATE), par strate et par groupe
xtabs(wate ~ L + A, data = vac)

## Risques pondérés dans chaque groupe (0 : non vaccinés, 1 : vaccinés)
r.ate <- tapply(vac$Y * vac$wate, vac$A, sum) / tapply(vac$wate, vac$A, sum)
r.att <- tapply(vac$Y * vac$watt, vac$A, sum) / tapply(vac$watt, vac$A, sum)
r.ate
r.att

## Différences de risques : vaccinés moins non vaccinés
r.ate["1"] - r.ate["0"] # ATE
r.att["1"] - r.att["0"] # ATT

