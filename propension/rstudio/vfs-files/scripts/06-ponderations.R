# ========================================================================
# TP score de propension - Autres pondérations : ATC, matching weights et overlap weights
# ========================================================================
#
# Énoncé et explications : page « Autres pondérations : ATC, matching weights et overlap weights » du TP en ligne
# https://eusebe.github.io/propension/ponderations.html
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
library(cobalt)
library(survival)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL
mod.trt <- glm(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
               data = df, family = binomial)
df$score <- predict(mod.trt, type = "response")
df$wate <- ifelse(df$trt == 1, 1 / df$score, 1 / (1 - df$score))
df$watt <- ifelse(df$trt == 1, 1, df$score / (1 - df$score))


# ------------------------------------------------------------------------
# Un cadre général
# ------------------------------------------------------------------------


# ------------------------------------------------------------------------
# Calcul des poids
# ------------------------------------------------------------------------

# Calculez les poids ATC, matching weights et overlap weights de chaque
# individu, en appliquant la formule générale. Stockez-les dans trois
# nouvelles colonnes watc, watm et wato de df. Vous pouvez d'abord calculer
# h(e) dans un vecteur, puis appliquer la formule avec ifelse. La fonction
# pmin(x, y) calcule le minimum de deux vecteurs, élément par élément.
## À vous :




# ------------------------------------------------------------------------
# Distribution des poids
# ------------------------------------------------------------------------

noms <- c("wate", "watt", "watc", "watm", "wato")
## Poids maximal, et somme des poids dans chaque groupe (taille de la pseudo-population)
sapply(noms, function(w) c(max = max(df[[w]]),
                           somme.traites = sum(df[[w]][df$trt == 1]),
                           somme.non.traites = sum(df[[w]][df$trt == 0])))

# Comparez les poids maximaux et la taille des pseudo-populations obtenues.
# Comment l'expliquez-vous ?

# ------------------------------------------------------------------------
# Équilibre
# ------------------------------------------------------------------------

library(cobalt)
bal <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili, data = df,
               binary = "std", weights = c("wate", "watt", "watc", "watm", "wato"),
               un = TRUE)
bal
love.plot(bal, thresholds = 0.1)

# Que remarquez-vous pour les overlap weights ?

# ------------------------------------------------------------------------
# Estimation de l'effet
# ------------------------------------------------------------------------

# Pour chacun des cinq types de poids, estimez la différence de survie à 10
# ans entre traités et non traités (courbes de Kaplan-Meier pondérées). Vous
# pouvez écrire une fonction qui prend en argument le nom de la colonne de
# poids, puis l'appliquer avec sapply.
## À vous :



# Ces estimations sont-elles contradictoires ?
