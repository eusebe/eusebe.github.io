# ========================================================================
# TP score de propension - Utilisation du score de propension
# ========================================================================
#
# Énoncé et explications : page « Utilisation du score de propension » du TP en ligne
# https://eusebe.github.io/propension/utilisation.html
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
library(MatchIt)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL
mod.trt <- glm(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
               data = df, family = binomial)
df$score <- predict(mod.trt, type = "response")


# ------------------------------------------------------------------------
# Stratification
# ------------------------------------------------------------------------

# Créez une nouvelle variable score.quint dans df, qui partitionne les
# individus en 5 groupes selon les quintiles du score de propension. Vous
# pouvez utiliser la fonction cut(x = ..., breaks = ..., include.lowest =
# TRUE), et la fonction quantile(x, probs = seq(0, 1, 0.2)) pour obtenir les
# seuils.
## À vous :



library(cobalt)
diffs.strat <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                       data = df, binary = "std",
                       subclass = "score.quint",
                       disp.subclass = TRUE, subclass.summary = TRUE, un = TRUE)
diffs.strat
love.plot(diffs.strat, thresholds = 0.1)
## Dans ce graphique :
## - points rouges : différences standardisées avant stratification
## - points bleus : différence standardisée moyenne après stratification
## - segments : étendue des différences standardisées dans les strates


# ------------------------------------------------------------------------
# Appariement
# ------------------------------------------------------------------------

library(MatchIt)
set.seed(123) # pour la reproductibilité
df$logitscore <- log(df$score / (1 - df$score)) # logit du score de propension
m.out <- matchit(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                 data = df,
                 distance = df$logitscore, # variable d'appariement
                 replace = FALSE,          # sans remise
                 caliper = 0.2,            # caliper (en écart-type du logit du score)
                 ratio = 1)                # 1 non traité par traité
m.out
summary(m.out)$nn # nombre d'individus appariés

## Base appariée, utilisée pour estimer l'effet du traitement
df.app <- match.data(m.out)

# Combien d'individus traités n'ont pas été appariés ? Quelle population
# l'échantillon apparié représente-t-il ?
diffs.app <- bal.tab(m.out, binary = "std", un = TRUE)
diffs.app
love.plot(diffs.app, thresholds = 0.1)
## La ligne "distance" correspond au logit du score de propension


# ------------------------------------------------------------------------
# Pondération
# ------------------------------------------------------------------------

# Calculez le poids ATE et le poids ATT de chaque individu. Stockez-les dans
# deux nouvelles colonnes wate et watt de df. Vous pouvez utiliser la
# fonction ifelse(condition, valeur si vrai, valeur si faux).
## À vous :



diffs.wate <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                      data = df, binary = "std", weights = "wate", un = TRUE)
diffs.wate
love.plot(diffs.wate, thresholds = 0.1)

diffs.watt <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                      data = df, binary = "std", weights = "watt", un = TRUE)
diffs.watt
love.plot(diffs.watt, thresholds = 0.1)

# L'équilibre est-il satisfaisant après pondération ? Quelle méthode donne le
# meilleur équilibre ?
