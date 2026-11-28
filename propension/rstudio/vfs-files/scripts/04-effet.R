# ========================================================================
# TP score de propension - Estimation de l'effet de la greffe
# ========================================================================
#
# Énoncé et explications : page « Estimation de l'effet de la greffe » du TP en ligne
# https://eusebe.github.io/propension/effet.html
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
library(MatchIt)
load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL
mod.trt <- glm(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
               data = df, family = binomial)
df$score <- predict(mod.trt, type = "response")
df$score.quint <- cut(df$score, quantile(df$score, seq(0, 1, 0.2)),
                      include.lowest = TRUE)
df$logitscore <- log(df$score / (1 - df$score))
set.seed(123)
m.out <- matchit(trt ~ age + sexe.f + tabac.f + alcool.f + logbili, data = df,
                 distance = df$logitscore, replace = FALSE, caliper = 0.2, ratio = 1)
df.app <- match.data(m.out)
df$wate <- ifelse(df$trt == 1, 1 / df$score, 1 / (1 - df$score))
df$watt <- ifelse(df$trt == 1, 1, df$score / (1 - df$score))


# ------------------------------------------------------------------------
# Stratification
# ------------------------------------------------------------------------

# Pour chacune des 5 strates de score.quint, estimez les courbes de
# Kaplan-Meier selon le traitement, puis la différence de survie à 10 ans.
# Faites ensuite la moyenne pondérée de ces 5 différences (fonction
# weighted.mean). Vous pouvez utiliser une boucle for, ou la fonction sapply.
## À vous :




# ------------------------------------------------------------------------
# Appariement
# ------------------------------------------------------------------------

# Dans la base appariée df.app, estimez les courbes de Kaplan-Meier selon le
# traitement (objet km.app), puis la différence de survie à 10 ans
# (estimation de l'ATT).
## À vous :




# ------------------------------------------------------------------------
# Pondération
# ------------------------------------------------------------------------

# Estimez les courbes de Kaplan-Meier pondérées selon le traitement, en
# indiquant successivement les poids wate et watt dans l'option weights de la
# fonction survfit. Stockez les résultats dans km.wate et km.watt, puis
# estimez la différence de survie à 10 ans (ATE et ATT).
## À vous :




# ------------------------------------------------------------------------
# Hazard ratio et variance robuste
# ------------------------------------------------------------------------

## Pondération ATE : variance robuste avec cluster(id)
cox.wate <- coxph(Surv(time, status) ~ trt + cluster(id), data = df, weights = wate)
summary(cox.wate)$conf.int # HR et IC à 95 %

## Appariement : variance robuste avec cluster(subclass) (identifiant de la paire)
cox.app <- coxph(Surv(time, status) ~ trt + cluster(subclass), data = df.app)
summary(cox.app)$conf.int


# ------------------------------------------------------------------------
# Synthèse : ATE et ATT
# ------------------------------------------------------------------------

km.brut <- survfit(Surv(time, status) ~ trt, data = df)
km.wate <- survfit(Surv(time, status) ~ trt, data = df, weights = wate)
km.watt <- survfit(Surv(time, status) ~ trt, data = df, weights = watt)
par(mfrow = c(1, 2))
plot(km.brut, col = 1:2, lty = 2, main = "Pondération ATE",
     xlab = "Temps (années)", ylab = "Probabilité de survie")
lines(km.wate, col = 1:2, lwd = 2)
legend("topright", c("Non greffé", "Greffé"), col = 1:2, lwd = 2, bty = "n")
plot(km.brut, col = 1:2, lty = 2, main = "Pondération ATT",
     xlab = "Temps (années)", ylab = "Probabilité de survie")
lines(km.watt, col = 1:2, lwd = 2)
par(mfrow = c(1, 1))

# Pourquoi, avec la pondération ATT, la courbe des individus greffés est-elle
# identique à la courbe non ajustée ?
