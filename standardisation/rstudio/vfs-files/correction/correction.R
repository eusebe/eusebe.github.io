# ========================================================================
# Script de correction : TP standardisation
# ========================================================================

library(survival)
library(gtsummary)
library(marginaleffects)
library(boot)

## Chargement des donnees (modifier le chemin si besoin)
load("df.RData")


# ========================================================================
# Les données
# ========================================================================

# --- Contrôle de l'importation

load("df.RData")

dim(df)
sum(df$deces1an)
head(df, 5)

# --- Description par groupe de traitement

library(gtsummary)
tbl_summary(df,
            include = c(age, sexe.f, tabac.f, alcool.f, logbili, vih.f, deces1an),
            by = trt.f,
            statistic = all_continuous() ~ "{mean} ({sd})") |>
  as_gt() |>
  print(view = TRUE)

df <- df[df$vih == 0, ] # uniquement les lignes où vih vaut 0
df$vih <- NULL          # suppression de la colonne vih
df$vih.f <- NULL        # suppression de la colonne vih.f
nrow(df)

# --- Analyse non ajustée

risques <- tapply(df$deces1an, df$trt, mean) # risque de décès dans chaque groupe
risques
risques["1"] - risques["0"] # différence de risque brute


# ========================================================================
# La standardisation à la main
# ========================================================================

# --- Le contexte

## Vous pouvez utiliser ce bloc comme calculatrice, par exemple :
45 / 590

# --- Le lien avec la suite du TP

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


# ========================================================================
# Standardisation : effet de la greffe sur le décès à 1 an
# ========================================================================

# --- Un modèle de régression ajusté

mod.adj <- glm(deces1an ~ trt + age + sexe.f + tabac.f + alcool.f + logbili,
               data = df, family = binomial)
summary(mod.adj)
exp(coef(mod.adj)["trt"]) # odds ratio associé au traitement

# --- Étape 1 : un modèle par groupe de traitement

mod1 <- glm(deces1an ~ age + sexe.f + tabac.f + alcool.f + logbili,
            data = subset(df, trt == 1), family = binomial) # chez les traités
mod0 <- glm(deces1an ~ age + sexe.f + tabac.f + alcool.f + logbili,
            data = subset(df, trt == 0), family = binomial) # chez les non traités

# --- Étape 2 : prédire les devenirs potentiels de chaque individu

y1 <- predict(mod1, newdata = df, type = "response") # devenir potentiel si traité
y0 <- predict(mod0, newdata = df, type = "response") # devenir potentiel si non traité
head(data.frame(trt = df$trt, deces1an = df$deces1an, y1 = y1, y0 = y0))

# --- Étape 3 : moyenner les prédictions

p1 <- mean(y1) # risque de décès si tout le monde était greffé
p0 <- mean(y0) # risque de décès si personne n'était greffé
p1
p0

# --- Étape 4 : estimer la mesure d'association

p1 - p0                             # DR marginale (ATE)
p1 / p0                             # RR marginal
(p1 / (1 - p1)) / (p0 / (1 - p0))   # OR marginal

# --- Estimation de l'ATT

p1.att <- mean(y1[df$trt == 1]) # risque des traités s'ils sont greffés
p0.att <- mean(y0[df$trt == 1]) # risque des traités s'ils n'avaient pas été greffés
p1.att - p0.att                 # DR marginale chez les traités (ATT)

## Remarque : p1.att est exactement égal au risque observé chez les traités,
## car mod1 a été estimé chez les traités (propriété de la régression logistique)
mean(df$deces1an[df$trt == 1])

# --- Avec le package marginaleffects

library(marginaleffects)
mod.int <- glm(deces1an ~ trt * (age + sexe.f + tabac.f + alcool.f + logbili),
               data = df, family = binomial)

## ATE (différence de risques)
avg_comparisons(mod.int, variables = "trt")

## ATT (différence de risques chez les traités)
avg_comparisons(mod.int, variables = "trt", newdata = subset(df, trt == 1))

## ATE sous la forme d'un log(RR)
avg_comparisons(mod.int, variables = "trt", comparison = "lnratioavg")


# ========================================================================
# BONUS (facultatif, à faire chez vous)
# ========================================================================

# --- Intervalle de confiance par bootstrap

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

# --- Modèle de Cox

library(survival)
cox.adj <- coxph(Surv(time, status) ~ trt + age + sexe.f + tabac.f + alcool.f + logbili,
                 data = df)
summary(cox.adj)

# --- Courbes de survie standardisées (ATE)

df.1 <- df
df.1$trt <- 1
df.0 <- df
df.0$trt <- 0
surv.1 <- survfit(cox.adj, newdata = df.1, censor = FALSE)
surv.0 <- survfit(cox.adj, newdata = df.0, censor = FALSE)
## surv.1$surv : une ligne par temps d'évènement, une colonne par individu
survmean.1 <- rowMeans(surv.1$surv)
survmean.0 <- rowMeans(surv.0$surv)

plot(surv.1$time, survmean.1, type = "s", lwd = 2, col = 2, ylim = c(0, 1),
     xlab = "Temps (années)", ylab = "Probabilité de survie")
lines(surv.0$time, survmean.0, type = "s", lwd = 2, col = 1)
legend("bottomleft", c("Greffe", "Pas de greffe"), col = c(2, 1), lwd = 2, bty = "n")

# --- Différence de survie à 10 ans

s1.t10 <- mean(summary(surv.1, times = 10)$surv)
s0.t10 <- mean(summary(surv.0, times = 10)$surv)
s1.t10
s0.t10
s1.t10 - s0.t10 # différence de survie à 10 ans (ATE)

