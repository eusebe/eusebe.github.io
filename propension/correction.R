# ========================================================================
# Script de correction : TP score de propension
# ========================================================================

library(survival)
library(gtsummary)
library(cobalt)
library(MatchIt)
library(ggplot2)
library(boot)

## Chargement des donnees (modifier le chemin si besoin)
load("df.RData")


# ========================================================================
# Les données et le déséquilibre initial
# ========================================================================

# --- Chargement des données

load("df.RData")
df <- df[df$vih == 0, ]
df$vih <- NULL
df$vih.f <- NULL
nrow(df)

# --- Survie globale

library(survival)
km <- survfit(Surv(time, status) ~ 1, data = df)
summary(km, times = c(5, 10))
km.trt <- survfit(Surv(time, status) ~ trt, data = df)
summary(km.trt, times = c(5, 10))
plot(km.trt, col = 1:2, xlab = "Temps (années)", ylab = "Probabilité de survie")
legend("topright", legend = c("Non greffé", "Greffé"), col = 1:2, lty = 1)

# --- Tableau descriptif

library(gtsummary)
tbl_summary(df,
            include = c(age, sexe.f, tabac.f, alcool.f, logbili),
            by = trt.f,
            statistic = all_continuous() ~ "{mean} ({sd})") |>
  as_gt() |>
  print(view = TRUE)

# --- Différences standardisées

m1 <- mean(df$age[df$trt == 1]) # moyenne chez les traités
m0 <- mean(df$age[df$trt == 0]) # moyenne chez les non traités
v1 <- var(df$age[df$trt == 1])  # variance chez les traités
v0 <- var(df$age[df$trt == 0])  # variance chez les non traités
(m1 - m0) / sqrt((v1 + v0) / 2)

library(cobalt)
diffs <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                 data = df, binary = "std")
diffs
love.plot(diffs, thresholds = 0.1)

library(ggplot2)
ggplot(df, aes(x = logbili, fill = trt.f)) +
  geom_density(alpha = 0.5) +
  theme(legend.position = "bottom")


# ========================================================================
# Estimation du score de propension
# ========================================================================

# --- Modèle de propension

mod.trt <- glm(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
               data = df, family = binomial)
summary(mod.trt)

# --- Score de propension

## Ne fonctionne que si vous avez créé mod.trt plus haut
predict(mod.trt)[1:5]

df$score <- predict(mod.trt, type = "response") # probabilité d'être traité
## predict(mod.trt) (type = "link" par défaut) donne le logit du score
summary(df$score)

# --- Distribution du score de propension

library(cobalt)
bal.plot(x = df, var.name = "score", treat = df$trt.f, type = "density")
bal.plot(x = df, var.name = "score", treat = df$trt.f, type = "histogram", mirror = TRUE)


# ========================================================================
# Utilisation du score de propension
# ========================================================================

# --- Stratification

df$score.quint <- cut(x = df$score,
                      breaks = quantile(df$score, probs = seq(0, 1, 0.2)),
                      include.lowest = TRUE)
table(df$score.quint, df$trt) # effectifs par strate et par groupe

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

# --- Appariement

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

diffs.app <- bal.tab(m.out, binary = "std", un = TRUE)
diffs.app
love.plot(diffs.app, thresholds = 0.1)
## La ligne "distance" correspond au logit du score de propension

# --- Pondération

df$wate <- ifelse(df$trt == 1, 1 / df$score, 1 / (1 - df$score))
df$watt <- ifelse(df$trt == 1, 1, df$score / (1 - df$score))
summary(df$wate)
summary(df$watt)

diffs.wate <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                      data = df, binary = "std", weights = "wate", un = TRUE)
diffs.wate
love.plot(diffs.wate, thresholds = 0.1)

diffs.watt <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili,
                      data = df, binary = "std", weights = "watt", un = TRUE)
diffs.watt
love.plot(diffs.watt, thresholds = 0.1)


# ========================================================================
# Estimation de l'effet de la greffe
# ========================================================================

# --- Stratification

strates <- levels(df$score.quint)
diff.strat <- sapply(strates, function(s) {
  km.s <- survfit(Surv(time, status) ~ trt, data = df[df$score.quint == s, ])
  diff(summary(km.s, times = 10)$surv) # survie à 10 ans : traités - non traités
})
diff.strat                                         # une différence par strate
weighted.mean(diff.strat, w = table(df$score.quint)) # ATE

# --- Appariement

km.app <- survfit(Surv(time, status) ~ trt, data = df.app)
diff(summary(km.app, times = 10)$surv) # ATT

# --- Pondération

km.wate <- survfit(Surv(time, status) ~ trt, data = df, weights = wate)
km.watt <- survfit(Surv(time, status) ~ trt, data = df, weights = watt)
diff(summary(km.wate, times = 10)$surv) # ATE
diff(summary(km.watt, times = 10)$surv) # ATT

# --- Hazard ratio et variance robuste

## Pondération ATE : variance robuste avec cluster(id)
cox.wate <- coxph(Surv(time, status) ~ trt + cluster(id), data = df, weights = wate)
summary(cox.wate)$conf.int # HR et IC à 95 %

## Appariement : variance robuste avec cluster(subclass) (identifiant de la paire)
cox.app <- coxph(Surv(time, status) ~ trt + cluster(subclass), data = df.app)
summary(cox.app)$conf.int

# --- Synthèse : ATE et ATT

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


# ========================================================================
# La pondération à la main
# ========================================================================

# --- Rappel : le contexte

## Vous pouvez utiliser ce bloc comme calculatrice, par exemple :
400 / 500

# --- Vérification avec R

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


# ========================================================================
# Autres pondérations : ATC, matching weights et overlap weights
# ========================================================================

# --- Calcul des poids

e <- df$score
## h(e) pour chaque pondération
h.atc <- 1 - e            # ATC
h.atm <- pmin(e, 1 - e)   # matching weights
h.ato <- e * (1 - e)      # overlap weights
## Formule générale : h(e)/e chez les traités, h(e)/(1 - e) chez les non traités
df$watc <- ifelse(df$trt == 1, h.atc / e, h.atc / (1 - e))
df$watm <- ifelse(df$trt == 1, h.atm / e, h.atm / (1 - e))
df$wato <- ifelse(df$trt == 1, h.ato / e, h.ato / (1 - e))
summary(df[, c("watc", "watm", "wato")])

# --- Distribution des poids

noms <- c("wate", "watt", "watc", "watm", "wato")
## Poids maximal, et somme des poids dans chaque groupe (taille de la pseudo-population)
sapply(noms, function(w) c(max = max(df[[w]]),
                           somme.traites = sum(df[[w]][df$trt == 1]),
                           somme.non.traites = sum(df[[w]][df$trt == 0])))

# --- Équilibre

library(cobalt)
bal <- bal.tab(trt ~ age + sexe.f + tabac.f + alcool.f + logbili, data = df,
               binary = "std", weights = c("wate", "watt", "watc", "watm", "wato"),
               un = TRUE)
bal
love.plot(bal, thresholds = 0.1)

# --- Estimation de l'effet

diff10 <- function(w) {
  km.w <- survfit(Surv(time, status) ~ trt, data = df, weights = df[[w]])
  diff(summary(km.w, times = 10)$surv) # survie à 10 ans : traités - non traités
}
res <- sapply(c(ATE = "wate", ATT = "watt", ATC = "watc", ATM = "watm", ATO = "wato"),
              diff10)
round(res, 3)


# ========================================================================
# BONUS (facultatif, à faire chez vous)
# ========================================================================

# --- Intervalle de confiance par bootstrap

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

