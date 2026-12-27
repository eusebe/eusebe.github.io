# ========================================================================
# Script de correction : TP g-methods
# ========================================================================

library(gfoRmula)
library(boot)
library(WeightIt)
library(DTRreg)

## Chargement des donnees (modifier le chemin si besoin)
load("data.RData")


# ========================================================================
# Présentation du TP et chargement des données
# ========================================================================

# --- Chargement des données

load("data.RData")

# --- Contrôle de l'importation

dim(df)
dim(ldf)
## Ou bien
nrow(df)
ncol(df)
nrow(ldf)
ncol(ldf)

length(unique(df$id))
length(unique(ldf$id))

df[df$id %in% 9:11, ]
ldf[ldf$id %in% 9:11, ]


# ========================================================================
# Inspection du DAG
# ========================================================================

# --- Modèle non ajusté

glm(Y ~ A0 + A1 + A2, data = df)

# --- Modèle multivarié

glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)


# ========================================================================
# Estimation par pondération
# ========================================================================

# --- Dénominateur

fitA0_den <- glm(A0 ~ L0, data = df, family = "binomial")
fitA1_den <- glm(A1 ~ A0 + L1, data = df, family = "binomial")
fitA2_den <- glm(A2 ~ A1 + L2, data = df, family = "binomial")

# --- BONUS : Comment faire à partir de la dataframe au format long ldf

df$predA0_den <- predict(fitA0_den, type = "response")
df$predA1_den <- predict(fitA1_den, type = "response")
df$predA2_den <- predict(fitA2_den, type = "response")

# --- BONUS : Comment faire à partir de la dataframe au format long ldf

df$p0_den <- ifelse(df$A0 == 1, df$predA0_den, 1-df$predA0_den)
df$p1_den <- ifelse(df$A1 == 1, df$predA1_den, 1-df$predA1_den)
df$p2_den <- ifelse(df$A2 == 1, df$predA2_den, 1-df$predA2_den)

df$den <- df$p0_den*df$p1_den*df$p2_den

# --- Numérateur

fitA0_num <- glm(A0 ~ 1, data = df, family = "binomial")
fitA1_num <- glm(A1 ~ A0, data = df, family = "binomial")
fitA2_num <- glm(A2 ~ A1, data = df, family = "binomial")

# --- BONUS : Comment faire à partir de la dataframe au format long ldf

df$predA0_num <- predict(fitA0_num, type = "response")
df$predA1_num <- predict(fitA1_num, type = "response")
df$predA2_num <- predict(fitA2_num, type = "response")

# --- BONUS : Comment faire à partir de la dataframe au format long ldf

df$p0_num <- ifelse(df$A0 == 1, df$predA0_num, 1-df$predA0_num)
df$p1_num <- ifelse(df$A1 == 1, df$predA1_num, 1-df$predA1_num)
df$p2_num <- ifelse(df$A2 == 1, df$predA2_num, 1-df$predA2_num)

df$num <- df$p0_num*df$p1_num*df$p2_num

# --- Calcul des poids

df$w <- 1/df$den
df$sw <- df$num/df$den

# --- Distribution des poids

summary(df$w)
summary(df$sw)

# --- Estimation pondérée du MSM

glm(Y ~ A0 + A1 + A2, data = df, weights = w)
glm(Y ~ A0 + A1 + A2, data = df, weights = sw)

# --- BONUS (facultatif, à faire chez vous) -- Pondération avec le package WeightIt

library(WeightIt)
## Modèles du dénominateur
den.list <- list(A0 ~ L0,
                 A1 ~ A0 + L1,
                 A2 ~ A1 + L2)

## Poids non stabilisés (stabilize = FALSE par défaut)
W <- weightitMSM(den.list, data = df, method = "glm")
max(abs(W$weights - df$w))  # écart avec les poids w calculés à la main

## Poids stabilisés : modèles du numérateur identiques à ceux de cette partie
## (A0 ~ 1, A1 ~ A0, A2 ~ A1)
Ws <- weightitMSM(den.list, data = df, method = "glm",
                  stabilize = list(~ 1, ~ A0, ~ A1))
max(abs(Ws$weights - df$sw))  # écart avec les poids sw calculés à la main

## MSM pondéré par les poids stabilisés, avec écarts-types robustes
fit <- glm_weightit(Y ~ A0 + A1 + A2, data = df, weightit = Ws)
summary(fit)


# ========================================================================
# Estimation par g-computation
# ========================================================================

# --- Estimation des différents modèles

modL1 <- glm(L1 ~ A0 + L0, data = df)
modL2 <- glm(L2 ~ A1 + L1 + A0 + L0, data = df)

modY <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)

# --- Simulations à partir des modèles estimés

df000 <- df # Copie carbone de toute la base
df000$A0 <- df000$A1 <- df000$A2 <- 0 # Toutes les expositions à la valeur 0

set.seed(1234) # graine fixée : mêmes erreurs aléatoires (et mêmes résultats) à chaque exécution
df000$L1 <- predict(modL1, newdata = df000) + rnorm(nrow(df), sd = sd(modL1$residuals))
mean(df000$L1) # moyenne de L1 si personne n'avait reçu le traitement au temps 0
mean(df$L1)    # à comparer avec la moyenne de L1 dans la dataframe originale

df000$L2 <- predict(modL2, newdata = df000) + rnorm(nrow(df), sd = sd(modL2$residuals))

df000$Y <- predict(modY, newdata = df000)

mean(df$Y)
mean(df000$Y)

df100 <- df
df100$A0 <- 1
df100$A1 <- df100$A2 <- 0
df100$L1 <- predict(modL1, newdata = df100) + rnorm(nrow(df), sd = sd(modL1$residuals))
df100$L2 <- predict(modL2, newdata = df100) + rnorm(nrow(df), sd = sd(modL2$residuals))
df100$Y <- predict(modY, newdata = df100)
mean(df100$Y)

df010 <- df
df010$A1 <- 1
df010$A0 <- df010$A2 <- 0
df010$L1 <- predict(modL1, newdata = df010) + rnorm(nrow(df), sd = sd(modL1$residuals))
df010$L2 <- predict(modL2, newdata = df010) + rnorm(nrow(df), sd = sd(modL2$residuals))
df010$Y <- predict(modY, newdata = df010)
mean(df010$Y)

df001 <- df 
df001$A2 <- 1
df001$A0 <- df001$A1 <- 0
df001$L1 <- predict(modL1, newdata = df001) + rnorm(nrow(df), sd = sd(modL1$residuals))
df001$L2 <- predict(modL2, newdata = df001) + rnorm(nrow(df), sd = sd(modL2$residuals))
df001$Y <- predict(modY, newdata = df001)
mean(df001$Y)

# --- Comparaison des devenirs contrefactuels

mean(df100$Y) - mean(df000$Y) # traité au temps 0 vs jamais traité
mean(df010$Y) - mean(df000$Y) # traité au temps 1 vs jamais traité
mean(df001$Y) - mean(df000$Y) # traité au temps 2 vs jamais traité

# --- Chargement du package

library(gfoRmula)

# --- Paramètres de la fonction gformula

## Nom de la variable avec l'identifiant de l'individu dans la base au format long
id <- "id"
## Nom de la variable temps
time_name <- "time" 
## Nom des covariables (y compris l'exposition A)
covnames <- c("L", "A") 
## Type de chaque covariable 
covtypes <- c("normal", "binary") 
## --- Extrait de la documentation : 
## The possible "types" are: "binary", "normal", 
## "categorical", "bounded normal", "zero-inflated normal", 
## "truncated normal", "absorbing", "categorical time", and "custom"

## Nom de la variable outcome 
outcome_name <- "Y" 
## Type de l'outcome
outcome_type <- 'continuous_eof' 
## --- Extrait de la documentation : 
## The possible "types" are: "survival", "continuous_eof", and "binary_eof"

## Les modèles utilisés dans la gformula sont ajustés 
## sur toutes les valeurs précédentes (l'historique) des variables 
## => La fonction va créer elle-même des colonnes 
## dont les valeurs sont décalées ("lagged")
## (il n'est pas possible d'indiquer des colonnes déjà créées dans ce but 
## dans la dataframe)
##
## `histvars` liste les variables pour lesquelles il faut créer des décalages
## `histories` la fonction à appliquer pour créer l'historique
histvars <- list(c("A", "L"))
histories <- c(lagged)
## --- Extrait de la documentation : 
## Possible values are lagged, cumavg, lagavg

## Liste des modèles à ajuster pour les variables incluses dans `covnames`
covparams <- list(covmodels = c(
  L ~ lag1_A + lag2_A + lag1_L + lag2_L + as.factor(time), ## modèle pour L
  A ~ lag1_A + lag2_A + L + lag1_L + lag2_L + as.factor(time) ## modèle pour A
  ## => Notez l'utilisation des variables décalées (préfixe 'lag<x>_' 
  ## pour chaque covariable)
))
## Concernant le modèle pour A (qui n'est habituellement pas nécessaire, 
## et que nous n'avons pas utilisé dans l'analyse réalisée sans ce package)
## --- Extrait de la documentation : 
## It is also possible to simulate what would have happened under no intervention, 
## that is if the subjects chose their treatments under the same mechanism as was 
## present in the observational data. 
## For this to be possible, a parametric model for treatment assignment given 
## treatment and confounder history must also be specified.
## Ref : https://journals.sagepub.com/doi/pdf/10.1177/1536867X1201100401
## Section 'Simulating under the observational regime'
## (cf. cours, diapositive "Simuler sans intervention")

## Modèle pour l'outcome
ymodel <- Y ~ A + lag1_A + lag2_A + L + lag1_L + lag2_L

## Liste des variables sur lesquelles une "intervention" va être réalisée
intvars <- list('A', 'A', 'A', 'A', 'A', 'A', 'A')
## Liste des différentes interventions à évaluer
interventions <- list(
  list(c(static, 0, 0, 0)), ## Aucun traitement
  list(c(static, 1, 0, 0)), ## Traitement au premier temps
  list(c(static, 0, 1, 0)), ## etc
  list(c(static, 0, 0, 1)), ## 
  list(c(static, 1, 0, 1)), ## Ajout par rapport à l'analyse sans ce package
  list(c(static, 1, 1, 0)), ## (idem ici, et ligne suivante)
  list(c(static, 1, 1, 1))
)
## Chaines de caractère descriptives des différentes interventions
int_descript <- c("000", "100", "010", "001", "101", "110", "111")

# --- Exécution de la fonction gformula

nsimul <- 10000
res_gformula <- gformula(obs_data = ldf,
                         id = id, time_name = time_name,
                         covnames = covnames, outcome_name = outcome_name,
                         outcome_type = outcome_type, covtypes = covtypes,
                         covparams = covparams, ymodel = ymodel,
                         intvars = intvars, interventions = interventions,
                         int_descript = int_descript, ref_int = 1,
                         histories = histories, histvars = histvars, 
                         nsimul = nsimul, seed = 1234)

# --- Résultats

plot(res_gformula)

cbind("Int. description" = c("Observed", int_descript), res_gformula$result)

# --- Si personne n'avait jamais reçu de traitement [formule], [formule], [formule]

# Modèle pour Y en fonction de tout l'historique (jusqu'au temps 2 ici)
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)

df000 <- df # Copie carbone de toute la base
df000$A0 <- df000$A1 <- df000$A2 <- 0 # Toutes les expositions à la valeur 0
# Prédictions pour Y si personne n'avait été exposé tout au long du suivi
df$Y2 <- predict(mod2, newdata = df000) 

# Modèle pour Y2 en fonction de l'historique jusqu'au temps 1
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)

# Prédictions pour Y2 si personne n'avait été exposé jusqu'au temps 1
df$Y1 <- predict(mod1, newdata = df000)

# Modèle pour Y1 en fonction des données initiales 
# (au temps 0 => on ne peut pas reculer plus !)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
# Prédictions pour Y1 si personne n'avait été exposé au temps 0
df$Y000 <- predict(mod0, newdata = df000)
mean(df$Y000)

# --- Monde contrefactuel : [formule], [formule], [formule]

df100 <- df
df100$A0 <- 1
df100$A1 <- 0
df100$A2 <- 0
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)
df$Y2 <- predict(mod2, newdata = df100)
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)
df$Y1 <- predict(mod1, newdata = df100)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
df$Y100 <- predict(mod0, newdata = df100)
mean(df$Y100)

# --- Monde contrefactuel : [formule], [formule], [formule]

df010 <- df
df010$A0 <- 0
df010$A1 <- 1
df010$A2 <- 0
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)
df$Y2 <- predict(mod2, newdata = df010)
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)
df$Y1 <- predict(mod1, newdata = df010)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
df$Y010 <- predict(mod0, newdata = df010)
mean(df$Y010)

# --- Monde contrefactuel : [formule], [formule], [formule]

df001 <- df
df001$A0 <- 0
df001$A1 <- 0
df001$A2 <- 1
mod2 <- glm(Y ~ A0 + A1 + A2 + L0 + L1 + L2, data = df)
df$Y2 <- predict(mod2, newdata = df001)
mod1 <- glm(Y2 ~ A0 + A1 + L0 + L1, data = df)
df$Y1 <- predict(mod1, newdata = df001)
mod0 <- glm(Y1 ~ A0 + L0, data = df)
df$Y001 <- predict(mod0, newdata = df001)
mean(df$Y001)

# --- Comparaison des devenirs contrefactuels

mean(df$Y100) - mean(df$Y000) # traité au temps 0 vs jamais traité
mean(df$Y010) - mean(df$Y000) # traité au temps 1 vs jamais traité
mean(df$Y001) - mean(df$Y000) # traité au temps 2 vs jamais traité


# ========================================================================
# Estimation par g-estimation
# ========================================================================

# --- Étape 1 : les scores de propension

fitA0 <- glm(A0 ~ L0, data = df, family = "binomial")
fitA1 <- glm(A1 ~ A0 + L1, data = df, family = "binomial")
fitA2 <- glm(A2 ~ A1 + L2, data = df, family = "binomial")
df$P0 <- predict(fitA0, type = "response")
df$P1 <- predict(fitA1, type = "response")
df$P2 <- predict(fitA2, type = "response")
summary(df[, c("P0", "P1", "P2")])

# --- Étape 2 : l'effet de [formule] (dernier temps)

mod2 <- lm(Y ~ A2 + P2 + A0 + A1 + L0 + L1 + L2, data = df)
psi2 <- coef(mod2)["A2"]
psi2

# --- Du test à une formule

sum((df$A2 - df$P2) * df$Y) / sum((df$A2 - df$P2) * df$A2)

# --- Étape 3 : retirer l'effet de [formule]

df$H1 <- df$Y - psi2 * df$A2

# --- Étape 4 : l'effet de [formule]

mod1 <- lm(H1 ~ A1 + P1 + A0 + L0 + L1, data = df)
psi1 <- coef(mod1)["A1"]
psi1
df$H0 <- df$H1 - psi1 * df$A1

# --- Étape 5 : l'effet de [formule]

mod0 <- lm(H0 ~ A0 + P0 + L0, data = df)
psi0 <- coef(mod0)["A0"]
psi0
df$Hm1 <- df$H0 - psi0 * df$A0

# --- Étape 6 : le devenir sans aucune exposition

mean(df$Hm1)

# --- Vérification : le pronostic retrouvé est équilibré

## Le devenir observé Y est associé à A2, sachant le passé (effet de A2)
round(summary(glm(A2 ~ A1 + L2 + Y, data = df, family = "binomial"))$coef, 3)
## Le pronostic retrouvé Hm1 ne l'est plus
round(summary(glm(A2 ~ A1 + L2 + Hm1, data = df, family = "binomial"))$coef, 3)

# --- BONUS (facultatif, à faire chez vous) -- Intervalles de confiance par bootstrap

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

est <- boot.res$t0                 # estimations dans l'échantillon d'origine
se <- apply(boot.res$t, 2, sd)     # écarts-types bootstrap
ic <- cbind(estimation = est, borne.inf = est - 1.96 * se, borne.sup = est + 1.96 * se)
rownames(ic) <- c("alpha", "psi0", "psi1", "psi2")
round(ic, 3)

# --- BONUS (facultatif, à faire chez vous) -- Double robustesse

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

# --- BONUS (facultatif, à faire chez vous) -- g-estimation avec le package DTRreg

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

