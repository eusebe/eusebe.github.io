# ========================================================================
# Script de correction : TP émulation d'essai cible
# ========================================================================

library(survival)
library(dplyr)
library(splines)

## Chargement des donnees (modifier le chemin si besoin)
df <- read.csv("df.csv")


# ========================================================================
# Présentation du TP et chargement des données
# ========================================================================

# --- Chargement des packages et des données

library(survival)
df <- read.csv("df.csv")

# --- Contrôle de l'importation

dim(df)
## Ou bien
nrow(df)
ncol(df)

length(unique(df$id))

sum(df$D)

df[df$id %in% 1:5, ]


# ========================================================================
# Impact du traitement initial
# ========================================================================

# --- Création des variables [formule] et [formule]

df$A0 <- ave(df$A, df$id, FUN = function(x) x[1])
df$L0 <- ave(df$L, df$id, FUN = function(x) x[1])
head(df)

## Variante (Avec dplyr), non executee :
# library(dplyr)
# df <- df %>% 
#   group_by(id) %>% 
#   mutate(A0 = first(A), L0 = first(L))
# head(df)

# --- Analyse non ajustée

km.unwt <- survfit(Surv(T.start, T.stop, D) ~ A0, data = df)

plot(km.unwt, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, main = "Analyse non ajustée")
legend(x = "bottomleft", c("a0=0", "a0=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")

## Survie au temps 3 dans chaque groupe
summary(km.unwt, times = 3) 
## Différence de survie
diff(summary(km.unwt, times = 3)$surv)

# --- Analyse pondérée

## Modèle de propension (à partir des données de la visite 0)
mod.treat <- glm(A0 ~ X + L0, data = df[df$T.start == 0, ], family = "binomial")

## NB : df[df$T.start == 0, ] permet de sélectionner uniquement les lignes 
## correspondant à la première visite
## NB : les variables 'T.start' et 'visit' sont identiques

## Probabilité de traitement prédite par le modèle pour chaque individu
df$ps <- predict(mod.treat, newdata = df, type = "response")

## Poids (1/ps si A0 = 1, 1/(1-ps) si A0 = 0)
df$iptw <- (df$A0 == 1)/df$ps + (df$A0 == 0)/(1 - df$ps)
## Ou bien (code équivalent)
## df$iptw <- ifelse(df$A0 == 1, 1/df$ps, 1/(1-df$ps))

head(df)

km.iptw <- survfit(Surv(T.start, T.stop, D) ~ A0, data = df, weights = iptw)

plot(km.iptw, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse pondérée sur le score de propension")
legend(x = "bottomleft", c("a0=0", "a0=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")

## Survie au temps 3 dans chaque groupe
summary(km.iptw, times = 3) 
## Différence de survie
diff(summary(km.iptw, times = 3)$surv)

# --- BONUS (facultatif, à faire chez vous)

df$censored <- ave(df$D, df$id, FUN = function(x) {
  ifelse(cumsum(x) == rep(0, length(x)), c(rep(0, length(x)-1), 1), rep(0, length(x)))
})
df$censored <-ifelse(df$T.stop == 3 & df$D == 0, 0, df$censored)
head(df)

cwfit <- glm(censored ~ as.factor(T.start) + A + X + L, family = "binomial", data = df)

## NB : Dans la littérature, ce modèle de régression logistique estimée 
## à partir d'une base de données au format 'long' et incluant le temps 
## de visite comme une covariable s'appelle une régression logistique poolée

## Prédiction des probabilité de censure à chaque temps
cprob <- predict(cwfit, newdata = df, type = "response")
## Estimation des poids 
df$ipcw <- 1/(1-cprob)
df$ipcw <- ave(df$ipcw, df$id, FUN = cumprod)

## Poids combiné
df$comb.wt <- df$ipcw*df$iptw

## Analyse de Kaplan-Meier
km.wt <- survfit(Surv(T.start, T.stop, D) ~ A0, data = df, weights = comb.wt)
plot(km.wt, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, main = "Analyse pondérée IPTW x IPCW")
legend(x = "bottomleft", c("a0=0", "a0=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.wt, times = 3)
## Différence de survie
diff(summary(km.wt, times = 3)$surv)

# --- BONUS 2 (facultatif, à faire chez vous)

df.split <- survSplit(Surv(T.start, T.stop,D) ~ ., data = df, cut = seq(0, 3, 0.1))
df.split$censored <- ave(df.split$D, df.split$id, FUN = function(x){
  ifelse(cumsum(x)==rep(0, length(x)), c(rep(0, length(x)-1), 1), rep(0, length(x)))
})
df.split$censored <- ifelse(df.split$T.stop == 3 & df.split$D == 0, 0, df.split$censored)
head(df.split)

library(splines) ## pour la fonction 'ns()'
cwfit2 <- glm(censored ~ ns(T.start, df = 4) + A + X + L, family = "binomial", 
              data = df.split)
cprob2 <- predict(cwfit2, newdata = df.split, type = "response")

df.split$ipcw <- 1/(1-cprob2)
df.split$ipcw <- ave(df.split$ipcw, df.split$id, FUN = cumprod)

df.split$comb.wt <- df.split$ipcw*df.split$iptw

km.wt2 <- survfit(Surv(T.start,T.stop,D) ~ A0, data = df.split, weights = comb.wt)
plot(km.wt2, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse pondérée IPTW x IPCW")
legend(x = "bottomleft", c("a0=0", "a0=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.wt2, times = 3)
## Différence de survie
diff(summary(km.wt2, times = 3)$surv)


# ========================================================================
# Comparaison de la stratégie 'traitement à toutes les visites' versus la stratégie 'traitement à aucune visite'
# ========================================================================

# --- Application de l'approche combinant IPCW et IPTW

df.1 <- df[df$A0 == 1, ]
df.0 <- df[df$A0 == 0, ]
head(df.1)
head(df.0)

## Somme cumulée du statut de traitement A = 1
df.1$cumsumA <- ave(df.1$A == 1, df.1$id, FUN = cumsum)

## Variable indicatrice de la déviation au statut de traitement A=1
df.1$switchA <- ifelse(df.1$cumsumA == df.1$T.start+1, 0, 1)
## NB : Si le traitement A est pris à toutes les visites, 
## alors `cumsumA` doit être égale à T.start+1

## Somme cumulée de la variable indicatrice de déviation
df.1$switchA <- ave(df.1$switchA, df.1$id, FUN = cumsum)

## Suppression des individus chez qui switchA > 1
df.1<-df.1[df.1$switchA<=1, ]
## NB : Car nous n'avons besoin que des lignes où switchA=0 ou 1 
## pour estimer les poids de censure artificielle dans la suite.

head(df.1)

## Variante (Avec dplyr), non executee :
# library(dplyr)
# 
# df.1 <- df.1 %>% 
#   group_by(id) %>%
#   mutate(
#     cumsumA = cumsum(A == 1), ## Somme cumulée du statut de traitement A = 1
#     switchA = if_else(cumsumA == T.start+1, 0, 1), ## Variable indicatrice de  
#                                                    ## la déviation au statut 
#                                                    ## de traitement A=1
#     ## NB : Si le traitement A est pris à toutes les visites, 
#     ## alors `cumsumA` doit être égale à T.start+1
#     switchA = cumsum(switchA) ## Somme cumulée de la variable indicatrice 
#                               ## de déviation
#   ) %>%
#   filter(switchA <= 1) ## Suppression des individus chez qui switchA > 1
# 
# head(df.1)

## Somme cumulée du statut de traitement A = 0
df.0$cumsumA <- ave(df.0$A == 0, df.0$id, FUN = cumsum)

## Variable indicatrice de la déviation au statut de traitement A=0
df.0$switchA <- ifelse(df.0$cumsumA == df.0$T.start+1, 0, 1)
## NB : Si le traitement A n'est jamais pris à toutes les visites, 
## alors `cumsumA` doit être égale à T.start+1

## Somme cumulée de la variable indicatrice de déviation
df.0$switchA <- ave(df.0$switchA, df.0$id, FUN = cumsum)

## Suppression des individus chez qui switchA > 1
df.0<-df.0[df.0$switchA<=1, ]
## NB : Car nous n'avons besoin que des lignes où switchA=0 ou 1 
## pour estimer les poids de censure artificielle dans la suite.

head(df.0)

## Variante (Avec dplyr), non executee :
# df.0 <- df.0 %>% 
#   group_by(id) %>%
#   mutate(
#     cumsumA = cumsum(A == 0), ## Somme cumulée du statut de traitement A = 0
#     switchA = if_else(cumsumA == T.start+1, 0, 1), ## Variable indicatrice de 
#                                                    ## la déviation au statut 
#                                                    ## de traitement A=0
#     ## NB : Si le traitement A n'est jamais pris à toutes les visites, 
#     ## alors `cumsumA` doit être égale à T.start+1
#     switchA = cumsum(switchA) ## Somme cumulée de la variable indicatrice
#                               ## de déviation
#   ) %>%
#   filter(switchA <= 1) ## Suppression des individus chez qui switchA > 1
# 
# head(df.0)

## Modèle logistique sur la probabilité de dévier au traitement initial A=1
wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial",
                      data = df.1)
## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier)
df.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", newdata = df.1)

df.1 <- df.1[df.1$switchA == 0, ]

## Variante (Avec dplyr), non executee :
# df.1 <- df.1 %>%
#   filter(switchA == 0)

df.1$wt <- 1/df.1$wt.denom
df.1$wt <- ave(df.1$wt, df.1$id, FUN = cumprod)

## Variante (Avec dplyr), non executee :
# df.1 <- df.1 %>% 
#   group_by(id) %>%
#   mutate(wt = cumprod(1/wt.denom))

## Modèle logistique sur la probabilité de dévier au traitement initial A=0
wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = df.0)
## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier)
df.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", newdata = df.0)
df.0 <- df.0[df.0$switchA == 0, ]
df.0$wt <- 1/df.0$wt.denom
df.0$wt <- ave(df.0$wt, df.0$id, FUN = cumprod)

## Empilement des deux data.frames
dfpp <- rbind(df.1, df.0)

## Variante (Avec dplyr), non executee :
# ## Modèle logistique sur la probabilité de dévier au traitement initial A=0
# wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
#                       data = df.0)
# ## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier)
# df.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", newdata = df.0)
# df.0 <- df.0 %>%
#   filter(switchA == 0)
# df.0 <- df.0 %>% 
#   group_by(id) %>%
#   mutate(wt = cumprod(1/wt.denom))
# 
# ## Empilement des deux data.frames
# dfpp <- rbind(df.1, df.0)

km.dfpp <- survfit(Surv(T.start, T.stop, D) ~ A0, data = dfpp, weights = wt)
plot(km.dfpp, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse en analogue PP \n IPCW")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.dfpp, times = 3) 
## Différence de survie
diff(summary(km.dfpp, times = 3)$surv)

## Poids combiné
dfpp$comb.wt <- dfpp$iptw*dfpp$wt

km.dfpp2 <- survfit(Surv(T.start, T.stop, D) ~ A0, data = dfpp, weights = comb.wt)
plot(km.dfpp2, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse en analogue PP \n IPCW x IPTW")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.dfpp2, times = 3) 
## Différence de survie
diff(summary(km.dfpp2, times = 3)$surv)

# --- Application de l'approche clonage-censure-pondération

clone.1 <- df
clone.1$Atheo <- 1
clone.0 <- df
clone.0$Atheo <- 0

## Somme cumulée du statut de traitement A = 1
clone.1$cumsumA <- ave(clone.1$A == 1, clone.1$id, FUN = cumsum)

## Variable indicatrice de la déviation au statut de traitement A=1
clone.1$switchA <- ifelse(clone.1$cumsumA == clone.1$T.start+1, 0, 1)
## NB : Si le traitement A est pris à toutes les visites, 
## alors `cumsumA` doit être égale à T.start+1

## Somme cumulée de la variable indicatrice de déviation
clone.1$switchA <- ave(clone.1$switchA, clone.1$id, FUN = cumsum)

## Suppression des individus chez qui switchA > 1
clone.1<-clone.1[clone.1$switchA<=1, ]
## NB : Car nous n'avons besoin que des lignes où switchA=0 ou 1 
## pour estimer les poids de censure artificielle dans la suite.

head(clone.1)

## Variante (Avec dplyr), non executee :
# library(dplyr)
# 
# clone.1 <- clone.1 %>% 
#   group_by(id) %>%
#   mutate(
#     cumsumA = cumsum(A == 1), ## Somme cumulée du statut de traitement A = 1
#     switchA = if_else(cumsumA == T.start+1, 0, 1), ## Variable indicatrice de 
#                                                    ## la déviation au statut 
#                                                    ## de traitement A=1
#     ## NB : Si le traitement A est pris à toutes les visites, 
#     ## alors `cumsumA` doit être égale à T.start+1
#     switchA = cumsum(switchA) ## Somme cumulée de la variable indicatrice 
#                               ## de déviation
#   ) %>%
#   filter(switchA <= 1) ## Suppression des individus chez qui switchA > 1
# 
# head(clone.1)

## Somme cumulée du statut de traitement A = 0
clone.0$cumsumA <- ave(clone.0$A == 0, clone.0$id, FUN = cumsum)

## Variable indicatrice de la déviation au statut de traitement A=0
clone.0$switchA <- ifelse(clone.0$cumsumA == clone.0$T.start+1, 0, 1)
## NB : Si le traitement A n'est jamais pris à toutes les visites, 
## alors `cumsumA` doit être égale à T.start+1

## Somme cumulée de la variable indicatrice de déviation
clone.0$switchA <- ave(clone.0$switchA, clone.0$id, FUN = cumsum)

## Suppression des individus chez qui switchA > 1
clone.0<-clone.0[clone.0$switchA<=1, ]
## NB : Car nous n'avons besoin que des lignes où switchA=0 ou 1 
## pour estimer les poids de censure artificielle dans la suite.

head(clone.0)

## Variante (Avec dplyr), non executee :
# clone.0 <- clone.0 %>% 
#   group_by(id) %>%
#   mutate(
#     cumsumA = cumsum(A == 0), ## Somme cumulée du statut de traitement A = 0
#     switchA = if_else(cumsumA == T.start+1, 0, 1), ## Variable indicatrice de 
#                                                    ## la déviation au statut 
#                                                    ## de traitement A=0
#     ## NB : Si le traitement A n'est jamais pris à toutes les visites, 
#     ## alors `cumsumA` doit être égale à T.start+1
#     switchA = cumsum(switchA) ## Somme cumulée de la variable indicatrice 
#                               ## de déviation
#   ) %>%
#   filter(switchA <= 1) ## Suppression des individus chez qui switchA > 1
# 
# head(clone.0)

## Modèle logistique sur la probabilité de dévier au traitement initial A=1
wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial",
                      data = clone.1)
## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier)
clone.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", newdata = clone.1)

clone.1 <- clone.1[clone.1$switchA == 0, ]

## Variante (Avec dplyr), non executee :
# clone.1 <- clone.1 %>%
#   filter(switchA == 0)

clone.1$wt <- 1/clone.1$wt.denom
clone.1$wt <- ave(clone.1$wt, clone.1$id, FUN = cumprod)

## Variante (Avec dplyr), non executee :
# clone.1 <- clone.1 %>% 
#   group_by(id) %>%
#   mutate(wt = cumprod(1/wt.denom))

## Modèle logistique sur la probabilité de dévier au traitement initial A=0
wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = clone.0)
## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier)
clone.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", newdata = clone.0)
clone.0 <- clone.0[clone.0$switchA == 0, ]
clone.0$wt <- 1/clone.0$wt.denom
clone.0$wt <- ave(clone.0$wt, clone.0$id, FUN = cumprod)

## Empilement des deux data.frames
clonepp <- rbind(clone.1, clone.0)

## Variante (Avec dplyr), non executee :
# ## Modèle logistique sur la probabilité de dévier au traitement initial A=0
# wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
#                       data = clone.0)
# ## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier)
# clone.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", newdata = clone.0)
# clone.0 <- clone.0 %>%
#   filter(switchA == 0)
# clone.0 <- clone.0 %>% 
#   group_by(id) %>%
#   mutate(wt = cumprod(1/wt.denom))
# 
# ## Empilement des deux data.frames
# clonepp <- rbind(clone.1, clone.0)

km.clonepp <- survfit(Surv(T.start, T.stop, D) ~ Atheo, data = clonepp, weights = wt)
plot(km.clonepp, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE,
     main = "Analyse en analogue PP \n Clonage-censure-pondération")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.clonepp, times = 3) 
## Différence de survie
diff(summary(km.clonepp, times = 3)$surv)

# --- BONUS (facultatif, à faire chez vous)

## 1) estimation des poids IPCW tenant compte de la censure informative "standard", même code que dans la partie précédente
## NB : la pondération iptw a déjà été estimée, variable iptw
df.split <- survSplit(Surv(T.start, T.stop,D) ~ ., data = df, cut = seq(0, 3, 0.1))
df.split$censored <- ave(df.split$D, df.split$id, FUN = function(x){
  ifelse(cumsum(x)==rep(0, length(x)), c(rep(0, length(x)-1), 1), rep(0, length(x)))
})
df.split$censored <- ifelse(df.split$T.stop == 3 & df.split$D == 0, 
                            0, df.split$censored)

library(splines) ## fonction 'ns()'
cwfit2 <- glm(censored ~ ns(T.start, df = 4) + A + X + L, family = "binomial", 
              data = df.split)
cprob2 <- predict(cwfit2, df.split, type = "response")

df.split$ipcw <- 1/(1-cprob2)
df.split$ipcw <- ave(df.split$ipcw, df.split$id, FUN = cumprod) # ipcw : pondération 
                                                                # de censure "standard"

df.split$comb.wt <- df.split$ipcw*df.split$iptw

## 2) application de l'approche combinant iptw et ipcw 
df.split.1 <- df.split[df.split$A0 == 1, ]
df.split.0 <- df.split[df.split$A0 == 0, ]

df.split.1$cumsumA <- ave(df.split.1$A == 1, df.split.1$id, FUN = cumsum)
df.split.1$rownum <- ave(rep(1, nrow(df.split.1)), df.split.1$id, FUN = cumsum)
df.split.1$switchA <- ifelse(df.split.1$cumsumA == df.split.1$rownum, 0, 1)
df.split.1$switchA <- ave(df.split.1$switchA, df.split.1$id, FUN = cumsum)
df.split.1<-df.split.1[df.split.1$switchA<=1, ]

df.split.0$cumsumA <- ave(df.split.0$A == 0, df.split.0$id, FUN = cumsum)
df.split.0$rownum <- ave(rep(1, nrow(df.split.0)), df.split.0$id, FUN = cumsum)
df.split.0$switchA <- ifelse(df.split.0$cumsumA == df.split.0$rownum, 0, 1)
df.split.0$switchA <- ave(df.split.0$switchA, df.split.0$id, FUN = cumsum)
df.split.0<-df.split.0[df.split.0$switchA<=1, ]

wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = df.split.1)
df.split.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", 
                                   newdata = df.split.1)
df.split.1 <- df.split.1[df.split.1$switchA == 0, ]
df.split.1$wt <- 1/df.split.1$wt.denom
df.split.1$wt <- ave(df.split.1$wt, df.split.1$id, FUN = cumprod)

wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = df.split.0)
df.split.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", 
                                   newdata = df.split.0)
df.split.0 <- df.split.0[df.split.0$switchA == 0, ]
df.split.0$wt <- 1/df.split.0$wt.denom
df.split.0$wt <- ave(df.split.0$wt, df.split.0$id, FUN = cumprod)

dfpp.split <- rbind(df.split.1, df.split.0)
dfpp.split$comb.wt <- dfpp.split$ipcw*dfpp.split$iptw*dfpp.split$wt

km.dfpp.split <- survfit(Surv(T.start,T.stop,D) ~ A0, data = dfpp.split, 
                         weights = comb.wt)
plot(km.dfpp.split, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse en analogue PP \n IPCW (standard et artificielle) x IPTW")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.dfpp.split, times = 3)
## Différence de survie
diff(summary(km.dfpp.split, times = 3)$surv)

## Application de l'approche clonage-censure-pondération
## NB : la pondération iptw a déjà été estimé, variable iptw
## NB : la pondération ipcw pour la prise en compte de la censure standard a déjà été estimée, variable ipcw

clone.split.1 <- df.split
clone.split.0 <- df.split

clone.split.1$cumsumA <- ave(clone.split.1$A == 1, clone.split.1$id, FUN = cumsum)
clone.split.1$rownum <- ave(rep(1, nrow(clone.split.1)), clone.split.1$id, FUN = cumsum)
clone.split.1$switchA <- ifelse(clone.split.1$cumsumA == clone.split.1$rownum, 0, 1)
clone.split.1$switchA <- ave(clone.split.1$switchA, clone.split.1$id, FUN = cumsum)
clone.split.1<-clone.split.1[clone.split.1$switchA<=1, ]

clone.split.0$cumsumA <- ave(clone.split.0$A == 0, clone.split.0$id, FUN = cumsum)
clone.split.0$rownum <- ave(rep(1, nrow(clone.split.0)), clone.split.0$id, FUN = cumsum)
clone.split.0$switchA <- ifelse(clone.split.0$cumsumA == clone.split.0$rownum, 0, 1)
clone.split.0$switchA <- ave(clone.split.0$switchA, clone.split.0$id, FUN = cumsum)
clone.split.0<-clone.split.0[clone.split.0$switchA<=1, ]

wt.mod.denom.1 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = clone.split.1)
clone.split.1$wt.denom <- 1 - predict(wt.mod.denom.1, type = "response", 
                                      newdata = clone.split.1)
clone.split.1 <- clone.split.1[clone.split.1$switchA == 0, ]
clone.split.1$wt <- 1/clone.split.1$wt.denom
clone.split.1$wt <- ave(clone.split.1$wt, clone.split.1$id, FUN = cumprod)

wt.mod.denom.0 <- glm(switchA ~ as.factor(T.start) + X + L, family = "binomial", 
                      data = clone.split.0)
clone.split.0$wt.denom <- 1 - predict(wt.mod.denom.0, type = "response", 
                                      newdata = clone.split.0)
clone.split.0 <- clone.split.0[clone.split.0$switchA == 0, ]
clone.split.0$wt <- 1/clone.split.0$wt.denom
clone.split.0$wt <- ave(clone.split.0$wt, clone.split.0$id, FUN = cumprod)

clonepp.split <- rbind(clone.split.1, clone.split.0)
clonepp.split$comb.wt <- clonepp.split$ipcw*clonepp.split$wt

km.clonepp.split <- survfit(Surv(T.start,T.stop,D) ~ A0, data = clonepp.split, 
                            weights = comb.wt)
plot(km.clonepp.split, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE,
     main = "Analyse en analogue PP 
     Clonage-censure-pondération (standard et artificielle)")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.clonepp.split, times = 3)
## Différence de survie
diff(summary(km.clonepp.split, times = 3)$surv)

# --- BONUS (facultatif, à faire chez vous)

## Copie de la base (pour ne pas modifier df)
dfmsm <- df
## Traitement à la visite précédente (0 à la première visite)
dfmsm$Alag <- ave(dfmsm$A, dfmsm$id, FUN = function(x) c(0, x[-length(x)]))
## Modèle logistique sur la probabilité de traitement
wt.mod.denom <- glm(A ~ as.factor(T.start) + Alag + X + L, family = "binomial",
                    data = dfmsm)
## Probabilité de traitement et poids
dfmsm$predA.denom <- predict(wt.mod.denom, type = "response", newdata = dfmsm)
dfmsm$p.denom <- ifelse(dfmsm$A == 1, dfmsm$predA.denom, 1 - dfmsm$predA.denom)
dfmsm$pcum.denom <- ave(dfmsm$p.denom, dfmsm$id, FUN = cumprod)
dfmsm$wt <- 1/dfmsm$pcum.denom
## Modèle de Cox pondéré
mod <- coxph(Surv(T.start, T.stop, D) ~ A, data = dfmsm, weights = wt)
## Estimation des probabilités de survie à partir de la fonction de risque cumulé
cumhaz <- basehaz(mod, centered = FALSE) ## Risque de base
fcumhaz <- with(cumhaz, stepfun(time, c(0, hazard))) ## Fonction de risque cumulé
tau <- seq(0, 3, 0.01) ## Temps où on veut obtenir une estimation
coefs <- mod$coefficients ## Coefficient du modèle de Cox
surv1 <- exp(-exp(coefs["A"]*1)*fcumhaz(tau)) ## Probabilités de survie si tjs traité
surv0 <- exp(-exp(coefs["A"]*0)*fcumhaz(tau)) ## Probabilités de survie si jamais traité
## Survie au temps 3 dans chaque groupe
c(surv0[tau == 3], surv1[tau == 3])
diff(c(surv0[tau == 3], surv1[tau == 3]))
## Comparaison avec les courbes obtenues par clonage-censure-pondération
plot(km.clonepp, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue"), lwd = 2, conf.int = FALSE)
lines(tau, surv1, col = "blue", lwd = 2, lty = 2)
lines(tau, surv0, col = "red", lwd = 2, lty = 2)
legend(x = "bottomleft", c("Clonage-censure-pondération", "MSM estimé par pondération"),
       lty = 1:2, lwd = 2, bty = "n")


# ========================================================================
# Comparaison de la stratégie 'traitement à au moins une visite' versus la stratégie 'traitement à aucune visite'
# ========================================================================

# --- Application de l'approche clonage-censure-pondération

clone.2 <- df
clone.2$Atheo <- 2

## Somme cumulée du statut de traitement A = 1
clone.2$cumsumA <- ave(clone.2$A == 1, clone.2$id, FUN = cumsum)

## Variable indicatrice de la déviation 
clone.2$switchA <- ifelse(clone.2$cumsumA == 0 & clone.2$T.start == 2, 1, 0)
## NB : Si le traitement A n'a jamais été pris jusqu'à la troisième visite 
## (cumsumA = 0 & T.start = 2) alors le clone a dévié de la stratégie. 
## Cette déviation ne peut pas survenir avant la troisième visite. 

## Somme cumulée de la variable indicatrice de déviation
clone.2$switchA <- ave(clone.2$switchA, clone.2$id, FUN = cumsum)
## NB : étape similaire à celle réalisée dans la partie 2 du TP, mais inutile 
## ici en réalité (car la déviation ne peut survenir qu'à la dernière visite)

## Suppression des individus chez qui switchA > 1
clone.2<-clone.2[clone.2$switchA<=1, ]
## NB : Car nous n'avons besoin que des lignes où switchA=0 ou 1 
## pour estimer les poids de censure artificielle dans la suite.

head(clone.2)

## Variante (Avec dplyr), non executee :
# library(dplyr)
# 
# clone.2 <- clone.2 %>% 
#   group_by(id) %>%
#   mutate(
#     cumsumA = cumsum(A == 1), ## Somme cumulée du statut de traitement A = 1
#     switchA = if_else(cumsumA == 0 & T.start == 2, 1, 0), ## Variable indicatrice 
#     ## de la déviation
#     ## NB : étape similaire à celle réalisée dans la partie 2 du TP, mais inutile
#     ## ici en réalité(car la déviation ne peut survenir qu'à la dernière visite)
#     switchA = cumsum(switchA) ## Somme cumulée de la variable indicatrice de déviation
#     ## NB : étape similaire à celle réalisée dans la partie 2 du TP, mais inutile
#     ## ici en réalité(car la déviation ne peut survenir qu'à la dernière visite)
#   ) %>%
#   filter(switchA <= 1) ## Suppression des individus chez qui switchA > 1
# 
# head(clone.2)

## Modèle logistique sur la probabilité de dévier de la stratégie
## "au moins une fois", estimé à la seule visite où la déviation est possible
wt.mod.denom.2 <- glm(switchA ~ X + L, family = "binomial",
                      data = clone.2[clone.2$T.start == 2, ])
## Probabilité de ne pas dévier (complémentaire de la probabilité de dévier),
## égale à 1 aux visites 0 et 1
clone.2$wt.denom <- ifelse(clone.2$T.start == 2,
                           1 - predict(wt.mod.denom.2, type = "response", newdata = clone.2),
                           1)

clone.2 <- clone.2[clone.2$switchA == 0, ]

## Variante (Avec dplyr), non executee :
# clone.2 <- clone.2 %>%
#   filter(switchA == 0)

clone.2$wt <- 1/clone.2$wt.denom
clone.2$wt <- ave(clone.2$wt, clone.2$id, FUN = cumprod)

## Variante (Avec dplyr), non executee :
# clone.2 <- clone.2 %>% 
#   group_by(id) %>%
#   mutate(wt = cumprod(1/wt.denom))

## Empilement des trois data.frames
cloneall <- rbind(clone.2, clone.1, clone.0)

km.cloneall <- survfit(Surv(T.start, T.stop, D) ~ Atheo, data = cloneall, weights = wt)
plot(km.cloneall, xlab = "Temps (années)", ylab = "Probabilité de survie",
     col = c("red", "blue", "deepskyblue"), lwd = 2, conf.int = FALSE, 
     main = "Analyse en analogue PP + traitement au moins une fois
     Clonage-censure-pondération")
legend(x = "bottomleft", c("a0=a1=a2=0", "a0=a1=a2=1", "a0=1|a1=1|a2=1"),
       col = c("red", "blue", "deepskyblue"), lty = 1, lwd = 2, bty = "n")
## Survie au temps 3 dans chaque groupe
summary(km.cloneall, times = 3) 
## Différence de survie entre "a0=a1=a2=0" et "a0=1|a1=1|a2=1"
diff(summary(km.cloneall, times = 3)$surv[c(1, 3)])


# ========================================================================
# Séquence d'essais imbriqués : initier le traitement versus ne pas (encore) l'initier
# ========================================================================

# --- Création des essais séquentiels émulés

dft0 <- df
dft0$A0 <- ave(dft0$A, dft0$id, FUN = function(x) x[1]) # exposition à la 1ère visite
dft0$L0 <- ave(dft0$L, dft0$id, FUN = function(x) x[1]) # L à la 1ère visite
dft0$trial <- 0
head(dft0)

## Variante (Avec dplyr), non executee :
# library(dplyr)
# dft0 <- df %>%
#   group_by(id) %>%
#   mutate(A0 = first(A), L0 = first(L), trial = 0) %>%
#   ungroup() %>%
#   as.data.frame()
# head(dft0)

idt0 <- unique(dft0$id[dft0$A0 == 0]) # individus non exposés au début de l'essai 0
dft1 <- df[df$visit != 0 &            # suppression de la première visite
             df$id %in% idt0, ]       # + sélection des individus non exposés
dft1$A0 <- ave(dft1$A, dft1$id, FUN = function(x) x[1]) # exposition à la 2ème visite
dft1$L0 <- ave(dft1$L, dft1$id, FUN = function(x) x[1]) # L à la 2ème visite
dft1$T.start <- dft1$T.start - 1 # le temps est mesuré depuis la visite 1
dft1$T.stop <- dft1$T.stop - 1   # (le début de cet essai)
dft1$trial <- 1
head(dft1)

## Variante (Avec dplyr), non executee :
# dft1 <- df %>%
#   filter(id %in% unique(dft0$id[dft0$A0 == 0]) & visit != 0) %>%
#   group_by(id) %>%
#   mutate(A0 = first(A), L0 = first(L),
#          T.start = T.start - 1, T.stop = T.stop - 1, trial = 1) %>%
#   ungroup() %>%
#   as.data.frame()
# head(dft1)

idt1 <- unique(dft1$id[dft1$A0 == 0]) # individus non exposés au début de l'essai 1
dft2 <- df[df$visit >= 2 &            # suppression des deux premières visites
             df$id %in% idt1, ]       # + sélection des individus non exposés
dft2$A0 <- ave(dft2$A, dft2$id, FUN = function(x) x[1]) # exposition à la 3ème visite
dft2$L0 <- ave(dft2$L, dft2$id, FUN = function(x) x[1]) # L à la 3ème visite
dft2$T.start <- dft2$T.start - 2 # le temps est mesuré depuis la visite 2
dft2$T.stop <- dft2$T.stop - 2   # (le début de cet essai)
dft2$trial <- 2
head(dft2)

## Variante (Avec dplyr), non executee :
# dft2 <- df %>%
#   filter(id %in% unique(dft1$id[dft1$A0 == 0]) & visit >= 2) %>%
#   group_by(id) %>%
#   mutate(A0 = first(A), L0 = first(L),
#          T.start = T.start - 2, T.stop = T.stop - 2, trial = 2) %>%
#   ungroup() %>%
#   as.data.frame()
# head(dft2)

dfpool <- rbind(dft0, dft1, dft2)
dfpool[dfpool$id %in% c(17, 91, 9), ]

debut <- dfpool[dfpool$T.start == 0, ] # une ligne par individu et par essai
## Effectifs par essai, selon le traitement initié au début de l'essai
addmargins(table(essai = debut$trial, A0 = debut$A0))
## Nombre d'individus distincts
length(unique(debut$id))

# --- Modèle de Cox sur les essais empilés

mod <- coxph(Surv(T.start, T.stop, D) ~ A0 + L0 + X + strata(trial),
             data = dfpool, cluster = id)
summary(mod)

# --- Courbes de survie marginales

## Risque de base cumulé de l'essai 0, sous forme de fonction du temps
H <- basehaz(mod, centered = FALSE)
H0 <- H[H$strata == "trial=0", ]
fH0 <- stepfun(H0$time, c(0, H0$hazard))

## Individus de la population cible (essai 0, une ligne par individu)
cible <- dfpool[dfpool$trial == 0 & dfpool$T.start == 0, ]

## Prédiction linéaire sans le traitement, pour chaque individu
b <- coef(mod)
lp <- b["L0"] * cible$L0 + b["X"] * cible$X

## Moyenne des probabilités de survie prédites, à chaque temps
tau <- seq(0, 3, 0.01)
surv1 <- sapply(tau, function(t) mean(exp(-fH0(t) * exp(b["A0"] + lp))))
surv0 <- sapply(tau, function(t) mean(exp(-fH0(t) * exp(lp))))

plot(tau, surv0, type = "s", col = "red", lwd = 2, ylim = c(0, 1),
     xlab = "Temps depuis le début de l'essai (années)", ylab = "Probabilité de survie",
     main = "Séquence d'essais, analogue ITT")
lines(tau, surv1, type = "s", col = "blue", lwd = 2)
legend(x = "bottomleft", c("ak=0", "ak=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")

## Survie à 3 ans dans chaque groupe
c(surv0[tau == 3], surv1[tau == 3])
## Différence de survie
surv1[tau == 3] - surv0[tau == 3]

# --- Comparaison avec l'essai unique de la partie 1

## Modèle de Cox estimé avec le seul essai 0
mod0 <- coxph(Surv(T.start, T.stop, D) ~ A0 + L0 + X,
              data = dfpool[dfpool$trial == 0, ])
## Coefficient de A0 et erreur-type (robuste pour mod) : essai 0 seul vs séquence
rbind(essai0 = summary(mod0)$coefficients["A0", c("coef", "se(coef)")],
      sequence = summary(mod)$coefficients["A0", c("coef", "robust se")])

## Standardisation à partir de mod0
H00 <- basehaz(mod0, centered = FALSE)
fH00 <- stepfun(H00$time, c(0, H00$hazard))
b0 <- coef(mod0)
lp0 <- b0["L0"] * cible$L0 + b0["X"] * cible$X
c(mean(exp(-fH00(3) * exp(lp0))), mean(exp(-fH00(3) * exp(b0["A0"] + lp0))))
## Partie 1 : Kaplan-Meier pondéré par IPTW
summary(km.iptw, times = 3)$surv

# --- Analyse en analogue PP

## Indicatrice de déviation à chaque ligne (traitement différent de celui initié)
dfpool$devA <- as.numeric(dfpool$A != dfpool$A0)
## Somme cumulée, par individu ET par essai
dfpool$switchA <- ave(dfpool$devA, dfpool$id, dfpool$trial, FUN = cumsum)
## Conservation des lignes jusqu'à la première déviation (incluse)
dfpoolpp <- dfpool[dfpool$switchA <= 1, ]
head(dfpoolpp)

## Variante (Avec dplyr), non executee :
# dfpoolpp <- dfpool %>%
#   group_by(id, trial) %>%
#   mutate(devA = as.numeric(A != A0), switchA = cumsum(devA)) %>%
#   filter(switchA <= 1) %>%
#   ungroup() %>%
#   as.data.frame()
# head(dfpoolpp)

## Modèle de la probabilité de dévier, poolé sur les essais
wt.mod.denom <- glm(switchA ~ (as.factor(T.start) + X + L) * A0 + as.factor(trial),
                    family = "binomial", data = dfpoolpp[dfpoolpp$T.start > 0, ])
## Probabilité de ne pas dévier (1 au début de chaque essai)
dfpoolpp$wt.denom <- 1
dfpoolpp$wt.denom[dfpoolpp$T.start > 0] <-
  1 - predict(wt.mod.denom, type = "response", newdata = dfpoolpp[dfpoolpp$T.start > 0, ])

dfpoolpp <- dfpoolpp[dfpoolpp$switchA == 0, ]
dfpoolpp$wt <- ave(1/dfpoolpp$wt.denom, dfpoolpp$id, dfpoolpp$trial, FUN = cumprod)
summary(dfpoolpp$wt)

modw <- coxph(Surv(T.start, T.stop, D) ~ A0 + L0 + X + strata(trial),
              data = dfpoolpp, weights = wt, cluster = id)
summary(modw)

Hw <- basehaz(modw, centered = FALSE)
Hw0 <- Hw[Hw$strata == "trial=0", ]
fHw0 <- stepfun(Hw0$time, c(0, Hw0$hazard))
bw <- coef(modw)
lpw <- bw["L0"] * cible$L0 + bw["X"] * cible$X
surv1w <- sapply(tau, function(t) mean(exp(-fHw0(t) * exp(bw["A0"] + lpw))))
surv0w <- sapply(tau, function(t) mean(exp(-fHw0(t) * exp(lpw))))

plot(tau, surv0w, type = "s", col = "red", lwd = 2, ylim = c(0, 1),
     xlab = "Temps depuis le début de l'essai (années)", ylab = "Probabilité de survie",
     main = "Séquence d'essais : analogue PP (traits pleins) et ITT (pointillés)")
lines(tau, surv1w, type = "s", col = "blue", lwd = 2)
lines(tau, surv0, type = "s", col = "red", lwd = 2, lty = 2)
lines(tau, surv1, type = "s", col = "blue", lwd = 2, lty = 2)
legend(x = "bottomleft", c("ak=0", "ak=1"),
       col = c("red", "blue"), lty = 1, lwd = 2, bty = "n")

## Survie à 3 ans dans chaque groupe
c(surv0w[tau == 3], surv1w[tau == 3])
## Différence de survie
surv1w[tau == 3] - surv0w[tau == 3]

# --- Synthèse

## Hazard ratio et IC à 95 % (variance robuste pour la séquence d'essais)
hr <- function(m) {
  ci <- exp(confint(m)["A0", ])
  sprintf("%.2f [%.2f ; %.2f]", exp(coef(m)["A0"]), ci[1], ci[2])
}
debut0 <- debut[debut$trial == 0, ]
s.p1 <- summary(km.iptw, times = 3)$surv
s.m0 <- c(mean(exp(-fH00(3) * exp(lp0))), mean(exp(-fH00(3) * exp(b0["A0"] + lp0))))
synthese <- data.frame(
  analyse = c("Partie 1 : essai 0, IPTW", "Essai 0, Cox + standardisation",
              "Séquence d'essais, analogue ITT", "Séquence d'essais, analogue PP"),
  inclusions = c(nrow(debut0), nrow(debut0), nrow(debut), nrow(debut)),
  initiateurs = c(sum(debut0$A0), sum(debut0$A0), sum(debut$A0), sum(debut$A0)),
  HR = c("-", hr(mod0), hr(mod), hr(modw)),
  S3.a0 = round(c(s.p1[1], s.m0[1], surv0[tau == 3], surv0w[tau == 3]), 3),
  S3.a1 = round(c(s.p1[2], s.m0[2], surv1[tau == 3], surv1w[tau == 3]), 3)
)
synthese$difference <- synthese$S3.a1 - synthese$S3.a0
synthese

# --- BONUS (facultatif, à faire chez vous) : intervalles de confiance par bootstrap

## Toutes les étapes de la partie, de la construction des essais à la
## standardisation : renvoie la différence de survie à 3 ans (ITT et PP)
analyse_seq <- function(d) {
  ## 1. Séquence d'essais
  essais <- list()
  eligibles <- unique(d$id)
  for (k in 0:2) {
    dk <- d[d$visit >= k & d$id %in% eligibles, ]
    dk <- dk[ave(dk$visit, dk$id, FUN = min) == k, ] # toujours suivis à la visite k
    dk$A0 <- ave(dk$A, dk$id, FUN = function(x) x[1])
    dk$L0 <- ave(dk$L, dk$id, FUN = function(x) x[1])
    dk$T.start <- dk$T.start - k
    dk$T.stop <- dk$T.stop - k
    dk$trial <- k
    essais[[k + 1]] <- dk
    eligibles <- unique(dk$id[dk$A0 == 0])
  }
  pool <- do.call(rbind, essais)
  cible <- pool[pool$trial == 0 & pool$T.start == 0, ]
  ## Standardisation à 3 ans dans la population de l'essai 0
  diff3 <- function(m) {
    H <- basehaz(m, centered = FALSE)
    H0 <- H[H$strata == "trial=0", ]
    h3 <- stepfun(H0$time, c(0, H0$hazard))(3)
    b <- coef(m)
    lp <- b["L0"] * cible$L0 + b["X"] * cible$X
    mean(exp(-h3 * exp(b["A0"] + lp))) - mean(exp(-h3 * exp(lp)))
  }
  ## 2. Analogue ITT
  m.itt <- coxph(Surv(T.start, T.stop, D) ~ A0 + L0 + X + strata(trial), data = pool)
  ## 3. Analogue PP
  pool$switchA <- ave(as.numeric(pool$A != pool$A0), pool$id, pool$trial, FUN = cumsum)
  pp <- pool[pool$switchA <= 1, ]
  wm <- glm(switchA ~ (as.factor(T.start) + X + L) * A0 + as.factor(trial),
            family = "binomial", data = pp[pp$T.start > 0, ])
  pp$wt.denom <- 1
  pp$wt.denom[pp$T.start > 0] <- 1 - predict(wm, type = "response",
                                             newdata = pp[pp$T.start > 0, ])
  pp <- pp[pp$switchA == 0, ]
  pp$wt <- ave(1/pp$wt.denom, pp$id, pp$trial, FUN = cumprod)
  m.pp <- coxph(Surv(T.start, T.stop, D) ~ A0 + L0 + X + strata(trial),
                data = pp, weights = wt)
  c(ITT = diff3(m.itt), PP = diff3(m.pp))
}

## Estimation sur les données originales (mêmes résultats que plus haut)
analyse_seq(df)

## Bootstrap : rééchantillonnage des individus, avec toutes leurs lignes
set.seed(2027)
B <- 100
lignes <- split(seq_len(nrow(df)), df$id) # numéros de lignes de chaque individu
boot <- t(replicate(B, {
  ech <- sample(length(lignes), replace = TRUE)
  db <- df[unlist(lignes[ech]), ]
  ## nouvel identifiant : un individu tiré deux fois compte pour deux individus
  db$id <- rep(seq_along(ech), lengths(lignes[ech]))
  analyse_seq(db)
}))

## Intervalles de confiance à 95 % (méthode des percentiles)
apply(boot, 2, quantile, probs = c(0.025, 0.975))

# --- BONUS (facultatif, à lire chez vous) : pondération plutôt que standardisation

## Score de propension au début de chaque essai (un modèle par essai, via les
## interactions avec le numéro de l'essai)
mod.ps <- glm(A0 ~ (X + L0) * as.factor(trial), family = "binomial",
              data = dfpool[dfpool$T.start == 0, ])
dfpool$ps <- predict(mod.ps, newdata = dfpool, type = "response")
dfpool$iptw <- dfpool$A0/dfpool$ps + (1 - dfpool$A0)/(1 - dfpool$ps)

## Analogue ITT : Kaplan-Meier pondéré par IPTW
km.seq.itt <- survfit(Surv(T.start, T.stop, D) ~ A0, data = dfpool, weights = iptw)

## Analogue PP : poids IPTW x IPCW
dfpoolpp$ps <- predict(mod.ps, newdata = dfpoolpp, type = "response")
dfpoolpp$iptw <- dfpoolpp$A0/dfpoolpp$ps + (1 - dfpoolpp$A0)/(1 - dfpoolpp$ps)
km.seq.pp <- survfit(Surv(T.start, T.stop, D) ~ A0, data = dfpoolpp,
                     weights = iptw * wt)

plot(km.seq.pp, col = c("red", "blue"), lwd = 2, conf.int = FALSE,
     xlab = "Temps depuis le début de l'essai (années)", ylab = "Probabilité de survie",
     main = "Séquence d'essais (essais poolés), pondération")
lines(km.seq.itt, col = c("red", "blue"), lwd = 2, lty = 2, conf.int = FALSE)
legend(x = "bottomleft", c("ak=0", "ak=1", "analogue PP", "analogue ITT"),
       col = c("red", "blue", "black", "black"), lty = c(1, 1, 1, 2), lwd = 2, bty = "n")

## Survie à 3 ans
summary(km.seq.itt, times = 3)$surv
summary(km.seq.pp, times = 3)$surv

