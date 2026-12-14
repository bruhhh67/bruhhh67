# ==== 00 CSOMAGOK ====
# Telepítés csak ha hiányzik:  if (!requireNamespace("fixest", quietly = TRUE)) install.packages("fixest")

# --- Alap (mindig) ---
library(tidyverse)     # adatkezelés + ggplot2
library(readxl)        # Excel beolvasás
library(janitor)       # clean_names, tabyl
library(modelsummary)  # leíró táblák, regressziós táblák
library(fixest)        # feols / feglm / etable – regresszió robusztus SE-vel
library(lmtest)        # coeftest, bptest, bgtest, dwtest
library(sandwich)      # robusztus SE: vcovHC, vcovCL, NeweyWest
library(car)           # vif, linearHypothesis
options(scipen = 999)  # ne írjon 1e+05 alakú számokat

# --- Témánként (csak ami kell) ---
library(marginaleffects)  # logit: átlagos marginális hatás (avg_slopes)
library(pROC); library(caret); library(glmnet)  # ROC/AUC, keresztvalidáció, LASSO
library(quantreg)         # kvantilis regresszió
library(forecast); library(tseries); library(urca); library(vars)  # idősor
library(psych); library(factoextra); library(cluster)  # PCA, faktor, klaszter
library(sf); library(spdep); library(spatialreg)       # térökonometria
library(MatchIt); library(cobalt)                     # propensity score
library(Benchmarking)     # DEA
library(BradleyTerry2); library(elo)  # páros rangsor

# CSAPDA: a MASS/vars betöltése után a select() ütközhet → írd ki: dplyr::select(), dplyr::filter()
