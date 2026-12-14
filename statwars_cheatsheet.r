# =====================================================================
# STAT WARS R CHEAT SHEET -- soronként egy függvény, mellette a témakör
# Jelölés: df = adattábla, y = függő változó, x1,x2 = magyarázók, m = modell
# Ez NEM egy lefuttatható script, hanem keresgetős puska (Ctrl+F a témakörre).
# =====================================================================

# ---------------------------------------------------------------------
# 0. CSOMAGOK
# ---------------------------------------------------------------------
library(tidyverse)      # adattisztítás: dplyr, tidyr, ggplot2, readr, stringr, purrr
library(readxl)         # adattisztítás: Excel beolvasás
library(janitor)        # adattisztítás: clean_names, tabyl, get_dupes
library(broom)          # regresszió: modell -> táblázat (tidy, glance, augment)
library(lmtest)         # regresszió: coeftest, bptest, dwtest, resettest, lrtest
library(sandwich)       # regresszió: robusztus szórások (vcovHC, NeweyWest, vcovCL)
library(car)            # regresszió: vif, leveneTest, Anova
library(quantreg)       # kvantilis regresszió: rq
library(margins)        # logit/probit: marginális hatások
library(pROC)           # modellkiértékelés: ROC, AUC
library(caret)          # modellkiértékelés: confusionMatrix, createDataPartition
library(forecast)       # idősor: auto.arima, forecast, Acf, ndiffs
library(tseries)        # idősor: adf.test, kpss.test, jarque.bera.test
library(psych)          # faktorelemzés: fa, KMO, fa.parallel, describe
library(factoextra)     # PCA/klaszter: fviz_eig, fviz_pca, fviz_nbclust, fviz_cluster
library(cluster)        # klaszterezés: silhouette, pam, daisy
library(sf)             # térökonometria: térbeli adatok (shapefile, térkép)
library(spdep)          # térökonometria: szomszédság, Moran's I, LM-tesztek
library(spatialreg)     # térökonometria: lagsarlm, errorsarlm, impacts
library(MatchIt)        # propensity score: párosítás
library(cobalt)         # propensity score: egyensúly-ellenőrzés (bal.tab, love.plot)
library(WeightIt)       # propensity score: IPW súlyok

# ---------------------------------------------------------------------
# 1. ADATTISZTÍTÁS
# ---------------------------------------------------------------------
read_csv("fajl.csv")                               # adattisztítás: CSV beolvasás
read_csv2("fajl.csv")                              # adattisztítás: magyar CSV (pontosvessző, tizedesvessző)
read_excel("fajl.xlsx", sheet = 1)                 # adattisztítás: Excel beolvasás
clean_names(df)                                    # adattisztítás: oszlopnevek egységesítése
glimpse(df)                                        # adattisztítás: szerkezet, típusok
str(df)                                            # adattisztítás: szerkezet (base R)
dim(df)                                            # adattisztítás: sorok és oszlopok száma
colSums(is.na(df))                                 # adattisztítás: hiányzó értékek oszloponként
filter(df, !is.na(x1))                             # adattisztítás: hiányzó sorok eldobása
drop_na(df, x1, x2)                                # adattisztítás: hiányzó sorok eldobása (tidyr)
na.omit(df)                                        # adattisztítás: minden hiányos sor eldobása
mutate(df, x1 = replace_na(x1, median(x1, na.rm = TRUE)))  # adattisztítás: hiány pótlása mediánnal
mutate(df, x1 = na_if(x1, -999))                   # adattisztítás: kódolt hiány (-999) -> NA
distinct(df)                                       # adattisztítás: duplikált sorok törlése
get_dupes(df, id)                                  # adattisztítás: duplikátumok megkeresése
mutate(df, x1 = as.numeric(x1))                    # adattisztítás: típuskonverzió
mutate(df, x1 = parse_number(x1))                  # adattisztítás: szövegből szám ("1 200 Ft" -> 1200)
mutate(df, kat = factor(kat, levels = c("a","b"))) # adattisztítás: faktor, referenciakategória sorrendje
mutate(df, kat = relevel(factor(kat), ref = "a"))  # adattisztítás: referenciakategória beállítása
mutate(df, d = as.integer(x1 > 0))                 # adattisztítás: dummy változó képzése
mutate(df, s = cut(x1, breaks = c(0,10,20,Inf)))   # adattisztítás: folytonos -> kategória
mutate(df, x1 = case_when(x1 < 0 ~ NA_real_, TRUE ~ x1))  # adattisztítás: feltételes átkódolás
rename(df, uj = regi)                              # adattisztítás: oszlop átnevezése
select(df, id, y, x1)                              # adattisztítás: oszlopok kiválasztása
arrange(df, desc(y))                               # adattisztítás: rendezés
left_join(df, df2, by = "id")                      # adattisztítás: táblák összekapcsolása
bind_rows(df, df2)                                 # adattisztítás: táblák egymás alá fűzése
pivot_longer(df, cols = c(a, b), names_to = "v", values_to = "ertek")  # adattisztítás: széles -> hosszú
pivot_wider(df, names_from = v, values_from = ertek)  # adattisztítás: hosszú -> széles
separate(df, x, into = c("a","b"), sep = "-")      # adattisztítás: oszlop szétvágása
str_trim(df$x)                                     # adattisztítás: szóközök levágása
str_detect(df$x, "minta")                          # adattisztítás: szövegben keresés
as.Date(df$d, format = "%Y-%m-%d")                 # adattisztítás: dátum konverzió
group_by(df, kat) |> summarise(atlag = mean(y, na.rm = TRUE))  # adattisztítás: csoportonkénti összesítés
mutate(df, x1 = (x1 - mean(x1)) / sd(x1))          # adattisztítás: standardizálás (z-score)
mutate(df, x1 = scale(x1)[, 1])                    # adattisztítás: standardizálás (scale)
mutate(df, x1 = (x1 - min(x1)) / (max(x1) - min(x1)))  # adattisztítás: min-max normalizálás
mutate(df, lx1 = log(x1))                          # adattisztítás: logaritmus-transzformáció
mutate(df, x1 = pmin(pmax(x1, quantile(x1, .01)), quantile(x1, .99)))  # adattisztítás: winsorizálás
boxplot.stats(df$x1)$out                           # adattisztítás: kiugró értékek (IQR-szabály)
filter(df, abs(scale(x1)) < 3)                     # adattisztítás: kiugró értékek szűrése (|z| < 3)
sample_n(df, 100)                                  # adattisztítás: véletlen minta
set.seed(2026)                                     # adattisztítás: reprodukálhatóság

# ---------------------------------------------------------------------
# 2. LEÍRÓ STATISZTIKA
# ---------------------------------------------------------------------
summary(df)                                        # leíró statisztika: min, kvartilisek, átlag, max
describe(df)                                       # leíró statisztika: részletes (psych): ferdeség, csúcsosság
mean(df$x1, na.rm = TRUE)                          # leíró statisztika: átlag
median(df$x1, na.rm = TRUE)                        # leíró statisztika: medián
sd(df$x1, na.rm = TRUE)                            # leíró statisztika: szórás
var(df$x1, na.rm = TRUE)                           # leíró statisztika: variancia
IQR(df$x1, na.rm = TRUE)                           # leíró statisztika: interkvartilis terjedelem
quantile(df$x1, c(.1, .5, .9), na.rm = TRUE)       # leíró statisztika: kvantilisek
range(df$x1, na.rm = TRUE)                         # leíró statisztika: terjedelem
sd(df$x1) / mean(df$x1)                            # leíró statisztika: relatív szórás (CV)
psych::skew(df$x1)                                 # leíró statisztika: ferdeség
psych::kurtosi(df$x1)                              # leíró statisztika: csúcsosság
table(df$kat)                                      # leíró statisztika: gyakoriság
prop.table(table(df$kat))                          # leíró statisztika: relatív gyakoriság
tabyl(df, kat1, kat2)                              # leíró statisztika: kereszttábla (janitor)
cor(df$x1, df$x2, use = "complete.obs")            # leíró statisztika: Pearson-korreláció
cor(df[, c("x1","x2","y")], method = "spearman")   # leíró statisztika: korrelációs mátrix (rang)
cov(df$x1, df$x2)                                  # leíró statisztika: kovariancia
weighted.mean(df$x1, df$suly)                      # leíró statisztika: súlyozott átlag
ggplot(df, aes(x1)) + geom_histogram()             # leíró statisztika: hisztogram
ggplot(df, aes(x1)) + geom_density()               # leíró statisztika: sűrűségfüggvény
ggplot(df, aes(kat, y)) + geom_boxplot()           # leíró statisztika: dobozábra
ggplot(df, aes(x1, y)) + geom_point()              # leíró statisztika: pontdiagram
qqnorm(df$x1); qqline(df$x1)                       # leíró statisztika: QQ-ábra (normalitás)
shapiro.test(df$x1)                                # leíró statisztika: normalitásvizsgálat
jarque.bera.test(df$x1)                            # leíró statisztika: normalitás (ferdeség+csúcsosság)
t.test(y ~ csoport, data = df)                     # hipotézisvizsgálat: két csoport átlaga (Welch)
t.test(df$x1, mu = 0)                              # hipotézisvizsgálat: egymintás t-próba
wilcox.test(y ~ csoport, data = df)                # hipotézisvizsgálat: nemparaméteres két minta
summary(aov(y ~ kat, data = df))                   # hipotézisvizsgálat: ANOVA
TukeyHSD(aov(y ~ kat, data = df))                  # hipotézisvizsgálat: ANOVA utáni páronkénti teszt
kruskal.test(y ~ kat, data = df)                   # hipotézisvizsgálat: nemparaméteres ANOVA
leveneTest(y ~ factor(kat), data = df)             # hipotézisvizsgálat: szórások egyenlősége
chisq.test(table(df$a, df$b))                      # hipotézisvizsgálat: függetlenségvizsgálat (khí-négyzet)
fisher.test(table(df$a, df$b))                     # hipotézisvizsgálat: kis mintás kereszttábla
cor.test(df$x1, df$x2)                             # hipotézisvizsgálat: korreláció szignifikanciája
prop.test(45, 100, p = 0.5)                        # hipotézisvizsgálat: arány tesztelése
p.adjust(p, method = "holm")                       # hipotézisvizsgálat: többszörös tesztelés korrekciója

# ---------------------------------------------------------------------
# 3. REGRESSZIÓ -- OLS
# ---------------------------------------------------------------------
m <- lm(y ~ x1 + x2, data = df)                    # OLS: lineáris regresszió
lm(y ~ x1 + factor(kat), data = df)                # OLS: kategóriaváltozó (dummyk automatikusan)
lm(y ~ x1 * x2, data = df)                         # OLS: interakció (x1, x2 és x1:x2)
lm(y ~ x1 + I(x1^2), data = df)                    # OLS: négyzetes tag
lm(log(y) ~ log(x1), data = df)                    # OLS: log-log (rugalmasság)
lm(y ~ x1, data = df, weights = suly)              # OLS: súlyozott legkisebb négyzetek (WLS)
lm(y ~ x1 - 1, data = df)                          # OLS: konstans nélkül
summary(m)                                         # OLS: együtthatók, R2, F-teszt
tidy(m, conf.int = TRUE)                           # OLS: együtthatók táblázatban (broom)
confint(m)                                         # OLS: konfidencia-intervallum
coeftest(m, vcov = vcovHC(m, type = "HC1"))        # OLS: heteroszkedaszticitás-robusztus SE
coeftest(m, vcov = vcovCL(m, cluster = ~klaszter)) # OLS: klaszterezett SE
coeftest(m, vcov = NeweyWest(m))                   # OLS: autokorreláció-robusztus (Newey-West) SE
bptest(m)                                          # OLS diagnosztika: Breusch-Pagan (heteroszkedaszticitás)
dwtest(m)                                          # OLS diagnosztika: Durbin-Watson (autokorreláció)
bgtest(m, order = 2)                               # OLS diagnosztika: Breusch-Godfrey (autokorreláció)
resettest(m)                                       # OLS diagnosztika: Ramsey RESET (specifikáció)
vif(m)                                             # OLS diagnosztika: multikollinearitás
shapiro.test(residuals(m))                         # OLS diagnosztika: reziduumok normalitása
cooks.distance(m)                                  # OLS diagnosztika: hatásos megfigyelések
hatvalues(m)                                       # OLS diagnosztika: leverage
plot(m)                                            # OLS diagnosztika: 4 standard ábra
predict(m, newdata = uj, interval = "prediction")  # OLS: előrejelzés intervallummal
anova(m1, m2)                                      # OLS: beágyazott modellek F-próbája
linearHypothesis(m, "x1 = x2")                     # OLS: lineáris korlátozás tesztelése (Wald)

# ---------------------------------------------------------------------
# 4. REGRESSZIÓ -- LOGIT, PROBIT (bináris függő változó)
# ---------------------------------------------------------------------
lg <- glm(d ~ x1 + x2, data = df, family = binomial(link = "logit"))   # logit: becslés
pb <- glm(d ~ x1 + x2, data = df, family = binomial(link = "probit"))  # probit: becslés
summary(lg)                                        # logit/probit: együtthatók (log-odds / z-index)
exp(coef(lg))                                      # logit: esélyhányados (odds ratio)
exp(confint(lg))                                   # logit: esélyhányados konfidencia-intervalluma
margins(lg)                                        # logit/probit: átlagos marginális hatás (AME)
summary(margins(pb))                               # logit/probit: marginális hatások szignifikanciával
predict(lg, newdata = uj, type = "response")       # logit/probit: becsült valószínűség
coeftest(lg, vcov = vcovHC(lg, type = "HC1"))      # logit/probit: robusztus SE
glm(db ~ x1, data = df, family = poisson)          # számláló adat: Poisson-regresszió
MASS::polr(factor(y) ~ x1, data = df, Hess = TRUE) # sorrendi (ordinális) logit/probit
nnet::multinom(factor(y) ~ x1, data = df)          # multinomiális logit

# ---------------------------------------------------------------------
# 5. REGRESSZIÓ -- KVANTILIS
# ---------------------------------------------------------------------
rq(y ~ x1 + x2, tau = 0.5, data = df)              # kvantilis regresszió: medián-regresszió
rq(y ~ x1 + x2, tau = c(.1, .25, .5, .75, .9), data = df)  # kvantilis regresszió: több kvantilis
summary(rq(y ~ x1, tau = 0.9, data = df), se = "boot")     # kvantilis regresszió: bootstrap SE
plot(summary(rq(y ~ x1, tau = seq(.1, .9, .1), data = df)))  # kvantilis regresszió: együtthatók a kvantilisek mentén
anova(rq(y ~ x1, tau = .25, data = df), rq(y ~ x1, tau = .75, data = df))  # kvantilis regresszió: együtthatók egyenlősége

# ---------------------------------------------------------------------
# 6. MODELLKIÉRTÉKELŐ MUTATÓK
# ---------------------------------------------------------------------
summary(m)$r.squared                               # modellkiértékelés: R2
summary(m)$adj.r.squared                           # modellkiértékelés: korrigált R2
AIC(m1, m2)                                        # modellkiértékelés: Akaike-kritérium (kisebb a jobb)
BIC(m1, m2)                                        # modellkiértékelés: Bayes-kritérium (kisebb a jobb)
logLik(m)                                          # modellkiértékelés: log-likelihood
glance(m)                                          # modellkiértékelés: összefoglaló mutatók táblázatban
sqrt(mean(residuals(m)^2))                         # modellkiértékelés: RMSE
mean(abs(residuals(m)))                            # modellkiértékelés: MAE
mean(abs(residuals(m) / df$y)) * 100               # modellkiértékelés: MAPE
lrtest(m1, m2)                                     # modellkiértékelés: likelihood-ratio próba (logit/probit is)
waldtest(m1, m2)                                   # modellkiértékelés: Wald-próba beágyazott modellekre
DescTools::PseudoR2(lg, which = "McFadden")        # modellkiértékelés: McFadden pszeudo-R2 (logit/probit)
roc(df$d, fitted(lg))                              # modellkiértékelés: ROC-görbe (logit/probit)
auc(roc(df$d, fitted(lg)))                         # modellkiértékelés: AUC
confusionMatrix(factor(as.integer(fitted(lg) > .5)), factor(df$d))  # modellkiértékelés: tévesztési mátrix, pontosság
table(megfigyelt = df$d, becsult = fitted(lg) > .5)  # modellkiértékelés: tévesztési mátrix (egyszerű)
ResourceSelection::hoslem.test(df$d, fitted(lg))   # modellkiértékelés: Hosmer-Lemeshow illeszkedés (logit)
idx <- createDataPartition(df$y, p = .7, list = FALSE)  # modellkiértékelés: train/test felosztás
train(y ~ x1 + x2, data = df, method = "lm", trControl = trainControl(method = "cv", number = 10))  # modellkiértékelés: k-szoros keresztvalidáció
cv.glm(df, lg, K = 10)$delta[1]                    # modellkiértékelés: keresztvalidált hiba (boot::cv.glm)
accuracy(forecast(fit, h = 12), test)              # modellkiértékelés: előrejelzési pontosság (RMSE, MAE, MAPE) idősorra
performance::check_model(m)                        # modellkiértékelés: összes diagnosztika egyben
performance::compare_performance(m1, m2)           # modellkiértékelés: modellek összehasonlító táblája

# ---------------------------------------------------------------------
# 7. IDŐSORELEMZÉS -- ALAP, DETERMINISZTIKUS
# ---------------------------------------------------------------------
y <- ts(df$ertek, start = c(2010, 1), frequency = 12)  # idősor: idősor-objektum (havi=12, negyedéves=4)
autoplot(y)                                        # idősor: ábra
ggseasonplot(y)                                    # idősor: szezonális ábra
ggsubseriesplot(y)                                 # idősor: szezonális alsorozatok
window(y, start = c(2020, 1))                      # idősor: időszak kivágása
lag(y, -1)                                         # idősor: késleltetés
diff(y)                                            # idősor: első differencia
diff(y, lag = 12)                                  # idősor: szezonális differencia
diff(log(y))                                       # idősor: log-differencia (növekedési ütem)
decompose(y, type = "additive")                    # determinisztikus idősor: klasszikus felbontás (trend, szezon)
decompose(y, type = "multiplicative")              # determinisztikus idősor: multiplikatív felbontás
stl(y, s.window = "periodic")                      # determinisztikus idősor: STL felbontás
t <- seq_along(y)                                  # determinisztikus idősor: időtrend-változó
lm(y ~ t)                                          # determinisztikus idősor: lineáris trend
lm(y ~ t + I(t^2))                                 # determinisztikus idősor: négyzetes trend
lm(log(y) ~ t)                                     # determinisztikus idősor: exponenciális trend
lm(y ~ t + factor(cycle(y)))                       # determinisztikus idősor: trend + szezonális dummyk
tslm(y ~ trend + season)                           # determinisztikus idősor: trend + szezon (forecast)
stats::filter(y, rep(1/12, 12), sides = 2)         # determinisztikus idősor: mozgóátlag
forecast::ma(y, order = 12)                        # determinisztikus idősor: centrált mozgóátlag
HoltWinters(y)                                     # determinisztikus idősor: Holt-Winters exponenciális simítás
HoltWinters(y, gamma = FALSE, beta = FALSE)        # determinisztikus idősor: egyszerű exponenciális simítás
ses(y, h = 12)                                     # determinisztikus idősor: egyszerű exp. simítás előrejelzés
holt(y, h = 12)                                    # determinisztikus idősor: Holt (trendes) simítás
ets(y)                                             # determinisztikus idősor: automatikus exp. simítás modell
forecast(ets(y), h = 12)                           # determinisztikus idősor: ETS előrejelzés
snaive(y, h = 12)                                  # idősor: szezonális naiv benchmark
meanf(y, h = 12)                                   # idősor: átlag benchmark

# ---------------------------------------------------------------------
# 8. IDŐSORELEMZÉS -- SZTOCHASZTIKUS
# ---------------------------------------------------------------------
adf.test(y)                                        # sztochasztikus idősor: ADF egységgyök (H0: nem stacioner)
urca::ur.df(y, type = "drift", selectlags = "AIC") # sztochasztikus idősor: ADF konstanssal/trenddel
pp.test(y)                                         # sztochasztikus idősor: Phillips-Perron egységgyök
kpss.test(y)                                       # sztochasztikus idősor: KPSS (H0: stacioner)
ndiffs(y)                                          # sztochasztikus idősor: szükséges differenciázások száma
nsdiffs(y)                                         # sztochasztikus idősor: szükséges szezonális differenciázás
Acf(y)                                             # sztochasztikus idősor: autokorrelációs függvény (MA rend)
Pacf(y)                                            # sztochasztikus idősor: parciális autokorreláció (AR rend)
Box.test(y, lag = 12, type = "Ljung-Box")          # sztochasztikus idősor: fehér zaj teszt
Arima(y, order = c(1, 1, 1))                       # sztochasztikus idősor: ARIMA(p,d,q) kézzel
Arima(y, order = c(1,1,1), seasonal = c(0,1,1))    # sztochasztikus idősor: szezonális ARIMA (SARIMA)
auto.arima(y)                                      # sztochasztikus idősor: automatikus ARIMA
auto.arima(y, xreg = x)                            # sztochasztikus idősor: ARIMAX (külső regresszorral)
arima(y, order = c(2, 0, 0))                       # sztochasztikus idősor: AR(2) (base R)
checkresiduals(fit)                                # sztochasztikus idősor: reziduum-diagnosztika (Ljung-Box)
forecast(fit, h = 12)                              # sztochasztikus idősor: előrejelzés
autoplot(forecast(fit, h = 12))                    # sztochasztikus idősor: előrejelzési ábra
arch.test <- FinTS::ArchTest(residuals(fit))       # sztochasztikus idősor: ARCH-hatás tesztje
rugarch::ugarchfit(rugarch::ugarchspec(), y)       # sztochasztikus idősor: GARCH (volatilitás)
vars::VARselect(Y, lag.max = 8, type = "const")    # sztochasztikus idősor: VAR késleltetés-választás
vars::VAR(Y, p = 2)                                # sztochasztikus idősor: VAR modell
vars::causality(var_m, cause = "x")                # sztochasztikus idősor: Granger-okság (VAR-ból)
grangertest(y ~ x, order = 2, data = d)            # sztochasztikus idősor: Granger-okság
urca::ca.jo(Y, type = "trace", K = 2)              # sztochasztikus idősor: Johansen-féle kointegráció
vars::irf(var_m, n.ahead = 10)                     # sztochasztikus idősor: impulzusválasz-függvény
strucchange::breakpoints(y ~ 1)                    # sztochasztikus idősor: strukturális törés keresése
strucchange::sctest(y ~ t, type = "Chow", point = 50)  # sztochasztikus idősor: Chow-teszt

# ---------------------------------------------------------------------
# 9. PCA (FŐKOMPONENS-ELEMZÉS)
# ---------------------------------------------------------------------
pca <- prcomp(df[, vals], scale. = TRUE)           # PCA: főkomponensek (standardizált változókkal)
summary(pca)                                       # PCA: megmagyarázott variancia
pca$sdev^2                                         # PCA: sajátértékek (Kaiser: > 1 megtartani)
pca$rotation                                       # PCA: súlyok (loadings)
pca$x                                              # PCA: főkomponens-értékek (scores)
screeplot(pca, type = "lines")                     # PCA: scree-plot (könyökszabály)
fviz_eig(pca)                                      # PCA: scree-plot (factoextra)
fviz_pca_var(pca)                                  # PCA: változók ábrája (korrelációs kör)
fviz_pca_ind(pca)                                  # PCA: megfigyelések ábrája
fviz_pca_biplot(pca)                               # PCA: biplot
get_pca_var(pca)$contrib                           # PCA: változók hozzájárulása a komponensekhez
cumsum(pca$sdev^2) / sum(pca$sdev^2)               # PCA: kumulált megmagyarázott variancia
princomp(df[, vals], cor = TRUE)                   # PCA: alternatív függvény (princomp)
KMO(df[, vals])                                    # PCA/faktor: Kaiser-Meyer-Olkin (> 0,6 megfelelő)
cortest.bartlett(cor(df[, vals]), n = nrow(df))    # PCA/faktor: Bartlett-teszt (H0: korrelálatlanok)
df$index <- pca$x[, 1]                             # PCA: első főkomponens mint összetett index

# ---------------------------------------------------------------------
# 10. FAKTORELEMZÉS
# ---------------------------------------------------------------------
fa.parallel(df[, vals], fa = "fa")                 # faktorelemzés: faktorok számának meghatározása (párhuzamos elemzés)
fa(df[, vals], nfactors = 3, rotate = "varimax", fm = "ml")  # faktorelemzés: becslés (varimax forgatás)
fa(df[, vals], nfactors = 3, rotate = "oblimin")   # faktorelemzés: ferde forgatás (korrelált faktorok)
factanal(df[, vals], factors = 3, rotation = "varimax")  # faktorelemzés: ML faktorelemzés (base R)
print(fa_m$loadings, cutoff = 0.3)                 # faktorelemzés: faktorsúlyok (kis értékek elrejtése)
fa_m$communality                                   # faktorelemzés: kommunalitások
fa_m$uniquenesses                                  # faktorelemzés: egyedi variancia
fa_m$scores                                        # faktorelemzés: faktorértékek
fa.diagram(fa_m)                                   # faktorelemzés: faktorstruktúra ábra
psych::alpha(df[, vals])                           # faktorelemzés: Cronbach-alfa (skála megbízhatósága)
psych::scree(df[, vals])                           # faktorelemzés: scree-plot

# ---------------------------------------------------------------------
# 11. KLASZTEREZÉS
# ---------------------------------------------------------------------
Z <- scale(df[, vals])                             # klaszterezés: standardizálás (kötelező!)
dist(Z, method = "euclidean")                      # klaszterezés: távolságmátrix
daisy(df[, vals], metric = "gower")                # klaszterezés: Gower-távolság (vegyes típusú változók)
hc <- hclust(dist(Z), method = "ward.D2")          # klaszterezés: hierarchikus (Ward)
plot(hc)                                           # klaszterezés: dendrogram
rect.hclust(hc, k = 4)                             # klaszterezés: klaszterek bekeretezése a dendrogramon
cutree(hc, k = 4)                                  # klaszterezés: klasszok hozzárendelése
cophenetic(hc)                                     # klaszterezés: kofenetikus távolság (dendrogram-illeszkedés)
km <- kmeans(Z, centers = 4, nstart = 25)          # klaszterezés: k-közép
km$cluster                                         # klaszterezés: klasszhozzárendelés
km$centers                                         # klaszterezés: klaszterközéppontok
km$tot.withinss                                    # klaszterezés: csoporton belüli négyzetösszeg
fviz_nbclust(Z, kmeans, method = "wss")            # klaszterezés: optimális k, könyökszabály
fviz_nbclust(Z, kmeans, method = "silhouette")     # klaszterezés: optimális k, sziluett
fviz_nbclust(Z, kmeans, method = "gap_stat")       # klaszterezés: optimális k, gap-statisztika
NbClust::NbClust(Z, method = "ward.D2")            # klaszterezés: optimális k, 30 kritérium szavazata
silhouette(km$cluster, dist(Z))                    # klaszterezés: sziluett-értékek (jóság)
fviz_cluster(km, data = Z)                         # klaszterezés: klaszterek ábrája (PCA-térben)
pam(Z, k = 4)                                      # klaszterezés: k-medoid (kiugróérték-robusztus)
clara(Z, k = 4)                                    # klaszterezés: k-medoid nagy adatra
dbscan::dbscan(Z, eps = 0.5, minPts = 5)           # klaszterezés: sűrűségalapú (zajt is jelöl)
mclust::Mclust(Z)                                  # klaszterezés: modellalapú (Gauss-keverék)
df |> mutate(klaszter = km$cluster) |> group_by(klaszter) |> summarise(across(all_of(vals), mean))  # klaszterezés: klaszterprofilok

# ---------------------------------------------------------------------
# 12. TÉRÖKONOMETRIA
# ---------------------------------------------------------------------
terkep <- st_read("terkep.shp")                    # térökonometria: shapefile beolvasása
readRDS("terkep.rds")                              # térökonometria: mentett sf-objektum beolvasása
st_crs(terkep)                                     # térökonometria: vetületi rendszer ellenőrzése
st_transform(terkep, 23700)                        # térökonometria: átvetítés EOV-ra (Magyarország)
st_make_valid(terkep)                              # térökonometria: hibás geometria javítása
left_join(terkep, df, by = "kod")                  # térökonometria: adat hozzákapcsolása a térképhez
ggplot(terkep) + geom_sf(aes(fill = y))            # térökonometria: koroplétatérkép
nb  <- poly2nb(terkep, queen = TRUE)               # térökonometria: szomszédság (queen: közös él vagy csúcs)
nb2 <- poly2nb(terkep, queen = FALSE)              # térökonometria: szomszédság (rook: csak közös él)
nb3 <- knn2nb(knearneigh(st_centroid(st_geometry(terkep)), k = 5))  # térökonometria: k legközelebbi szomszéd
nb4 <- dnearneigh(st_centroid(st_geometry(terkep)), 0, 50000)  # térökonometria: távolságalapú szomszédság
card(nb)                                           # térökonometria: szomszédok száma (0 = sziget!)
lw <- nb2listw(nb, style = "W", zero.policy = TRUE)  # térökonometria: súlymátrix (sorstandardizált)
lag.listw(lw, df$y)                                # térökonometria: térbeli késleltetett változó (Wy)
moran.test(df$y, lw, zero.policy = TRUE)           # térökonometria: globális Moran I (térbeli autokorreláció)
moran.mc(df$y, lw, nsim = 999)                     # térökonometria: Moran I permutációs teszttel
geary.test(df$y, lw)                               # térökonometria: Geary C
moran.plot(df$y, lw)                               # térökonometria: Moran-szórásdiagram
localmoran(df$y, lw)                               # térökonometria: lokális Moran (LISA)
localG(df$y, lw)                                   # térökonometria: Getis-Ord G* (hotspot)
moran.test(residuals(m), lw)                       # térökonometria: OLS-reziduumok térbeli autokorrelációja
lm.RStests(m, lw, test = "all")                    # térökonometria: LM-tesztek (lag vs. error modell választás)
lm.LMtests(m, lw, test = c("LMerr", "LMlag", "RLMerr", "RLMlag"))  # térökonometria: (robusztus) LM-tesztek
sar <- lagsarlm(y ~ x1 + x2, data = df, listw = lw)  # térökonometria: SAR / spatial lag modell
sem <- errorsarlm(y ~ x1 + x2, data = df, listw = lw)  # térökonometria: SEM / spatial error modell
sdm <- lagsarlm(y ~ x1 + x2, data = df, listw = lw, type = "mixed")  # térökonometria: SDM / spatial Durbin modell
sac <- sacsarlm(y ~ x1 + x2, data = df, listw = lw)  # térökonometria: SAC (lag + error együtt)
slx <- lmSLX(y ~ x1 + x2, data = df, listw = lw)   # térökonometria: SLX (csak térbeli késleltetett magyarázók)
summary(sar)                                       # térökonometria: eredmény (rho = térbeli lag-paraméter)
impacts(sar, listw = lw, R = 500)                  # térökonometria: direkt, indirekt és teljes hatás
summary(impacts(sar, listw = lw, R = 500), zstats = TRUE)  # térökonometria: hatások szignifikanciája
LR.Sarlm(sdm, sar)                                 # térökonometria: LR-teszt (SDM vs. SAR egyszerűsítés)
AIC(m, sar, sem, sdm)                              # térökonometria: modellválasztás AIC-vel
bptest.Sarlm(sar)                                  # térökonometria: heteroszkedaszticitás tesztje térbeli modellben
spgwr::gwr.sel(y ~ x1, data = sp_df)               # térökonometria: GWR sávszélesség (földrajzilag súlyozott regresszió)
mutate(df, wx1 = lag.listw(lw, x1))                # térökonometria: térbeli késleltetett magyarázó változó

# ---------------------------------------------------------------------
# 13. PROPENSITY SCORE BECSLÉS
# ---------------------------------------------------------------------
ps <- glm(kezeles ~ x1 + x2 + x3, data = df, family = binomial)  # propensity score: becslés (logit)
df$pscore <- predict(ps, type = "response")        # propensity score: becsült valószínűségek
ggplot(df, aes(pscore, fill = factor(kezeles))) + geom_density(alpha = .5)  # propensity score: common support (átfedés) ábra
m_nn <- matchit(kezeles ~ x1 + x2 + x3, data = df, method = "nearest", distance = "glm")  # propensity score: legközelebbi szomszéd párosítás
matchit(kezeles ~ x1 + x2, data = df, method = "nearest", caliper = 0.2, ratio = 1)       # propensity score: caliper-es párosítás
matchit(kezeles ~ x1 + x2, data = df, method = "nearest", replace = TRUE)                 # propensity score: visszatevéses párosítás
matchit(kezeles ~ x1 + x2, data = df, method = "full")      # propensity score: full matching
matchit(kezeles ~ x1 + x2, data = df, method = "subclass", subclass = 5)  # propensity score: rétegzés
matchit(kezeles ~ x1 + x2, data = df, method = "exact")     # propensity score: egzakt párosítás
matchit(kezeles ~ x1 + x2, data = df, method = "cem")       # propensity score: coarsened exact matching
summary(m_nn)                                      # propensity score: párosítás előtti/utáni egyensúly
match.data(m_nn)                                   # propensity score: párosított minta kinyerése (weights oszloppal)
bal.tab(m_nn, thresholds = c(m = .1))              # propensity score: egyensúly-ellenőrzés (SMD < 0,1)
love.plot(m_nn, abs = TRUE, thresholds = c(m = .1))  # propensity score: Love-plot (standardizált átlagkülönbségek)
plot(m_nn, type = "jitter")                        # propensity score: common support (MatchIt ábra)
plot(m_nn, type = "density")                       # propensity score: változók eloszlása párosítás előtt/után
md <- match.data(m_nn)                             # propensity score: párosított adat
lm(y ~ kezeles, data = md, weights = weights)      # propensity score: ATT becslése párosított mintán
coeftest(lm(y ~ kezeles + x1 + x2, data = md, weights = weights), vcov = vcovCL, cluster = ~subclass)  # propensity score: ATT robusztus SE-vel (párosított minta)
w <- weightit(kezeles ~ x1 + x2, data = df, method = "ps", estimand = "ATE")  # propensity score: IPW súlyok (ATE)
weightit(kezeles ~ x1 + x2, data = df, method = "ps", estimand = "ATT")       # propensity score: IPW súlyok (ATT)
bal.tab(w, thresholds = c(m = .1))                 # propensity score: egyensúly IPW után
lm(y ~ kezeles, data = df, weights = w$weights)    # propensity score: ATE becslése IPW-vel
df$ipw <- ifelse(df$kezeles == 1, 1 / df$pscore, 1 / (1 - df$pscore))  # propensity score: IPW súly kézzel
summary(df$ipw)                                    # propensity score: extrém súlyok ellenőrzése (trimming)
filter(df, pscore > .05, pscore < .95)             # propensity score: trimming (common support megkötése)
mean(df$y[df$kezeles == 1]) - mean(df$y[df$kezeles == 0])  # propensity score: naiv átlagkülönbség (összehasonlításhoz)
marginaleffects::avg_comparisons(lm(y ~ kezeles * (x1 + x2), data = md, weights = weights), variables = "kezeles", wts = "weights")  # propensity score: ATT g-computation
sensemakr::sensemakr(m, treatment = "kezeles")     # propensity score: érzékenység rejtett torzításra
