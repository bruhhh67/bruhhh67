# ==== 03 OLS REGRESSZIÓ ====
# Mikor: y folytonos, és azt nézed, mely x-ek járnak együtt vele, a többi rögzítése mellett.

# --- Becslés (fixest: egyszerre robusztus SE) ---
m <- feols(y ~ x1 + x2, data = df, vcov = "hetero")      # OLS robusztus (HC1) SE-vel – EZ legyen az alap
feols(y ~ x1 + x2, data = df, cluster = ~regio)          # klaszterezett SE (csoportos adat)
feols(y ~ x1 + i(kat, ref = "Budapest"), data = df, vcov = "hetero")  # kategória-dummyk, választott referenciával
feols(y ~ x1 + x2 | megye, data = df, vcov = "hetero")   # fix hatás (megye-dummyk)
etable(m1, m2, m3)                                       # modellek egymás mellett
## Ugyanez lm-mel: m <- lm(y ~ x1 + x2, df); coeftest(m, vcov = vcovHC(m, type = "HC1"))

# --- A kimenet olvasása ---
## Együttható: "x1 egységnyi növekedése mellett y átlagosan b-vel magasabb, a többi változatlansága mellett".
## Csillag / p < 0,05: szignifikáns. R²: a modell a szóródás ennyi %-át magyarázza (társadalmi adatnál 0,2–0,5 is jó).
## Konstanst nem kell értelmezni.

# --- Függvényforma ---
feols(log(y) ~ x1, df)               # log–szint:  x1 +1 → y kb. 100·b %-kal magasabb
feols(y ~ log(x1), df)               # szint–log:  x1 +1% → y b/100 egységgel magasabb
feols(log(y) ~ log(x1), df)          # log–log:    x1 +1% → y b %-kal magasabb (rugalmasság)
## Dummy log(y)-ban: pontosan 100·(exp(b) − 1) %. R²-t csak azonos y mellett hasonlíts!
feols(y ~ x1 + I(x1^2), df)          # négyzetes tag (I() kötelező!) – fordulópont: −b1 / (2·b2)
feols(y ~ x1 * x2, df)               # interakció: x1 hatása x2-től függ
feols(y ~ lspline::lspline(x1, c(25, 50)), df)  # szakaszos lineáris: minden b a saját szakaszán

# --- Tesztek ---
wald(m, keep = "kat")                # együttes teszt egy változócsoportra (H0: mind 0)
linearHypothesis(lm(y ~ x1 + x2, df), "x1 = x2")  # két együttható egyenlő-e
anova(m_kicsi, m_nagy)               # beágyazott modellek F-próbája (lm-mel; ugyanazon a mintán!)

# --- Diagnosztika (lm-modellre) ---
m_lm <- lm(y ~ x1 + x2, data = df)
vif(m_lm)                            # multikollinearitás: > 5–10 gond (x és x², interakció esetén normális)
bptest(m_lm)                         # heteroszkedaszticitás (H0: homoszk.) → ha elveti: robusztus SE
resettest(m_lm)                      # rossz függvényforma (H0: jó)
par(mfrow = c(2, 2)); plot(m_lm)     # reziduum-ábrák: görbe = rossz forma, tölcsér = heteroszk.
which(cooks.distance(m_lm) > 4 / nobs(m_lm))  # befolyásos megfigyelések → nélkülük is futtasd
## Multikollinearitás: a b nem torzul, csak az SE nő. Ha fontos változó nem szignifikáns, de a VIF alacsony →
## gyakran rossz a függvényforma (nézd meg lowess-szel).

# --- Előrejelzés ---
predict(m_lm, newdata = uj, interval = "confidence")  # az ÁTLAG sávja (szűk)
predict(m_lm, newdata = uj, interval = "prediction")  # EGY új egység sávja (széles)

# --- Oksági óvatosság ---
## Kihagyott változó torzítás: ha egy kihagyott z hat y-ra ÉS együtt jár x-szel, b torzított.
## Jó kontroll: x előtt meghatározott, y-ra ható változó. Rossz kontroll: amin keresztül x hat (mediátor).
## Robusztusság: kontrollok fokozatos bővítése; ha b stabil, meggyőzőbb.
## Mondat a diára: "A felsőfokúak aránya 1 százalékponttal magasabb → az egy főre jutó jövedelem átlagosan
##   40 ezer Ft-tal magasabb, a munkanélküliség rögzítése mellett (p < 0,01)."
