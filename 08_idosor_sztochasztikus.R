# ==== 08 IDŐSOR: STACIONARITÁS, ARIMA, VAR ====

# --- 1) Stacionaritás (először mindig!) ---
adf.test(y)                   # ADF  – H0: NEM stacioner (egységgyök). p < 0,05 → stacioner
kpss.test(y)                  # KPSS – H0: stacioner. p < 0,05 → NEM stacioner
ndiffs(y)                     # hány differencia kell
## Nem stacioner → differencia: diff(y); árak, árfolyamok → loghozam: diff(log(y))
## CSAPDA: két nem stacioner sort szintben ne regresszálj egymásra (hamis regresszió: magas R², semmi kapcsolat).
##   Jel: R² > Durbin–Watson. Megoldás: differencia, vagy kointegráció (lent).

# --- 2) Autokorreláció ---
Acf(y); Pacf(y)               # ACF q után letörik → MA(q); PACF p után letörik → AR(p)
Box.test(y, lag = 10, type = "Ljung-Box")  # H0: nincs autokorreláció (fehérzaj → nincs mit modellezni)
bgtest(m, order = 4)          # regresszió maradékának autokorrelációja (H0: nincs) → ha van: Newey–West SE

# --- 3) ARIMA ---
fit <- Arima(y, order = c(1, 1, 1), include.constant = TRUE)  # ARIMA(p,d,q); d = differenciák száma
auto.arima(y)                 # automatikus választás (ellenőrzésnek jó, ne vakon fogadd el)
checkresiduals(fit)           # jó modell: a maradék fehérzaj (Ljung–Box p > 0,05)
jarque.bera.test(resid(fit))  # maradék normalitása (H0: normális)
AIC(fit1, fit2); BIC(fit1, fit2)  # több jó modell közül: kisebb jobb
forecast(fit, h = 12) |> autoplot()  # előrejelzés intervallummal
accuracy(forecast(Arima(tanito, order = c(1, 1, 1)), h = 12), teszt)  # mintán kívüli pontosság
## Stacioner ARMA előrejelzése gyorsan az átlaghoz tart → 1–2 időszakra hasznos.
## Szezonális: Arima(y, order = c(1,1,1), seasonal = c(0,1,1)).

# --- 4) Volatilitás (pénzügyi adat) ---
FinTS::ArchTest(resid(fit))   # H0: nincs ARCH-hatás; ha elveti → GARCH: tseries::garch(r, order = c(1, 1))

# --- 5) VAR (több idősor együtt) ---
dY <- diff(Y)                                   # Y: idősor-mátrix; előbb stacionerré!
VARselect(dY, lag.max = 8)$selection            # késleltetés választása
v <- VAR(dY, p = 1, type = "const"); summary(v) # becslés; a gyökök < 1 → stabil
serial.test(v, lags.pt = 5)                     # maradékok autokorrelációja (H0: nincs)
causality(v, cause = "x")$Granger               # Granger: x múltja segíti-e a többi előrejelzését (NEM okság!)
plot(irf(v, impulse = "x", n.ahead = 10))       # impulzusválasz: ha a sáv tartalmazza a 0-t → nincs hatás
plot(fevd(v, n.ahead = 10))                     # előrejelzési hiba felbontása: mennyi jön a saját és a többi sokkból
predict(v, n.ahead = 5)                         # előrejelzés

# --- 6) Kointegráció ---
## Két nem stacioner sor, de a különbségük (lineáris kombinációjuk) stacioner → hosszú távú egyensúly.
adf.test(resid(lm(y1 ~ y2)))                    # Engle–Granger: a maradék stacioner → kointegráltak
summary(ca.jo(Y, type = "trace", K = 2))        # Johansen: hány kointegráló kapcsolat
## Ilyenkor VECM: az igazodási együttható negatív → az eltérés időszakonként ennyi %-a korrigálódik.

# --- 7) Strukturális törés ---
strucchange::breakpoints(y ~ 1)                 # hol tört meg a sor szintje
