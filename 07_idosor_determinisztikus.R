# ==== 07 IDŐSOR: TREND ÉS SZEZONALITÁS ====

# --- Idősor-objektum, ábra ---
y <- ts(df$ertek, start = c(2010, 1), frequency = 12)   # havi = 12, negyedéves = 4, éves = 1
autoplot(y); ggseasonplot(y)                            # ábra, szezonális ábra
diff(y); diff(y, lag = 12); diff(log(y))                # differencia, éves változás, növekedési ütem

# --- Trendek ---
t <- seq_along(y)
lm(y ~ t)                     # lineáris: "időszakonként átlagosan b-vel nőtt"
lm(log(y) ~ t)                # exponenciális: exp(b) = 1,14 → "időszakonként átlagosan 14%-kal nőtt"
lm(y ~ t + I(t^2))            # kvadratikus (gyorsuló/lassuló); fordulópont: −b1 / (2·b2)
lm(y ~ t * szakasz)           # trendtörés: szakaszonként más szint és meredekség
## Lineáris vs exponenciális összevetése: NE R²-tel (más az y), hanem az eredeti skálán számolt hibával:
sqrt(mean((y - fitted(lm(y ~ t)))^2)); sqrt(mean((y - exp(fitted(lm(log(y) ~ t))))^2))

# --- Szezonalitás ---
## Additív: a kilengés állandó nagyságú → lm(y ~ t + factor(cycle(y)))
## Multiplikatív: a kilengés a szinttel arányos → lm(log(y) ~ t + factor(cycle(y))), exp(b):
##   "novemberben átlagosan 50%-kal magasabb, mint a referenciahónapban, azonos trend mellett".
lm(y ~ t + factor(cycle(y)))  # trend + szezon-dummyk (az együttható a REFERENCIA-hónaphoz mért eltérés)
tslm(y ~ trend + season)      # ugyanez a forecast csomaggal (előrejelzéshez kényelmes)
## Trendtől vett szezonális eltérés (összegük 0): contrasts(df$honap) <- contr.sum(12) a regresszió előtt.
plot(decompose(y))            # felbontás: trend + szezon + maradék
plot(stl(y, s.window = "periodic"))  # robusztusabb felbontás
seasadj(stl(y, s.window = "periodic"))  # szezonálisan kiigazított idősor

# --- Simítás és egyszerű előrejelzés ---
forecast::ma(y, order = 12)   # mozgóátlag
forecast(ets(y), h = 12)      # exponenciális simítás, automatikus
snaive(y, h = 12)             # benchmark: tavalyi azonos hónap – ezt kell megverni!
## Jó modell maradéka: 0 körül, állandó sávban, mintázat nélkül. A trend hosszú kivetítése kockázatos.
