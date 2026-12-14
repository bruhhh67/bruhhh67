# ==== 12 TÉRÖKONOMETRIA ====
# Mikor: területi adat (megye, járás, település), és a szomszédok hasonlítanak egymásra.

# --- Térkép ---
terkep <- st_read("terkep.shp")                     # shapefile beolvasása
terkep <- left_join(terkep, df, by = "kod")         # adat hozzákapcsolása
ggplot(terkep) + geom_sf(aes(fill = y))             # színezett térkép

# --- Szomszédság és súlymátrix ---
nb <- poly2nb(terkep, queen = TRUE)                 # szomszéd: közös határ vagy csúcs
lw <- nb2listw(nb, style = "W", zero.policy = TRUE) # sorstandardizált súlymátrix
## card(nb) == 0 → sziget (szomszéd nélküli egység) – ezért kell a zero.policy.

# --- Van-e térbeli autokorreláció? ---
moran.test(terkep$y, lw, zero.policy = TRUE)        # globális Moran I: > 0 és p < 0,05 → hasonlók a szomszédok
moran.plot(terkep$y, lw)                            # Moran-szórásdiagram
localmoran(terkep$y, lw)                            # lokális (LISA): hol vannak forró/hideg pontok
moran.test(resid(m), lw)                            # az OLS-maradékban is van? → térbeli modell kell

# --- Térbeli modellek ---
lm.RStests(m, lw, test = "all")                     # LM-tesztek: lag vagy error modell? (a robusztus változat dönt)
sar <- lagsarlm(y ~ x1 + x2, data = terkep, listw = lw)    # lag: a szomszédok y-ja hat (rho)
sem <- errorsarlm(y ~ x1 + x2, data = terkep, listw = lw)  # error: a hibák korrelálnak (lambda)
summary(impacts(sar, listw = lw, R = 500), zstats = TRUE)  # SAR-nál a hatás: direkt + tovagyűrűző (indirekt)
AIC(m, sar, sem)                                    # modellválasztás
## Mondat: "A szomszédos járások munkanélkülisége erősen együtt mozog (Moran I = 0,55, p < 0,001)."
