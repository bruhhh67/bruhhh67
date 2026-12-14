# ==== 05 KVANTILIS REGRESSZIÓ ====
# Mikor: nem az átlag, hanem az eloszlás alja/teteje érdekel (szegények vs gazdagok, nagy károk),
#   vagy sok a kiugró érték (a medián-regresszió robusztus).

rq(y ~ x1 + x2, tau = 0.5, data = df)                       # medián-regresszió
summary(rq(y ~ x1 + x2, tau = 0.9, data = df), se = "boot") # 90%-os kvantilis, bootstrap SE
summary(rq(y ~ x1, tau = .5, data = df), se = "nid")        # heteroszkedaszticitásra robusztus SE (nagy mintán ez az alap)
plot(summary(rq(y ~ x1 + x2, tau = 1:9/10, data = df)))     # együtthatók a kvantilisek mentén (piros = OLS)
predict(rq(y ~ x1, tau = .9, data = df), newdata = uj)      # előrejelzés adott kvantilisre

## Értelmezés (tau = 0,9): "x1 egységnyi növekedése mellett y 90%-os kvantilise b-vel magasabb".
## Ha az együttható a kvantilisekkel nő → a felső részen erősebb a hatás (nyíló olló).
## Ha végig az OLS közelében marad → az OLS elég.
## Példa: a medián kár nem tér el nemek szerint, a 95%-os kvantilis igen → a kockázat a nagy károkban van.
## Tanulság (Anscombe): azonos átlag, szórás, R² mellett is teljesen más lehet az adat → mindig ábrázolj!
