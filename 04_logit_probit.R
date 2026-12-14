# ==== 04 BINÁRIS y: LPM, LOGIT, PROBIT ====
# Mikor: y 0/1 (munkanélküli-e, csődbe ment-e, szegény-e). Az együttható valószínűség-különbség.

# --- Lineáris valószínűségi modell (LPM) – a legkönnyebben elmondható ---
feols(d ~ x1 + x2, data = df, vcov = "hetero")   # b = SZÁZALÉKPONTOS különbség; robusztus SE kötelező
## Mondat: "a dohányzók körében az esemény valószínűsége átlagosan 7,8 százalékponttal kisebb".

# --- Logit / probit ---
lg <- feglm(d ~ x1 + x2, data = df, family = binomial("logit"))   # logit
pb <- feglm(d ~ x1 + x2, data = df, family = binomial("probit"))  # probit
avg_slopes(lg)                                   # átlagos marginális hatás (AME) – EZT értelmezd (százalékpont)
exp(coef(lg))                                    # esélyhányados (odds ratio): > 1 növeli, < 1 csökkenti az esélyt
predict(lg, newdata = uj, type = "response")     # becsült valószínűség
## A nyers logit-együtthatónak csak az előjelét értelmezd. Az LPM b és a logit AME általában szinte azonos →
## a dián mutasd az LPM-et, a logitot ellenőrzésként.

# --- Illeszkedés ---
fitstat(lg, "pr2")                               # pszeudo-R² (nagyobb jobb)
mean((df$d - fitted(lg))^2)                      # Brier-pontszám (kisebb jobb)
## Becsült valószínűségek Y szerint: minél jobban szétválnak, annál jobb a modell:
ggplot(df, aes(fitted(lg), fill = factor(d))) + geom_histogram(alpha = .5, position = "identity")

# --- Egyéb y-típusok (ha kell) ---
glm(db ~ x1, data = df, family = poisson)        # darabszám (pl. hány baleset)
