# ==== 02 LEÍRÓ STATISZTIKA ÉS PRÓBÁK ====

# --- Leíró ---
datasummary(y + x1 ~ Mean + SD + Min + Median + Max + N, data = df)  # leíró tábla (modelsummary)
psych::describe(df$y)                      # ferdeség, csúcsosság is
## Ferdeség > 0: jobbra elnyúló (jövedelem, ár) → mediánt is mondd, és fontold meg a logot.
quantile(df$y, c(.1, .5, .9), na.rm = TRUE)  # kvantilisek
table(df$kat); prop.table(table(df$kat))   # gyakoriság, arány
tabyl(df, kat1, kat2)                      # kereszttábla
cor(df[, c("y", "x1", "x2")], use = "complete.obs")  # korrelációs mátrix
weighted.mean(df$y, df$suly)               # súlyozott átlag (pl. népességgel)

# --- Ábrák ---
ggplot(df, aes(y)) + geom_histogram()      # eloszlás
ggplot(df, aes(kat, y)) + geom_boxplot()   # csoportok összevetése
ggplot(df, aes(x1, y)) + geom_point() + geom_smooth(method = "loess")  # kapcsolat alakja (lowess)
## A lowess megmutatja, egyenes-e a kapcsolat → ebből választasz függvényformát (log, négyzetes tag).

# --- Próbák (először mondd ki a H0-t!) ---
t.test(y ~ csoport, data = df)             # két csoport átlaga (H0: egyenlő)
t.test(df$y, mu = 100)                     # egy átlag adott értékhez
wilcox.test(y ~ csoport, data = df)        # ugyanez nem normális / kis mintára
summary(aov(y ~ kat, data = df))           # ANOVA: több csoport átlaga (H0: mind egyenlő)
TukeyHSD(aov(y ~ kat, data = df))          # ANOVA után: melyik pár tér el
chisq.test(table(df$a, df$b))              # két kategóriás változó függetlensége (H0: független)
sqrt(chisq.test(table(df$a, df$b))$statistic / (nrow(df) * (min(dim(table(df$a, df$b))) - 1)))  # Cramér-V: kapcsolat erőssége (0–1)
cor.test(df$x1, df$y)                      # korreláció szignifikanciája
shapiro.test(df$y)                         # normalitás (H0: normális)
prop.test(45, 100, p = 0.5)                # arány tesztelése

# --- Standard hiba, CI kézzel ---
se <- sd(df$y) / sqrt(nrow(df))            # átlag standard hibája
mean(df$y) + c(-1.96, 1.96) * se           # 95%-os konfidencia-intervallum
## Mondat: "95%-os megbízhatósággal az átlag X és Y közé esik."
## Bootstrap SE (bármely statisztikára, pl. mediánra):
sd(replicate(1000, median(sample(df$y, replace = TRUE))))
