# ==== 10 FAKTORELEMZÉS ====
# Mikor: rejtett háttérdimenziókat keresel, amelyek "okozzák" a mért változókat
#   (pl. kérdőív: "humán beállítottság" → jó irodalomból és nyelvtanból).
# PCA vs faktor: a PCA összefoglal; a faktorelemzés rejtett okot feltételez. Kisebb magyarázott variancia normális.

KMO(df[, vals]); cortest.bartlett(cor(df[, vals]), n = nrow(df))  # alkalmas-e (lásd 09)
fa.parallel(df[, vals], fa = "fa")          # hány faktor (párhuzamos elemzés)
scree(df[, vals])                           # scree-plot
fa_m <- fa(df[, vals], nfactors = 2, rotate = "varimax", fm = "pa")  # becslés, varimax forgatással
print(fa_m$loadings, cutoff = 0.4)          # faktorsúlyok, a kicsiket elrejtve → ebből nevezed el a faktorokat
fa_m$communality                            # kommunalitás: a változó varianciájának ennyi részét magyarázzák a faktorok
fa.diagram(fa_m)                            # faktorstruktúra ábra
df$faktor1 <- fa_m$scores[, 1]              # faktorértékek további elemzéshez
psych::alpha(df[, vals])                    # Cronbach-alfa: a skála megbízhatósága (> 0,7 jó)

## Forgatás: varimax = korrelálatlan faktorok (alap választás); oblimin = korrelálhatnak.
## CSAPDA: kommunalitás ≥ 1 vagy "Heywood case" figyelmeztetés → túl sok faktor, csökkentsd.
## Mondat: "Két faktor rajzolódik ki: egy reál (matek, fizika, kémia) és egy humán (irodalom, nyelvtan, történelem)."
