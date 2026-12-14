# ==== 09 FŐKOMPONENS-ELEMZÉS (PCA) ====
# Mikor: sok, egymással korreláló mutatóból kevés összefoglaló index kell (pl. "fejlettségi index").
# vals = a felhasznált numerikus oszlopok nevei

# --- Érdemes-e? ---
ggcorrplot::ggcorrplot(cor(df[, vals]))   # erős korrelációk kellenek; a gyengén korrelálót hagyd ki
KMO(df[, vals])                           # KMO > 0,6 (min. 0,5) → alkalmas
cortest.bartlett(cor(df[, vals]), n = nrow(df))  # H0: korrelálatlanok → el kell vetni

# --- Becslés ---
pca <- prcomp(df[, vals], scale. = TRUE)  # standardizálva (eltérő mértékegységek miatt kötelező)
summary(pca)                              # magyarázott variancia (Proportion / Cumulative)
pca$sdev^2                                # sajátértékek – Kaiser: > 1 → megtartjuk
fviz_eig(pca)                             # scree-plot: a "könyökig" tartsd meg
pca$rotation[, 1:2]                       # súlyok: melyik változó mennyire tölt a komponensre → ebből nevezed el
psych::principal(df[, vals], nfactors = 2, rotate = "none")  # ugyanez: komponens–változó korrelációkkal (könnyebb olvasni)
fviz_pca_biplot(pca)                      # biplot: egységek és változók együtt

# --- Index készítése ---
df$index <- pca$x[, 1]                    # első főkomponens mint index
## Előjel tetszőleges: ha a "jó" mutatók negatív súlyúak → df$index <- -pca$x[, 1].
## Gyakran a sima átlag/z-score átlag ugyanazt adja (korreláció ~0,99) → az egyszerűbbet használd.
## Mondat: "Az első főkomponens a 8 mutató varianciájának 62%-át sűríti, minden mutató pozitívan tölt rá → általános fejlettségi index."
## CSAPDA: véletlen adaton is lehet 1 fölötti sajátérték → nézd a KMO-t.
