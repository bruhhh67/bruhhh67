# ==== 11 KLASZTEREZÉS ====
# Mikor: egységek (megyék, ügyfelek, országok) csoportosítása hasonlóság alapján – tipológia.

Z <- scale(df[, vals])                     # standardizálás – eltérő mértékegységnél kötelező
## Ha a nagyság elnyomja a mintázatot (nagy vs kis vásárlók): arányokkal dolgozz (tétel / összes),
## vagy a sorátlaghoz viszonyíts: sweep(df[, vals], 1, rowMeans(df[, vals]), "/") - 1

# --- K-közép ---
set.seed(2026)
km <- kmeans(Z, centers = 4, nstart = 100) # nstart: sok kezdés → stabil eredmény
km$size; km$centers                        # klaszterméretek, középpontok (standardizált: + átlag fölött, − alatt)
km$betweenss / km$totss                    # a klaszterek a szóródás ennyi %-át magyarázzák
fviz_cluster(km, data = Z)                 # ábra a főkomponensek terében

# --- Hány klaszter? (több mutató, és legyen értelmezhető) ---
fviz_nbclust(Z, kmeans, method = "wss")         # könyökszabály
fviz_nbclust(Z, kmeans, method = "silhouette")  # sziluett (nagyobb jobb)
fviz_nbclust(Z, kmeans, method = "gap_stat")    # gap-statisztika
plot(silhouette(km$cluster, dist(Z)))           # sziluett-ábra: negatív érték = rossz helyen lévő egység
## Valós adatnál a mutatók gyakran ellentmondanak → dönts értelmezhetőség alapján is, és mondd el.

# --- Hierarchikus ---
rownames(Z) <- df$nev                      # címkék a dendrogramra
hc <- hclust(dist(Z), method = "ward.D2")  # Ward: kiegyensúlyozott klaszterek (más: "complete", "average", "single")
plot(hc, hang = -1); rect.hclust(hc, k = 4)  # dendrogram, 4 klaszter bekeretezve
cutree(hc, k = 4)                          # klaszter-hozzárendelés
cor(dist(Z), cophenetic(hc))               # kofenetikus korreláció: mennyire hű a dendrogram (1-hez közel jó)

# --- Klaszterek leírása (ez kell a diára!) ---
df |> mutate(kl = km$cluster) |> group_by(kl) |> summarise(across(all_of(vals), mean), n = n())  # klaszterprofilok
summary(lm(df$x1 ~ factor(km$cluster)))$r.squared   # mennyire különíti el a klaszterezés x1-et
prop.table(table(df$regio, km$cluster), 2)          # külső változó megoszlása klaszterenként
pam(Z, k = 4)                              # k-medoid: kiugró értékekre robusztusabb
flexclust::randIndex(km$cluster, cutree(hc, 4))  # két klaszterezés egyezése (ARI: 1 = azonos, 0 = véletlen)
## Mondat: "Négy megyetípus: (1) fejlett nagyvárosi, (2) ipari, (3) agrár, (4) leszakadó – a 4. a megyék 20%-a."
