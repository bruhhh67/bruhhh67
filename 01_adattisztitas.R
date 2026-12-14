# ==== 01 ADATTISZTÍTÁS ====

# --- Beolvasás, áttekintés ---
read_csv("fajl.csv")                       # CSV
read_csv2("fajl.csv")                      # magyar CSV (pontosvessző, tizedesvessző)
read_excel("fajl.xlsx", sheet = 1)         # Excel
haven::read_sav("fajl.sav")                # SPSS
df <- clean_names(df)                      # oszlopnevek: kisbetű, ékezet és szóköz nélkül
glimpse(df); summary(df)                   # szerkezet, típusok, gyors statisztika

# --- Hiányzó értékek ---
colSums(is.na(df))                         # hány NA oszloponként
drop_na(df, y, x1)                         # NA-s sorok eldobása a fontos változókra
mutate(df, x1 = na_if(x1, -999))           # kódolt hiány → NA
mutate(df, x1_hiany = as.integer(is.na(x1)), x1 = replace_na(x1, median(x1, na.rm = TRUE)))  # pótlás mediánnal + jelző változó
## Pótolni csak ha muszáj; a jelző változót tedd be a regresszióba is.

# --- Duplikátumok ---
df |> count(id, ev) |> filter(n > 1)       # duplikált kulcsok
distinct(df, id, ev, .keep_all = TRUE)     # duplikátumok törlése

# --- Átalakítások ---
mutate(df, x1 = as.numeric(x1))            # típus
mutate(df, x1 = parse_number(x1))          # "1 200 Ft" → 1200
mutate(df, kat = relevel(factor(kat), ref = "Budapest"))  # referenciakategória
mutate(df, d = as.integer(x1 > 0))         # dummy
mutate(df, csop = cut(x1, c(0, 10, 20, Inf)))  # folytonos → kategória
mutate(df, korcsop = case_when(is.na(kor) ~ NA, kor < 30 ~ "fiatal", kor < 60 ~ "kozep", TRUE ~ "idos"))
## CSAPDA: az is.na() sor nélkül a hiányzók az utolsó kategóriába kerülnek!
mutate(df, lx1 = log(x1))                  # log (csak pozitív értékre; 0 esetén log(x1 + 1))
mutate(df, z = as.numeric(scale(x1)))      # z-score: átlag 0, szórás 1
mutate(df, arany = x1 / ossz)              # arányszám (nagyság helyett szerkezet)

# --- Kiugró értékek ---
boxplot.stats(df$x1)$out                   # kiugrók (IQR-szabály)
mutate(df, x1 = pmin(pmax(x1, quantile(x1, .01)), quantile(x1, .99)))  # winsorizálás 1–99%
## Szabály: y alapján NE szűrj; x alapján szabad, ha indokolt – és mondd el, kire érvényes az eredmény.

# --- Táblák összerakása, átformálás ---
left_join(df, df2, by = "id")              # összekapcsolás
bind_rows(df, df2)                         # egymás alá
pivot_longer(df, cols = c(a, b), names_to = "valtozo", values_to = "ertek")  # széles → hosszú
pivot_wider(df, names_from = valtozo, values_from = ertek)                  # hosszú → széles
df |> group_by(kat) |> summarise(atlag = mean(y, na.rm = TRUE), n = n())    # csoportonkénti összesítés

# --- Több tételből egy mutató (pl. kérdőív) ---
mutate(df, index = rowMeans(across(c(k1, k2, k3)), na.rm = TRUE))  # tételek átlaga (lásd még PCA: 09)

set.seed(2026)                             # véletlen lépések elé (minta, bootstrap, kmeans)
