# ==== 06 MODELLKIÉRTÉKELÉS, PREDIKCIÓ, KLASSZIFIKÁCIÓ ====

# --- Modellek összevetése ---
summary(m)$adj.r.squared             # korrigált R² (nagyobb jobb)
AIC(m1, m2); BIC(m1, m2)             # kisebb jobb (csak azonos y mellett!)
sqrt(mean(resid(m)^2))               # RMSE: átlagos hiba y mértékegységében
mean(abs(resid(m)))                  # MAE
## Mintán belül a bonyolultabb modell mindig jobbnak tűnik → előrejelzésnél mintán kívül mérj!

# --- Tanító / teszt minta, keresztvalidáció ---
set.seed(2026); idx <- caret::createDataPartition(df$y, p = .8, list = FALSE)
tanito <- df[idx, ]; teszt <- df[-idx, ]
cv <- train(y ~ x1 + x2, data = tanito, method = "lm", trControl = trainControl(method = "cv", number = 5))
cv$results$RMSE                      # keresztvalidált RMSE – a kisebb a jobb; közel azonosnál az egyszerűbb modell
## LASSO (sok változóból automatikus kiválasztás, csak előrejelzésre):
train(y ~ ., data = tanito, method = "glmnet", preProcess = c("center", "scale"),
      trControl = trainControl(method = "cv", number = 5))

# --- Klasszifikáció (0/1 előrejelzés) ---
lg <- glm(d ~ x1 + x2, data = tanito, family = binomial)   # logit a tanító mintán (lásd 04)
p <- predict(lg, newdata = teszt, type = "response")
confusionMatrix(factor(p > .5, labels = c("nem", "igen")), factor(teszt$d, labels = c("nem", "igen")), positive = "igen")
## CSAPDA: positive = nélkül a "nem" lesz a pozitív osztály!
## Szenzitivitás: a valódi "igen"-ek hány %-át találjuk el. Specificitás: a "nem"-ek hány %-át.
r <- roc(teszt$d, p); auc(r); plot(r)  # AUC: 0,5 = találgatás, 0,7–0,8 elfogadható, 0,8+ jó
## Küszöb: ha egy elmulasztott eset (FN) 10× drágább egy téves riasztásnál (FP),
## optimális küszöb ≈ FP / (FP + FN) = 1/11 ≈ 0,09 – nem 0,5!
## Ritka eseménynél a pontosság (accuracy) félrevezető → AUC, szenzitivitás.
