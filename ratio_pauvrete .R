# ==============================================================================
# الحالة الثانية (CAS n° 2): القيم المفقودة بين 5% و 30% (ملف Ratio_pauvreté)
# ==============================================================================
library(zoo)

# 1. ربط البيانات وحفظ أسماء الدول جانباً
df2 <- Ratio_pauvreté
pays <- df2[[1]] 

# 2. تدوير المصفوفة (Transposition) وتحويل جميع القيم إلى أرقام (Numeric)
df2_trans <- as.data.frame(t(df2[, -1]))
df2_trans <- as.data.frame(lapply(df2_trans, function(x) suppressWarnings(as.numeric(as.character(x)))))
colnames(df2_trans) <- make.names(pays, unique = TRUE)

# 3. التقرير التشخيصي: حساب نسبة القيم المفقودة (%) لكل دولة بعد التدوير
taux_na <- round(colMeans(is.na(df2_trans)) * 100, 2)

rapport_df2 <- data.frame(
  Pays_Variable = names(taux_na),
  Valides = colSums(!is.na(df2_trans)),
  Manquantes = colSums(is.na(df2_trans)),
  Pourcentage_NA = taux_na,
  Decision = ifelse(taux_na > 30, "حذف المتغير (> 30%)", "تعويض القيم (5% - 30%)")
)
print(rapport_df2)

# 4. استبعاد المتغيرات (الدول) التي تتجاوز نسبة القيم المفقودة فيها 30%
df2_clean <- df2_trans[, taux_na <= 30]
cat("\nعدد المتغيرات المتبقية للتعويض (<= 30% NA):", ncol(df2_clean), "\n")

# 5. تطبيق طرق التعويض الخمس المقابلة لـ SPSS:

# أ. التعويض بمتوسط السلسلة (Moyenne de la série)
imp_moyenne <- as.data.frame(lapply(df2_clean, function(x) {
  ifelse(is.na(x), mean(x, na.rm = TRUE), x)
}))

# ب. التعويض بمتوسط النقاط المجاورة (Moyenne des points adjacents)
imp_adjacents <- as.data.frame(na.fill(na.approx(df2_clean, maxgap = 1, na.rm = FALSE), "extend"))

# ج. التعويض بالوسيط (Médiane)
imp_mediane <- as.data.frame(lapply(df2_clean, function(x) {
  ifelse(is.na(x), median(x, na.rm = TRUE), x)
}))

# د. التعويض بالاستيفاء الخطي (Interpolation linéaire)
imp_interpolation <- as.data.frame(na.approx(df2_clean, na.rm = FALSE))

# هـ. التعويض بالاتجاه الخطي عند النقطة (Tendance linéaire au point)
imp_tendance <- as.data.frame(lapply(df2_clean, function(y) {
  t <- seq_along(y)
  modele <- lm(y ~ t)
  ifelse(is.na(y), predict(modele, newdata = data.frame(t = t)), y)
}))

# 6. عرض التقرير التشخيصي والجدول النهائي بعد التعويض بالاتجاه الخطي
View(rapport_df2)
View(imp_tendance)

