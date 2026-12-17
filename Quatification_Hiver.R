# ==============================================================================
# الحالة الثالثة (CAS n° 3): تحليل الأنماط + EM + الانحدار + التعويض المتعدد (5 مرات)
# الملف: Quatification_Hiver
# ==============================================================================
library(VIM)
library(mice)

# 1. تحديد المتغيرات الكمية الـ 11 المدروسة في العرض التقديمي
vars_quant <- c("Nombredhabitants", "Nombredefamille", "dimanche", "lundi", 
                "mardi", "mercredi", "jeudi", "vendredi", "samedi", "pain", 
                "Nombredebaguettedepain")

data_q <- as.data.frame(Quatification_Hiver[, vars_quant])

# تحويل الأعمدة التي قُرئت كنصوص (بسبب الفاصلة العشرية الفرنسية) إلى أرقام (Numeric)
data_q <- as.data.frame(lapply(data_q, function(x) {
  if (is.character(x)) as.numeric(gsub(",", ".", x)) else as.numeric(x)
}))

# 2. التقرير التشخيصي الشامل (عدد القيم المفقودة، نسبتها، المتوسط، والانحراف المعياري)
rapport_df3 <- data.frame(
  Variable = names(data_q),
  Valides = colSums(!is.na(data_q)),
  Manquantes = colSums(is.na(data_q)),
  Pourcentage_NA = round(colMeans(is.na(data_q)) * 100, 2),
  Moyenne = round(sapply(data_q, mean, na.rm = TRUE), 3),
  Ecart_Type = round(sapply(data_q, sd, na.rm = TRUE), 3)
)
print(rapport_df3)

# 3. رسم مخطط أنماط القيم المفقودة (يعادل Motifs de valeur manquante في SPSS)
windows(width = 10, height = 6)
aggr(data_q, col = c("navyblue", "red"), numbers = TRUE, sortVars = TRUE,
     labels = names(data_q), cex.axis = 0.7, gap = 3,
     ylab = c("نسبة القيم المفقودة (%)", "أنماط الفقدان (Motifs)"))

# 4. الطريقة الأولى: التعويض بالانحدار الخطي (Méthode de Régression)
imp_reg <- mice(data_q, method = "norm.predict", m = 1, maxit = 1, printFlag = FALSE)
data_Regression <- complete(imp_reg)

# 5. الطريقة الثانية: تعظيم التوقع / الانحدار العشوائي (EM / Stochastic Regression)
imp_em <- mice(data_q, method = "norm.nob", m = 1, maxit = 5, seed = 123, printFlag = FALSE)
data_EM <- complete(imp_em)

# 6. الطريقة الثالثة: التعويض المتعدد التلقائي (Imputation Multiple: m = 5 مرات)
imp_multiple <- mice(data_q, m = 5, maxit = 5, seed = 123, printFlag = FALSE)

# 7. جدول المقارنة النهائي بين متوسطات البيانات الأصلية والتعويضات الخمسة
comparaison_moyennes <- rbind(
  Donnees_Origine = round(colMeans(data_q, na.rm = TRUE), 3),
  Imputation_1    = round(colMeans(complete(imp_multiple, 1)), 3),
  Imputation_2    = round(colMeans(complete(imp_multiple, 2)), 3),
  Imputation_3    = round(colMeans(complete(imp_multiple, 3)), 3),
  Imputation_4    = round(colMeans(complete(imp_multiple, 4)), 3),
  Imputation_5    = round(colMeans(complete(imp_multiple, 5)), 3)
)

# إضافة صف المتوسط المدمج (Combiné)
comparaison_moyennes <- rbind(comparaison_moyennes, 
                              Combine = round(colMeans(comparaison_moyennes[2:6, ]), 3))

print(as.data.frame(comparaison_moyennes))

# عرض التقرير وجدول المقارنة في نافذة البيانات
View(rapport_df3)
View(comparaison_moyennes)
install.packages(c("VIM", "mice"))

