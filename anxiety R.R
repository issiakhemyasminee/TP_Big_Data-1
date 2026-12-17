# 1. استيراد البيانات
library(readr)
Anxiety <- read_delim("C:/Users/Lenovo/Downloads/Anxiety.csv", 
                      delim = ";", escape_double = FALSE, trim_ws = TRUE, show_col_types = FALSE)

# 2. تحديد المتغيرات المستقلة وحساب مربع مسافة ماهالانوبيس (MD^2)
vars <- Anxiety[, c("anxiety", "poscope", "negcope")]

Anxiety$MAH_1 <- mahalanobis(x = vars, 
                             center = colMeans(vars), 
                             cov = cov(vars))

# 3. استخراج الإحصاءات الوصفية للمسافة (مطابقة لجدول Statistiques des résidus في SPSS)
cat("Minimum :", round(min(Anxiety$MAH_1), 3), "\n")
cat("Maximum :", round(max(Anxiety$MAH_1), 3), "\n")
cat("Moyenne :", round(mean(Anxiety$MAH_1), 3), "\n")
cat("Ecart type :", round(sd(Anxiety$MAH_1), 3), "\n\n")

# 4. حساب قيمة الاحتمالية (p-value) واستخراج الحالات الشاذة (p <= 0.001)
Anxiety$Sig <- 1 - pchisq(Anxiety$MAH_1, df = 3)

outliers <- subset(Anxiety, Sig <= 0.001)
print(outliers[, c("anxiety", "poscope", "negcope", "MAH_1", "Sig")])

# 5. ترتيب البيانات تصاعدياً وحساب القيم المتوقعة لكاي تربيع (طريقة Arfin 2015)
Anxiety_sorted <- Anxiety[order(Anxiety$MAH_1), ]
n <- nrow(Anxiety_sorted)
Anxiety_sorted$P <- ((1:n) - 0.5) / n
Anxiety_sorted$chisq <- qchisq(Anxiety_sorted$P, df = 3)

# 6. رسم المخطط البياني في نافذة مستقلة واضحة لتجنب خطأ الهوامش
windows(width = 8, height = 6)
par(mar = c(5, 5, 4, 2))

plot(x = Anxiety_sorted$MAH_1, 
     y = Anxiety_sorted$chisq,
     main = "Tracé Q-Q Khi-deux de Mahalanobis Distance",
     xlab = "Valeur observée (MD^2)",
     ylab = "Valeur Khi-deux attendue",
     pch = 1, col = "black")

# إضافة الخط المرجعي للتوزيع النظري
abline(0, 1, col = "red", lwd = 2)

# إظهار أرقام الحالات الثلاث الأكثر تطرفاً (1127، 1128، 1129)
top3_indices <- (n - 2):n
text(x = Anxiety_sorted$MAH_1[top3_indices], 
     y = Anxiety_sorted$chisq[top3_indices], 
     labels = top3_indices, 
     pos = 2, col = "blue", cex = 0.9)

# 7. عرض الجدول النهائي المرتب
View(Anxiety_sorted)

# استبعاد الحالات الشاذة (p <= 0.001) والاحتفاظ بالحالات الصالحة للتحليل
Anxiety_clean <- subset(Anxiety, Sig > 0.001)
cat("حجم العينة الصالحة بعد التنظيف:", nrow(Anxiety_clean), "\n")

