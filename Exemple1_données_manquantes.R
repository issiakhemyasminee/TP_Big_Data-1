# ==============================================================================
# الحالة الأولى (CAS n° 1): معدل القيم المفقودة أقل من 5% (التقرير التشخيصي + الحذف)
# ==============================================================================

# 1. ربط البيانات من الجدول المستورد بالاسم الدقيق الظاهر في Environment
df1 <- `Exemple1_données_manquantes_2_`

# 2. التقرير التشخيصي: حساب عدد ونسبة القيم المفقودة في كل متغير
rapport_df1 <- data.frame(
  Variable = names(df1),
  Valides = colSums(!is.na(df1)),
  Manquantes = colSums(is.na(df1)),
  Pourcentage_NA = round(colMeans(is.na(df1)) * 100, 2)
)
print(rapport_df1)

# 3. إنشاء متغير مؤشر للقيم المفقودة (يعادل NMISS و Recoder: 1 للمفقود، 0 للصالح)
df1$Indicateur_NA <- ifelse(is.na(df1$Copie), 1, 0)

# 4. إنشاء متغير مؤشر للقيم الصالحة (يعادل NVALID: 1 للصالح، 0 للمفقود)
df1$filter_valide <- ifelse(!is.na(df1$Copie), 1, 0)

# 5. استخراج البيانات الصالحة فقط وحذف المشاهدات المفقودة (لأن النسبة < 5%)
df1_valides <- subset(df1, !is.na(Copie))

cat("\n--- ملخص المعالجة ---\n")
cat("عدد الحالات الأصلية (Total initial):", nrow(df1), "\n")
cat("عدد الحالات الصالحة المتبقية (Total valide):", nrow(df1_valides), "\n")

# عرض التقرير والجدول النهائي
View(rapport_df1)
View(df1_valides)
