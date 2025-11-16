
library(ggplot2)
library(dplyr)
library(broom)

data <- read.csv("data_pendapatan.csv")

data <- na.omit(data)

cat("===================================================================\n")
cat("ANALISIS REGRESI LINEAR SEDERHANA\n")
cat("MODEL: Kebahagiaan ~ Pendapatan\n")
cat("===================================================================\n\n")


model_regresi <- lm(kebahagiaan ~ pendapatan, data = data)

cat("RINGKASAN MODEL REGRESI:\n")
cat("===================================================================\n")
print(summary(model_regresi))


koefisien <- coef(model_regresi)
intercept <- koefisien[1]
slope <- koefisien[2]

cat("\n===================================================================\n")
cat("PERSAMAAN REGRESI LINEAR\n")
cat("===================================================================\n")
cat("Kebahagiaan =", round(intercept, 4), "+", round(slope, 4), "* Pendapatan\n\n")


tidy_model <- tidy(model_regresi)
cat("TABEL KOEFISIEN REGRESI:\n")
cat("===================================================================\n")
print(tidy_model)

cat("\n")

glance_model <- glance(model_regresi)
cat("STATISTIK MODEL:\n")
cat("===================================================================\n")
print(glance_model)

cat("\n")

augment_model <- augment(model_regresi)
cat("CONTOH DATA PREDIKSI DAN RESIDUAL (5 data pertama):\n")
cat("===================================================================\n")
print(head(augment_model, 5))


cat("\n===================================================================\n")
cat("TABEL ANOVA\n")
cat("===================================================================\n")
anova_result <- anova(model_regresi)
print(anova_result)


cat("\n===================================================================\n")
cat("INTERVAL KEPERCAYAAN 95% UNTUK KOEFISIEN\n")
cat("===================================================================\n")
conf_intervals <- confint(model_regresi)
print(conf_intervals)


cat("\n===================================================================\n")
cat("CONTOH PREDIKSI\n")
cat("===================================================================\n")

pendapatan_baru <- data.frame(pendapatan = c(2, 4, 6, 8))

prediksi <- predict(model_regresi, 
                    newdata = pendapatan_baru, 
                    interval = "confidence", 
                    level = 0.95)

hasil_prediksi <- cbind(pendapatan_baru, prediksi)
cat("\nPrediksi Kebahagiaan untuk berbagai tingkat Pendapatan:\n")
print(hasil_prediksi)


r_squared <- summary(model_regresi)$r.squared
adj_r_squared <- summary(model_regresi)$adj.r.squared
f_statistic <- summary(model_regresi)$fstatistic[1]
p_value_model <- pf(summary(model_regresi)$fstatistic[1],
                     summary(model_regresi)$fstatistic[2],
                     summary(model_regresi)$fstatistic[3],
                     lower.tail = FALSE)
std_error <- summary(model_regresi)$sigma

cat("\n===================================================================\n")
cat("INTERPRETASI HASIL REGRESI\n")
cat("===================================================================\n\n")

cat("1. PERSAMAAN REGRESI:\n")
cat("   Kebahagiaan =", round(intercept, 4), "+", round(slope, 4), "* Pendapatan\n\n")
cat("   Interpretasi:\n")
cat("   - Intercept (", round(intercept, 4), "): Nilai kebahagiaan ketika pendapatan = 0\n")
cat("   - Slope (", round(slope, 4), "): Setiap kenaikan 1 unit pendapatan,\n")
cat("     kebahagiaan akan meningkat sebesar", round(slope, 4), "unit\n\n")

cat("2. KOEFISIEN DETERMINASI (R²):\n")
cat("   R² =", round(r_squared, 4), "\n")
cat("   Adjusted R² =", round(adj_r_squared, 4), "\n\n")
cat("   Interpretasi:\n")
cat("   -", round(r_squared * 100, 2), "% variasi dalam kebahagiaan dapat dijelaskan\n")
cat("    oleh variabel pendapatan\n")
cat("   -", round((1 - r_squared) * 100, 2), "% sisanya dijelaskan oleh faktor lain\n")
if (r_squared >= 0.70) {
  cat("   - Model memiliki DAYA PREDIKSI YANG SANGAT BAIK\n\n")
} else if (r_squared >= 0.50) {
  cat("   - Model memiliki DAYA PREDIKSI YANG BAIK\n\n")
} else if (r_squared >= 0.30) {
  cat("   - Model memiliki DAYA PREDIKSI YANG CUKUP\n\n")
} else {
  cat("   - Model memiliki DAYA PREDIKSI YANG LEMAH\n\n")
}

cat("3. SIGNIFIKANSI KOEFISIEN REGRESI:\n")
cat("   Intercept:\n")
cat("   - Estimate:", round(tidy_model$estimate[1], 4), "\n")
cat("   - Std. Error:", round(tidy_model$std.error[1], 4), "\n")
cat("   - t-value:", round(tidy_model$statistic[1], 4), "\n")
cat("   - p-value:", format(tidy_model$p.value[1], scientific = TRUE), "\n\n")

cat("   Slope (Pendapatan):\n")
cat("   - Estimate:", round(tidy_model$estimate[2], 4), "\n")
cat("   - Std. Error:", round(tidy_model$std.error[2], 4), "\n")
cat("   - t-value:", round(tidy_model$statistic[2], 4), "\n")
cat("   - p-value:", format(tidy_model$p.value[2], scientific = TRUE), "\n\n")

if (tidy_model$p.value[2] < 0.001) {
  cat("   Kesimpulan: Koefisien pendapatan SANGAT SIGNIFIKAN (p < 0.001)\n")
  cat("   Pendapatan memiliki pengaruh yang signifikan terhadap kebahagiaan\n\n")
} else if (tidy_model$p.value[2] < 0.05) {
  cat("   Kesimpulan: Koefisien pendapatan SIGNIFIKAN (p < 0.05)\n")
  cat("   Pendapatan memiliki pengaruh yang signifikan terhadap kebahagiaan\n\n")
} else {
  cat("   Kesimpulan: Koefisien pendapatan TIDAK SIGNIFIKAN (p >= 0.05)\n")
  cat("   Pendapatan tidak memiliki pengaruh yang signifikan terhadap kebahagiaan\n\n")
}

cat("4. UJI F (ANOVA):\n")
cat("   F-statistic:", round(f_statistic, 4), "\n")
cat("   P-value:", format(p_value_model, scientific = TRUE), "\n\n")
cat("   Interpretasi:\n")
if (p_value_model < 0.001) {
  cat("   Model regresi SANGAT SIGNIFIKAN secara keseluruhan (p < 0.001)\n")
  cat("   Model ini cocok untuk menjelaskan hubungan antara variabel\n\n")
} else if (p_value_model < 0.05) {
  cat("   Model regresi SIGNIFIKAN secara keseluruhan (p < 0.05)\n")
  cat("   Model ini cocok untuk menjelaskan hubungan antara variabel\n\n")
} else {
  cat("   Model regresi TIDAK SIGNIFIKAN secara keseluruhan (p >= 0.05)\n\n")
}

cat("5. STANDARD ERROR OF RESIDUALS:\n")
cat("   Residual Standard Error:", round(std_error, 4), "\n")
cat("   Interpretasi:\n")
cat("   Rata-rata jarak antara nilai prediksi dan nilai aktual adalah\n")
cat("   sekitar", round(std_error, 4), "unit kebahagiaan\n\n")

cat("6. KESIMPULAN UMUM:\n")
if (tidy_model$p.value[2] < 0.05 && r_squared > 0.30) {
  cat("   - Pendapatan memiliki pengaruh POSITIF dan SIGNIFIKAN terhadap kebahagiaan\n")
  cat("   - Model regresi ini LAYAK digunakan untuk prediksi\n")
  cat("   - Setiap kenaikan pendapatan akan meningkatkan kebahagiaan\n")
} else if (tidy_model$p.value[2] < 0.05) {
  cat("   - Pendapatan memiliki pengaruh SIGNIFIKAN terhadap kebahagiaan\n")
  cat("   - Namun daya prediksi model perlu ditingkatkan\n")
} else {
  cat("   - Hubungan antara pendapatan dan kebahagiaan perlu dikaji lebih lanjut\n")
}

cat("\n===================================================================\n")
cat("ANALISIS REGRESI SELESAI\n")
cat("===================================================================\n")

saveRDS(model_regresi, "model_regresi.rds")
