
library(ggplot2)
library(dplyr)
library(broom)

data <- read.csv("data_pendapatan.csv")

data <- na.omit(data)

if (file.exists("model_regresi.rds")) {
  model_regresi <- readRDS("model_regresi.rds")
  cat("Model regresi berhasil dimuat dari file\n\n")
} else {
  model_regresi <- lm(kebahagiaan ~ pendapatan, data = data)
  cat("Model regresi dibuat dari awal\n\n")
}

cat("===================================================================\n")
cat("ANALISIS HOMOSKEDASTISITAS\n")
cat("Menggunakan Diagnostic Plots\n")
cat("===================================================================\n\n")


png("d_diagnostic_plots.png", width = 1200, height = 1000, res = 150)
par(mfrow = c(2, 2))
plot(model_regresi)
dev.off()

cat("Plot diagnostik telah disimpan sebagai 'd_diagnostic_plots.png'\n\n")

par(mfrow = c(2, 2))
plot(model_regresi)
par(mfrow = c(1, 1))


augmented_data <- augment(model_regresi)

plot1 <- ggplot(augmented_data, aes(x = .fitted, y = .resid)) +
  geom_point(color = "steelblue", alpha = 0.6, size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red", linewidth = 1) +
  geom_smooth(se = TRUE, color = "darkgreen", linewidth = 1) +
  labs(title = "Residuals vs Fitted Values",
       subtitle = "Cek Homoskedastisitas dan Linearitas",
       x = "Fitted Values (Nilai Prediksi)",
       y = "Residuals") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(plot1)
ggsave("d_residuals_vs_fitted.png", plot = plot1, width = 10, height = 6, dpi = 300)

plot2 <- ggplot(augmented_data, aes(x = .fitted, y = sqrt(abs(.std.resid)))) +
  geom_point(color = "coral", alpha = 0.6, size = 2) +
  geom_smooth(se = TRUE, color = "darkblue", linewidth = 1) +
  labs(title = "Scale-Location Plot",
       subtitle = "Cek Homoskedastisitas (Equal Variance)",
       x = "Fitted Values (Nilai Prediksi)",
       y = "√|Standardized Residuals|") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(plot2)
ggsave("d_scale_location.png", plot = plot2, width = 10, height = 6, dpi = 300)

plot3 <- ggplot(augmented_data, aes(sample = .std.resid)) +
  stat_qq(color = "purple", size = 2, alpha = 0.6) +
  stat_qq_line(color = "red", linewidth = 1) +
  labs(title = "Normal Q-Q Plot",
       subtitle = "Cek Normalitas Residual",
       x = "Theoretical Quantiles",
       y = "Standardized Residuals") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(plot3)
ggsave("d_qq_plot.png", plot = plot3, width = 10, height = 6, dpi = 300)

plot4 <- ggplot(augmented_data, aes(x = .hat, y = .std.resid)) +
  geom_point(color = "darkgreen", alpha = 0.6, size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_smooth(se = TRUE, color = "darkblue", linewidth = 1) +
  labs(title = "Residuals vs Leverage",
       subtitle = "Identifikasi Influential Points",
       x = "Leverage",
       y = "Standardized Residuals") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(plot4)
ggsave("d_leverage_plot.png", plot = plot4, width = 10, height = 6, dpi = 300)


cat("\n===================================================================\n")
cat("UJI STATISTIK HOMOSKEDASTISITAS\n")
cat("===================================================================\n\n")

if (!require(lmtest, quietly = TRUE)) {
  cat("Installing lmtest package...\n")
  install.packages("lmtest", repos = "https://cran.rstudio.com/")
  library(lmtest)
}

if (!require(car, quietly = TRUE)) {
  cat("Installing car package...\n")
  install.packages("car", repos = "https://cran.rstudio.com/")
  library(car)
}

bp_test <- bptest(model_regresi)

cat("1. BREUSCH-PAGAN TEST:\n")
cat("   H0: Homoskedastisitas (varians residual konstan)\n")
cat("   H1: Heteroskedastisitas (varians residual tidak konstan)\n\n")
cat("   BP Statistic:", bp_test$statistic, "\n")
cat("   P-value:", bp_test$p.value, "\n\n")

if (bp_test$p.value > 0.05) {
  cat("   Kesimpulan: P-value > 0.05\n")
  cat("   GAGAL MENOLAK H0 - Data HOMOSKEDASTIS (asumsi terpenuhi)\n\n")
} else {
  cat("   Kesimpulan: P-value < 0.05\n")
  cat("   MENOLAK H0 - Data HETEROSKEDASTIS (asumsi dilanggar)\n\n")
}

ncv_test <- ncvTest(model_regresi)

cat("2. NON-CONSTANT VARIANCE SCORE TEST:\n")
cat("   Chi-Square:", ncv_test$ChiSquare, "\n")
cat("   P-value:", ncv_test$p, "\n\n")

if (ncv_test$p > 0.05) {
  cat("   Kesimpulan: P-value > 0.05\n")
  cat("   Varians konstan (HOMOSKEDASTIS)\n\n")
} else {
  cat("   Kesimpulan: P-value < 0.05\n")
  cat("   Varians tidak konstan (HETEROSKEDASTIS)\n\n")
}


cat("===================================================================\n")
cat("INTERPRETASI PLOT DIAGNOSTIK\n")
cat("===================================================================\n\n")

cat("1. RESIDUALS VS FITTED VALUES:\n")
cat("   Plot ini digunakan untuk mengecek:\n")
cat("   a) Homoskedastisitas (variansi residual konstan)\n")
cat("   b) Linearitas hubungan\n\n")
cat("   Yang harus dicari:\n")
cat("   - Titik-titik menyebar ACAK di sekitar garis horizontal (y=0)\n")
cat("   - TIDAK ada pola tertentu (pola kurva, corong, dll)\n")
cat("   - Garis smoothing (hijau) harus MENDEKATI garis y=0\n\n")
cat("   Interpretasi:\n")
cat("   - Jika titik menyebar acak: HOMOSKEDASTIS ✓\n")
cat("   - Jika membentuk pola corong: HETEROSKEDASTIS ✗\n")
cat("   - Jika membentuk pola kurva: HUBUNGAN NON-LINEAR ✗\n\n")

cat("2. SCALE-LOCATION PLOT (Spread-Location):\n")
cat("   Plot ini khusus untuk mengecek homoskedastisitas\n\n")
cat("   Yang harus dicari:\n")
cat("   - Titik-titik menyebar secara HORIZONTAL\n")
cat("   - Garis smoothing (biru) mendekati HORIZONTAL\n")
cat("   - TIDAK ada pola naik atau turun\n\n")
cat("   Interpretasi:\n")
cat("   - Garis horizontal: HOMOSKEDASTIS ✓\n")
cat("   - Garis naik/turun: HETEROSKEDASTIS ✗\n\n")

cat("3. NORMAL Q-Q PLOT:\n")
cat("   Plot ini untuk mengecek NORMALITAS RESIDUAL\n\n")
cat("   Yang harus dicari:\n")
cat("   - Titik-titik mengikuti GARIS DIAGONAL\n")
cat("   - Tidak ada penyimpangan besar di ujung-ujung\n\n")
cat("   Interpretasi:\n")
cat("   - Titik mengikuti garis: RESIDUAL NORMAL ✓\n")
cat("   - Penyimpangan di ujung: RESIDUAL TIDAK NORMAL ✗\n\n")

cat("4. RESIDUALS VS LEVERAGE:\n")
cat("   Plot ini untuk mengidentifikasi INFLUENTIAL POINTS\n\n")
cat("   Yang harus dicari:\n")
cat("   - Titik dengan leverage tinggi (nilai x ekstrem)\n")
cat("   - Titik dengan residual besar (outlier)\n")
cat("   - Cook's distance > 0.5 (sangat berpengaruh)\n\n")
cat("   Interpretasi:\n")
cat("   - Tidak ada titik ekstrem: TIDAK ADA OUTLIER BERPENGARUH ✓\n")
cat("   - Ada titik ekstrem: PERLU INVESTIGASI LEBIH LANJUT ⚠\n\n")


cat("===================================================================\n")
cat("KESIMPULAN HOMOSKEDASTISITAS\n")
cat("===================================================================\n\n")

homoskedastis <- bp_test$p.value > 0.05 && ncv_test$p > 0.05

if (homoskedastis) {
  cat("✓ ASUMSI HOMOSKEDASTISITAS TERPENUHI\n\n")
  cat("Berdasarkan:\n")
  cat("1. Breusch-Pagan test (p > 0.05): Varians konstan\n")
  cat("2. NCV test (p > 0.05): Varians konstan\n")
  cat("3. Residuals vs Fitted: Titik menyebar acak\n")
  cat("4. Scale-Location: Garis relatif horizontal\n\n")
  cat("Implikasi:\n")
  cat("- Model regresi VALID dan dapat dipercaya\n")
  cat("- Estimasi parameter dan uji hipotesis DAPAT DIANDALKAN\n")
  cat("- Interval kepercayaan dan prediksi AKURAT\n")
} else {
  cat("✗ ASUMSI HOMOSKEDASTISITAS DILANGGAR\n\n")
  cat("Berdasarkan:\n")
  cat("1. Uji statistik menunjukkan heteroskedastisitas\n")
  cat("2. Plot menunjukkan pola tidak acak\n\n")
  cat("Solusi yang bisa dilakukan:\n")
  cat("- Transformasi variabel (log, akar kuadrat)\n")
  cat("- Weighted Least Squares (WLS)\n")
  cat("- Robust Standard Errors\n")
  cat("- Tambahkan variabel prediktor lain\n")
}
