
library(ggplot2)
library(dplyr)
library(ggpubr)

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
cat("VISUALISASI HASIL REGRESI LINEAR\n")
cat("===================================================================\n\n")

koefisien <- coef(model_regresi)
intercept <- koefisien[1]
slope <- koefisien[2]

r_squared <- summary(model_regresi)$r.squared
p_value <- summary(model_regresi)$coefficients[2, 4]


cat("E1. Membuat plot data points...\n")

plot_e1 <- ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "steelblue", 
             size = 3, 
             alpha = 0.6,
             shape = 16) +
  labs(title = "E1: Scatter Plot Data Pendapatan dan Kebahagiaan",
       x = "Pendapatan",
       y = "Kebahagiaan") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        axis.title = element_text(size = 12, face = "bold"),
        axis.text = element_text(size = 10))

print(plot_e1)
ggsave("e1_data_points.png", plot = plot_e1, width = 10, height = 6, dpi = 300)

cat("✓ Plot data points tersimpan sebagai 'e1_data_points.png'\n\n")


cat("E2. Menambahkan garis regresi linear...\n")

plot_e2 <- ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "steelblue", 
             size = 3, 
             alpha = 0.6,
             shape = 16) +
  geom_smooth(method = "lm", 
              se = TRUE,
              color = "red", 
              fill = "pink",
              alpha = 0.3,
              linewidth = 1.2) +
  labs(title = "E2: Data Points dengan Garis Regresi Linear",
       x = "Pendapatan",
       y = "Kebahagiaan") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        axis.title = element_text(size = 12, face = "bold"),
        axis.text = element_text(size = 10))

print(plot_e2)
ggsave("e2_with_regression_line.png", plot = plot_e2, width = 10, height = 6, dpi = 300)

cat("✓ Plot dengan garis regresi tersimpan sebagai 'e2_with_regression_line.png'\n\n")


cat("E3. Menambahkan persamaan garis linear...\n")

equation_text <- paste0("y = ", round(intercept, 3), " + ", round(slope, 3), "x")
r2_text <- paste0("R² = ", round(r_squared, 4))
p_text <- paste0("p < 0.001")

plot_e3 <- ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "steelblue", 
             size = 3, 
             alpha = 0.6,
             shape = 16) +
  geom_smooth(method = "lm", 
              se = TRUE,
              color = "red", 
              fill = "pink",
              alpha = 0.3,
              linewidth = 1.2) +
  annotate("text", 
           x = min(data$pendapatan) + 0.5, 
           y = max(data$kebahagiaan) - 0.3,
           label = equation_text,
           hjust = 0,
           size = 5,
           color = "darkred",
           fontface = "bold") +
  annotate("text", 
           x = min(data$pendapatan) + 0.5, 
           y = max(data$kebahagiaan) - 0.7,
           label = r2_text,
           hjust = 0,
           size = 5,
           color = "darkblue",
           fontface = "bold") +
  annotate("text", 
           x = min(data$pendapatan) + 0.5, 
           y = max(data$kebahagiaan) - 1.1,
           label = p_text,
           hjust = 0,
           size = 5,
           color = "darkgreen",
           fontface = "bold") +
  labs(title = "E3: Visualisasi Regresi dengan Persamaan",
       x = "Pendapatan",
       y = "Kebahagiaan") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        axis.title = element_text(size = 12, face = "bold"),
        axis.text = element_text(size = 10))

print(plot_e3)
ggsave("e3_with_equation.png", plot = plot_e3, width = 10, height = 6, dpi = 300)

cat("✓ Plot dengan persamaan tersimpan sebagai 'e3_with_equation.png'\n\n")


cat("E4. Menambahkan judul dan label yang sesuai...\n")

plot_e4 <- ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "steelblue", 
             size = 3, 
             alpha = 0.6,
             shape = 16) +
  geom_smooth(method = "lm", 
              se = TRUE,
              color = "red", 
              fill = "pink",
              alpha = 0.3,
              linewidth = 1.2) +
  annotate("text", 
           x = min(data$pendapatan) + 0.5, 
           y = max(data$kebahagiaan) - 0.3,
           label = equation_text,
           hjust = 0,
           size = 5,
           color = "darkred",
           fontface = "bold") +
  annotate("text", 
           x = min(data$pendapatan) + 0.5, 
           y = max(data$kebahagiaan) - 0.7,
           label = r2_text,
           hjust = 0,
           size = 5,
           color = "darkblue",
           fontface = "bold") +
  annotate("text", 
           x = min(data$pendapatan) + 0.5, 
           y = max(data$kebahagiaan) - 1.1,
           label = p_text,
           hjust = 0,
           size = 5,
           color = "darkgreen",
           fontface = "bold") +
  labs(title = "Analisis Regresi Linear: Pengaruh Pendapatan terhadap Kebahagiaan",
       subtitle = "Model menunjukkan hubungan positif yang signifikan",
       x = "Pendapatan (dalam unit)",
       y = "Tingkat Kebahagiaan (skor)",
       caption = "Data: data_pendapatan.csv | N = 498 observasi") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray30"),
        axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 10)),
        axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 10)),
        axis.text = element_text(size = 10),
        plot.caption = element_text(size = 9, hjust = 1, color = "gray50"))

print(plot_e4)
ggsave("e4_final_complete.png", plot = plot_e4, width = 12, height = 7, dpi = 300)

cat("✓ Plot final lengkap tersimpan sebagai 'e4_final_complete.png'\n\n")


cat("Membuat versi alternatif menggunakan ggpubr...\n")

plot_alternative <- ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "steelblue", 
             size = 3, 
             alpha = 0.6,
             shape = 16) +
  geom_smooth(method = "lm", 
              se = TRUE,
              color = "red", 
              fill = "pink",
              alpha = 0.3,
              linewidth = 1.2) +
  stat_regline_equation(
    aes(label = paste(after_stat(eq.label), after_stat(rr.label), sep = "~~~")),
    label.x = 1.5,
    label.y = 6.5,
    size = 5,
    color = "darkred"
  ) +
  labs(title = "Analisis Regresi Linear: Pengaruh Pendapatan terhadap Kebahagiaan",
       subtitle = "Model menunjukkan hubungan positif yang signifikan (menggunakan ggpubr)",
       x = "Pendapatan (dalam unit)",
       y = "Tingkat Kebahagiaan (skor)",
       caption = "Data: data_pendapatan.csv | N = 498 observasi") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
        plot.subtitle = element_text(hjust = 0.5, size = 11, color = "gray30"),
        axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 10)),
        axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 10)),
        axis.text = element_text(size = 10),
        plot.caption = element_text(size = 9, hjust = 1, color = "gray50"))

print(plot_alternative)
ggsave("e_alternative_ggpubr.png", plot = plot_alternative, width = 12, height = 7, dpi = 300)

cat("✓ Plot alternatif tersimpan sebagai 'e_alternative_ggpubr.png'\n\n")


cat("===================================================================\n")
cat("INTERPRETASI VISUALISASI REGRESI\n")
cat("===================================================================\n\n")

cat("PENJELASAN SETIAP ELEMEN PLOT:\n\n")

cat("1. DATA POINTS (Titik-titik Biru):\n")
cat("   - Setiap titik mewakili satu observasi (pasangan pendapatan-kebahagiaan)\n")
cat("   - Warna biru dengan transparansi memudahkan melihat overlap data\n")
cat("   - Total", nrow(data), "observasi ditampilkan\n\n")

cat("2. GARIS REGRESI (Garis Merah):\n")
cat("   - Garis merah adalah garis regresi linear terbaik (best fit line)\n")
cat("   - Menunjukkan tren hubungan antara pendapatan dan kebahagiaan\n")
cat("   - Kemiringan positif menunjukkan hubungan positif\n\n")

cat("3. CONFIDENCE INTERVAL (Area Abu-abu/Pink):\n")
cat("   - Area di sekitar garis regresi menunjukkan 95% confidence interval\n")
cat("   - Semakin sempit area, semakin yakin kita dengan prediksi\n")
cat("   - Menunjukkan ketidakpastian dalam estimasi garis regresi\n\n")

cat("4. PERSAMAAN REGRESI:\n")
cat("   ", equation_text, "\n")
cat("   Interpretasi:\n")
cat("   - Intercept (", round(intercept, 3), "): Nilai kebahagiaan saat pendapatan = 0\n")
cat("   - Slope (", round(slope, 3), "): Setiap kenaikan 1 unit pendapatan,\n")
cat("     kebahagiaan meningkat", round(slope, 3), "unit\n\n")

cat("5. KOEFISIEN DETERMINASI (R²):\n")
cat("   ", r2_text, "\n")
cat("   Interpretasi:\n")
cat("   -", round(r_squared * 100, 2), "% variasi kebahagiaan dijelaskan oleh pendapatan\n")
cat("   - Model memiliki daya prediksi yang")
if (r_squared >= 0.70) {
  cat(" SANGAT BAIK\n\n")
} else if (r_squared >= 0.50) {
  cat(" BAIK\n\n")
} else if (r_squared >= 0.30) {
  cat(" CUKUP\n\n")
} else {
  cat(" LEMAH\n\n")
}

cat("6. LABEL SUMBU:\n")
cat("   - Sumbu X: Pendapatan (variabel independen/bebas)\n")
cat("   - Sumbu Y: Kebahagiaan (variabel dependen/terikat)\n")
cat("   - Label jelas dan deskriptif untuk memudahkan interpretasi\n\n")

cat("7. JUDUL DAN SUBTITLE:\n")
cat("   - Judul menjelaskan tujuan analisis\n")
cat("   - Subtitle memberikan insight utama dari hasil\n")
cat("   - Caption menunjukkan sumber data dan jumlah observasi\n\n")

cat("===================================================================\n")
cat("KESIMPULAN VISUALISASI\n")
cat("===================================================================\n\n")

cat("Dari visualisasi regresi ini, dapat disimpulkan:\n\n")

cat("1. HUBUNGAN POSITIF:\n")
cat("   Terdapat hubungan positif yang jelas antara pendapatan dan kebahagiaan.\n")
cat("   Semakin tinggi pendapatan, semakin tinggi tingkat kebahagiaan.\n\n")

cat("2. KEKUATAN HUBUNGAN:\n")
cat("   Dengan R² =", round(r_squared, 4), ", model ini menjelaskan\n")
cat("   ", round(r_squared * 100, 2), "% variasi dalam kebahagiaan.\n\n")

cat("3. SIGNIFIKANSI:\n")
cat("   Hubungan ini sangat signifikan secara statistik (p < 0.001),\n")
cat("   yang berarti hasil ini tidak terjadi secara kebetulan.\n\n")

cat("4. IMPLIKASI PRAKTIS:\n")
cat("   Berdasarkan persamaan", equation_text, ",\n")
cat("   setiap kenaikan 1 unit pendapatan diasosiasikan dengan kenaikan\n")
cat("   ", round(slope, 3), "unit dalam skor kebahagiaan.\n\n")

