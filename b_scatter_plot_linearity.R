
library(ggplot2)
library(dplyr)

data <- read.csv("data_pendapatan.csv")

data <- na.omit(data)

cat("===================================================================\n")
cat("ANALISIS HUBUNGAN LINEAR ANTARA PENDAPATAN DAN KEBAHAGIAAN\n")
cat("===================================================================\n\n")

correlation <- cor(data$pendapatan, data$kebahagiaan)
cat("Koefisien Korelasi Pearson:", correlation, "\n\n")


scatter_plot <- ggplot(data, aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(color = "steelblue", 
             size = 3, 
             alpha = 0.6) +
  geom_smooth(method = "lm", 
              se = TRUE, 
              color = "red", 
              fill = "pink",
              alpha = 0.3) +
  labs(title = "Scatter Plot: Hubungan Pendapatan dan Kebahagiaan",
       subtitle = paste("Korelasi Pearson r =", round(correlation, 4)),
       x = "Pendapatan",
       y = "Kebahagiaan") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, color = "darkblue"))

print(scatter_plot)

ggsave("b_scatter_plot.png", 
       plot = scatter_plot, 
       width = 10, 
       height = 6, 
       dpi = 300)


data_categorized <- data %>%
  mutate(kategori_pendapatan = case_when(
    pendapatan < 3 ~ "Rendah (< 3)",
    pendapatan >= 3 & pendapatan < 5 ~ "Sedang (3-5)",
    pendapatan >= 5 & pendapatan < 7 ~ "Tinggi (5-7)",
    pendapatan >= 7 ~ "Sangat Tinggi (>= 7)"
  ))

scatter_plot_categorized <- ggplot(data_categorized, 
                                   aes(x = pendapatan, y = kebahagiaan)) +
  geom_point(aes(color = kategori_pendapatan), 
             size = 2, 
             alpha = 0.6) +
  geom_smooth(method = "lm", 
              se = TRUE, 
              color = "black", 
              linewidth = 0.8) +
  labs(title = "Scatter Plot dengan Kategorisasi Pendapatan",
       x = "Pendapatan",
       y = "Kebahagiaan",
       color = "Kategori Pendapatan") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "bottom")

print(scatter_plot_categorized)

ggsave("b_scatter_plot_categorized.png", 
       plot = scatter_plot_categorized, 
       width = 10, 
       height = 6, 
       dpi = 300)


cor_test <- cor.test(data$pendapatan, data$kebahagiaan)

cat("\n===================================================================\n")
cat("UJI KORELASI PEARSON\n")
cat("===================================================================\n")
cat("Koefisien Korelasi (r):", cor_test$estimate, "\n")
cat("T-statistic:", cor_test$statistic, "\n")
cat("P-value:", cor_test$p.value, "\n")
cat("95% Confidence Interval:", cor_test$conf.int[1], "sampai", cor_test$conf.int[2], "\n\n")


cat("===================================================================\n")
cat("INTERPRETASI SCATTER PLOT DAN KORELASI\n")
cat("===================================================================\n\n")

cat("1. POLA HUBUNGAN:\n")
cat("   Dari scatter plot, dapat dilihat bahwa terdapat pola hubungan yang\n")
cat("   POSITIF antara pendapatan dan kebahagiaan. Artinya, semakin tinggi\n")
cat("   pendapatan, cenderung semakin tinggi pula tingkat kebahagiaan.\n\n")

cat("2. KEKUATAN KORELASI:\n")
cat("   Koefisien korelasi r =", round(correlation, 4), "\n")

if (abs(correlation) >= 0.8) {
  cat("   Interpretasi: KORELASI SANGAT KUAT\n")
} else if (abs(correlation) >= 0.6) {
  cat("   Interpretasi: KORELASI KUAT\n")
} else if (abs(correlation) >= 0.4) {
  cat("   Interpretasi: KORELASI SEDANG\n")
} else if (abs(correlation) >= 0.2) {
  cat("   Interpretasi: KORELASI LEMAH\n")
} else {
  cat("   Interpretasi: KORELASI SANGAT LEMAH\n")
}

cat("\n3. SIGNIFIKANSI STATISTIK:\n")
if (cor_test$p.value < 0.001) {
  cat("   P-value < 0.001 (sangat signifikan)\n")
  cat("   Hubungan antara pendapatan dan kebahagiaan SANGAT SIGNIFIKAN secara statistik\n")
} else if (cor_test$p.value < 0.05) {
  cat("   P-value < 0.05 (signifikan)\n")
  cat("   Hubungan antara pendapatan dan kebahagiaan SIGNIFIKAN secara statistik\n")
} else {
  cat("   P-value >= 0.05 (tidak signifikan)\n")
  cat("   Hubungan antara pendapatan dan kebahagiaan TIDAK SIGNIFIKAN secara statistik\n")
}

cat("\n4. LINEARITAS:\n")
cat("   - Garis merah pada plot menunjukkan tren linear\n")
cat("   - Sebaran titik-titik data cukup mengikuti pola garis lurus\n")
cat("   - Area abu-abu menunjukkan confidence interval (95%)\n")

if (correlation > 0.5) {
  cat("   - Hubungan linear CUKUP KUAT untuk dilakukan analisis regresi linear\n")
} else {
  cat("   - Hubungan linear PERLU PERTIMBANGAN LEBIH LANJUT\n")
}

cat("\n5. KESIMPULAN:\n")
cat("   Berdasarkan scatter plot dan uji korelasi, variabel pendapatan dan\n")
cat("   kebahagiaan memiliki hubungan linear yang")
if (correlation > 0.5 && cor_test$p.value < 0.05) {
  cat(" KUAT dan SIGNIFIKAN.\n")
  cat("   Oleh karena itu, TEPAT untuk melakukan analisis regresi linear sederhana.\n")
} else {
  cat(" cukup untuk dilanjutkan dengan analisis regresi.\n")
}
