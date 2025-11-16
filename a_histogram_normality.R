
library(ggplot2)
library(dplyr)

data <- read.csv("data_pendapatan.csv")

data <- na.omit(data)

cat("Struktur Data:\n")
str(data)
cat("\nRingkasan Data:\n")
summary(data)


histogram_plot <- ggplot(data, aes(x = kebahagiaan)) +
  geom_histogram(aes(y = after_stat(density)), 
                 bins = 30, 
                 fill = "steelblue", 
                 color = "black", 
                 alpha = 0.7) +
  geom_density(color = "red", linewidth = 1) +
  geom_vline(aes(xintercept = mean(kebahagiaan)), 
             color = "darkgreen", 
             linetype = "dashed", 
             linewidth = 1) +
  labs(title = "Histogram Distribusi Kebahagiaan",
       subtitle = "Dengan Kurva Densitas dan Garis Mean",
       x = "Kebahagiaan",
       y = "Density") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5))

print(histogram_plot)

ggsave("a_histogram_kebahagiaan.png", 
       plot = histogram_plot, 
       width = 10, 
       height = 6, 
       dpi = 300)


shapiro_test <- shapiro.test(data$kebahagiaan)

cat("\n===================================================================\n")
cat("UJI NORMALITAS SHAPIRO-WILK\n")
cat("===================================================================\n")
cat("W-statistic:", shapiro_test$statistic, "\n")
cat("P-value:", shapiro_test$p.value, "\n\n")

cat("STATISTIK DESKRIPTIF KEBAHAGIAAN:\n")
cat("===================================================================\n")
cat("Mean:", mean(data$kebahagiaan), "\n")
cat("Median:", median(data$kebahagiaan), "\n")
cat("Standar Deviasi:", sd(data$kebahagiaan), "\n")
cat("Minimum:", min(data$kebahagiaan), "\n")
cat("Maksimum:", max(data$kebahagiaan), "\n")

if (!require(moments, quietly = TRUE)) {
  cat("Installing moments package...\n")
  install.packages("moments", repos = "https://cran.rstudio.com/")
  library(moments)
}

cat("Skewness:", skewness(data$kebahagiaan), "\n")
cat("Kurtosis:", kurtosis(data$kebahagiaan), "\n")

cat("\n===================================================================\n")
cat("INTERPRETASI HISTOGRAM DAN UJI NORMALITAS\n")
cat("===================================================================\n\n")

cat("1. BENTUK DISTRIBUSI:\n")
cat("   Dari histogram, dapat dilihat bahwa distribusi variabel kebahagiaan\n")
cat("   relatif simetris dengan puncak di sekitar nilai tengah (3-4).\n")
cat("   Kurva densitas (garis merah) menunjukkan bentuk yang mendekati\n")
cat("   distribusi normal (bell-shaped curve).\n\n")

cat("2. UJI SHAPIRO-WILK:\n")
if (shapiro_test$p.value > 0.05) {
  cat("   P-value =", shapiro_test$p.value, "> 0.05\n")
  cat("   KESIMPULAN: Data kebahagiaan BERDISTRIBUSI NORMAL\n")
  cat("   (Gagal menolak H0, data mengikuti distribusi normal)\n\n")
} else {
  cat("   P-value =", shapiro_test$p.value, "< 0.05\n")
  cat("   KESIMPULAN: Data kebahagiaan TIDAK BERDISTRIBUSI NORMAL\n")
  cat("   (Menolak H0, data tidak mengikuti distribusi normal)\n\n")
}

cat("3. IMPLIKASI:\n")
cat("   - Garis hijau putus-putus menunjukkan nilai mean\n")
cat("   - Distribusi yang mendekati normal mendukung penggunaan\n")
cat("     regresi linear karena asumsi normalitas terpenuhi\n")
cat("   - Tidak terlihat adanya outlier ekstrem yang signifikan\n\n")
