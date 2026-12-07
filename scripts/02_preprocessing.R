library(dplyr)

# 1. Load data mentah
df <- read.csv("data/cardio_train.csv", sep = ";")
cat("=== TAHAP 1: DATA AWAL ===\n")
cat("Jumlah baris awal:", nrow(df), "| Jumlah kolom:", ncol(df), "\n\n")

# 2. Data Cleaning: Hapus atribut ID & baris duplikat
df <- df %>%
  select(-id) %>%
  distinct()
cat("=== TAHAP 2: DEDUPLIKASI ===\n")
cat("Jumlah baris setelah hapus kolom ID & duplikat:", nrow(df), "\n\n")

# 3. Data Cleaning: Filtering outlier yang tidak masuk akal secara medis
df <- df %>%
  filter(ap_hi >= 70 & ap_hi <= 250,
         ap_lo >= 40 & ap_lo <= 200,
         ap_hi > ap_lo,
         height >= 120 & height <= 220,
         weight >= 30 & weight <= 200)
cat("=== TAHAP 3: FILTERING OUTLIER MEDIS ===\n")
cat("Jumlah baris bersih setelah filtering outlier:", nrow(df), "\n\n")

# 4. Feature Engineering & Diskretisasi (Binning untuk optimalisasi Naive Bayes)
df$age_years <- df$age / 365.25
df$bmi <- df$weight / ((df$height / 100) ^ 2)

# Pengelompokan usia disesuaikan dengan rentang data (29 - 65 tahun)
df$age_group <- cut(df$age_years,
                    breaks = c(0, 45, 52, 58, 100),
                    labels = c("DewasaMuda", "ParuhBayaAwal", "ParuhBayaAkhir", "PraLansia"))

# Pengelompokan Indeks Massa Tubuh (BMI)
df$bmi_cat <- cut(df$bmi,
                  breaks = c(0, 18.5, 24.9, 29.9, 100),
                  labels = c("Underweight", "Normal", "Overweight", "Obesitas"))

# Pengelompokan kategori tekanan darah (AHA Standard)
df$bp_cat <- ifelse(df$ap_hi < 120 & df$ap_lo < 80, "Normal",
             ifelse(df$ap_hi < 140 & df$ap_lo < 90, "Prehipertensi", "Hipertensi"))

# 5. Transformasi Tipe Data ke Factor
cat_cols <- c("gender", "cholesterol", "gluc", "smoke", "alco", "active",
              "age_group", "bmi_cat", "bp_cat")
df[cat_cols] <- lapply(df[cat_cols], function(x) droplevels(as.factor(x)))
df$target <- factor(df$cardio, levels = c(0, 1), labels = c("Normal", "CardioDisease"))

# Simpan dataset lengkap sebelum seleksi fitur
df_full <- df %>%
  select(-age, -age_years, -height, -weight, -bmi, -ap_hi, -ap_lo, -cardio)

saveRDS(df_full, "data/cardio_full_features.rds")
cat("=== TAHAP 4: SIMPAN DATA SEBELUM REDUKSI ===\n")
cat("Dimensi cardio_full_features.rds:", nrow(df_full), "baris x", ncol(df_full), "kolom\n\n")

# 6. Reduksi Dimensi: Seleksi Fitur dengan Uji Chi-Square (alpha = 0.05)
cat("=== TAHAP 5: UJI SIGNIFIKANSI FITUR (CHI-SQUARE) ===\n")
fitur_terpilih <- c()

for (col in cat_cols) {
  tabel_uji <- table(droplevels(df_full[[col]]), df_full$target)
  uji <- chisq.test(tabel_uji)
  signifikan <- !is.na(uji$p.value) && (uji$p.value < 0.05)

  status <- ifelse(signifikan, "Signifikan (Dipertahankan)", "Tidak Signifikan (Dibuang)")
  cat(sprintf("%-12s : p-value = %.6f -> %s\n", col, uji$p.value, status))

  if (signifikan) {
    fitur_terpilih <- c(fitur_terpilih, col)
  }
}

df_clean <- df_full %>%
  select(all_of(c(fitur_terpilih, "target")))

cat("\n=== TAHAP 6: HASIL AKHIR PREPROCESSING ===\n")
cat("Dimensi akhir cardio_clean.rds:", nrow(df_clean), "baris x", ncol(df_clean), "kolom\n")
cat("Fitur terpilih:", paste(fitur_terpilih, collapse = ", "), "\n")

# 7. Simpan dataset final untuk pemodelan
saveRDS(df_clean, "data/cardio_clean.rds")
cat("Berhasil menyimpan data/cardio_clean.rds dan data/cardio_full_features.rds!\n")
