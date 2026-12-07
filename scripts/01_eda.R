library(ggplot2)
library(dplyr)

# Pastikan folder output tersedia
dir.create("output", showWarnings = FALSE)

# 1. Load dataset (pemisah kolom menggunakan titik koma)
df <- read.csv("data/cardio_train.csv", sep = ";")

# Konversi usia dari satuan hari ke tahun
df$age_years <- round(df$age / 365.25, 1)

# 2. Struktur, dimensi, dan ringkasan statistik
cat("=== DIMENSI & STRUKTUR DATASET ===\n")
cat("Jumlah Baris x Kolom:", dim(df)[1], "x", dim(df)[2], "\n\n")
str(df)
summary(df)

# 3. Audit kualitas data: missing values, duplikat, dan anomali medis
cat("\n=== AUDIT KUALITAS DATA ===\n")
cat("Jumlah NA per kolom:\n")
print(colSums(is.na(df)))

dup_count <- sum(duplicated(df %>% select(-id)))
cat("\nJumlah baris duplikat (tanpa kolom id):", dup_count, "\n")

outlier_bp <- sum(df$ap_hi < 70 | df$ap_hi > 250 | df$ap_lo < 40 | df$ap_lo > 200 | df$ap_hi <= df$ap_lo)
cat("Jumlah anomali tekanan darah (ap_hi / ap_lo tidak wajar):", outlier_bp, "\n\n")

# 4. Proporsi kelas target (0 = Normal, 1 = Penyakit Kardiovaskular)
df$cardio <- factor(df$cardio, levels = c(0, 1), labels = c("Normal", "CardioDisease"))
cat("=== DISTRIBUSI KELAS TARGET ===\n")
print(table(df$cardio))
print(round(prop.table(table(df$cardio)) * 100, 2))

# 5. Visualisasi 1: Distribusi Kelas Target
p1 <- ggplot(df, aes(x = cardio, fill = cardio)) +
  geom_bar(width = 0.5) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5, fontface = "bold") +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(title = "1. Distribusi Kelas Target (Cardiovascular Disease)",
       x = "Status Pasien", y = "Jumlah Pasien", fill = "Status")
print(p1)
ggsave("output/01_distribusi_target.png", plot = p1, width = 6, height = 4, dpi = 300)

# 6. Visualisasi 2: Tingkat Kolesterol vs Penyakit Kardiovaskular
df$cholesterol_lbl <- factor(df$cholesterol, levels = c(1, 2, 3),
                             labels = c("Normal", "Di Atas Normal", "Sangat Tinggi"))
p2 <- ggplot(df, aes(x = cholesterol_lbl, fill = cardio)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(title = "2. Risiko Penyakit Kardiovaskular Berdasarkan Kolesterol",
       x = "Kategori Kolesterol", y = "Jumlah Pasien", fill = "Status")
print(p2)
ggsave("output/02_cholesterol_vs_target.png", plot = p2, width = 7, height = 4, dpi = 300)

# 7. Visualisasi 3: Sebaran Usia (Tahun) vs Status Kardiovaskular
p3 <- ggplot(df, aes(x = cardio, y = age_years, fill = cardio)) +
  geom_boxplot(alpha = 0.85) +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(title = "3. Sebaran Usia Pasien Berdasarkan Status Kardiovaskular",
       x = "Status Pasien", y = "Usia (Tahun)", fill = "Status")
print(p3)
ggsave("output/03_age_boxplot.png", plot = p3, width = 6, height = 4, dpi = 300)

# 8. Visualisasi 4: Jenis Kelamin vs Status Kardiovaskular
df$gender_lbl <- factor(df$gender, levels = c(1, 2), labels = c("Perempuan", "Laki-laki"))
p4 <- ggplot(df, aes(x = gender_lbl, fill = cardio)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(title = "4. Proporsi Penyakit Kardiovaskular Berdasarkan Jenis Kelamin",
       x = "Jenis Kelamin", y = "Persentase Pasien", fill = "Status")
print(p4)
ggsave("output/04_gender_vs_target.png", plot = p4, width = 6, height = 4, dpi = 300)

# 9. Visualisasi 5: Sebaran Tekanan Darah Sistolik (ap_hi) vs Status Kardiovaskular
df_bp_valid <- df %>% filter(ap_hi >= 70 & ap_hi <= 250)
p5 <- ggplot(df_bp_valid, aes(x = cardio, y = ap_hi, fill = cardio)) +
  geom_boxplot(alpha = 0.85) +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(title = "5. Sebaran Tekanan Darah Sistolik (ap_hi) Berdasarkan Status",
       x = "Status Pasien", y = "Tekanan Darah Sistolik (mmHg)", fill = "Status")
print(p5)
ggsave("output/05_blood_pressure_vs_target.png", plot = p5, width = 6, height = 4, dpi = 300)

cat("\nSelesai! Seluruh 5 grafik EDA berhasil disimpan ke folder output/.\n")
