


# 1. HAPUS  DATA DUPLIKAT
data <- data[!duplicated(data), ]
cat("Jumlah data setelah menghapus duplikat:", nrow(data), "\n")

#  Menghapus kolom ID
data$id <- NULL


#  Mengubah umur dari hari menjadi tahun
data$age_years <- floor(data$age / 365.25)
# Menghapus kolom umur dalam hari
data$age <- NULL

# 2. MENGUBAH DATA KATEGORI MENJADI FAKTOR
# Gender: 1 = Perempuan, 2 = Laki-laki
data$gender <- factor(data$gender,
                      levels = c(1, 2),
                      labels = c("Perempuan", "Laki-laki"))

# Cholesterol: 1 = Normal, 2 = Di atas normal, 3 = Jauh di atas normal
data$cholesterol <- factor(data$cholesterol,
                           levels = c(1, 2, 3),
                           labels = c("Normal",
                                      "Di atas normal",
                                      "Jauh di atas normal"))

# Glukosa
data$gluc <- factor(data$gluc,
                    levels = c(1, 2, 3),
                    labels = c("Normal",
                               "Di atas normal",
                               "Jauh di atas normal"))

# Merokok
data$smoke <- factor(data$smoke,
                     levels = c(0, 1),
                     labels = c("Tidak", "Ya"))

# Konsumsi alkohol
data$alco <- factor(data$alco,
                    levels = c(0, 1),
                    labels = c("Tidak", "Ya"))

# Aktivitas fisik
data$active <- factor(data$active,
                      levels = c(0, 1),
                      labels = c("Tidak", "Ya"))

# Target penyakit kardiovaskular
data$cardio <- factor(data$cardio,
                      levels = c(0, 1),
                      labels = c("Tidak", "Ya"))

# MENYIMPAN DATA BERSIH
saveRDS(data, "data/heart_clean.rds")

# 3. Mengelompokkan umur
data$AgeGroup <- cut(data$age_years,
                     breaks = c(-Inf, 39, 59, Inf),
                     labels = c("Muda", "Dewasa", "Lansia"))

# 4. Mengelompokkan kolesterol
data$CholesterolGroup <- data$cholesterol


# 5. Seleksi fitur menggunakan Chi-Square
set.seed(123)

fitur <- c("gender",
           "smoke",
           "alco",
           "active",
           "gluc",
           "AgeGroup",
           "CholesterolGroup")

hasil_chi <- data.frame(
  Fitur = character(),
  P_Value = numeric()
)

for (nama_fitur in fitur) {

  tabel <- table(data[[nama_fitur]], data$cardio)

  hasil <- chisq.test(tabel, simulate.p.value = TRUE)

  hasil_chi <- rbind(
    hasil_chi,
    data.frame(
      Fitur = nama_fitur,
      P_Value = hasil$p.value
    )
  )
}

# Menampilkan hasil Chi-Square
print(hasil_chi)

# Memilih fitur dengan p-value < 0.05
fitur_terpilih <- hasil_chi$Fitur[
  hasil_chi$P_Value < 0.05
]
