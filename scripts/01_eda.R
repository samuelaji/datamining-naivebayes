if (!dir.exists("output")) {
  dir.create("output")
}

# Baca data set 
df <- read.csv("data/cardio_train.csv", sep = ";")

cat("INFORMASI DATASET\n")
cat("Jumlah baris: ", nrow(df), "\n")
cat("Jumlah kolom: ", ncol(df), "\n")

#Mengecek missing values(Data kosong)
cat("CEK DATA KOSONG (NA)\n")
na_per_kolom <- colSums(is.na(df))
print(na_per_kolom)
cat("Total data kosong: ", sum(na_per_kolom), "\n")

#Mengecek data duplikat
cat("CEK DATA DUPLIKAT\n")
cat("duplikat Persis (dengan id) : ", sum(duplicated(df)), "\n")
cat("Duplikat fitur (tanpa id) : ", sum(duplicated(df[, -1])), "\n\n")

#Konversi usia dari hari ke tahun untuk visualisasi
df$age_years <- floor(df$age / 365.25)

#Grafik 1: Distribusi Target (cardio)
png("output/01_distribusi_target.png", width = 800, height = 600, res = 120)
target_counts <- table(df$cardio)
bp1 <- barplot(target_counts, main ="Distribusi Target Penyakit Kardiovaskular", xlab = "Status (0 = Sehat, 1 = Penyakit Kardiovaskular)"
, ylab = "Jumlah Pasien", col = c("#4E79A7", "#E15759"), ylim = c(0, max(target_counts) * 1.15)
)
text(bp1, target_counts, labels = target_counts, pos = 3,cex = 0.9)
dev.off()

#Grafik 2: Distribusi Usia (Tahun)
png("output/02_distribusi_usia.png", width = 800, height = 600, res = 120)
hist(df$age_years, main = "Distribusi Usia Pasien (Tahun)", xlab = "Usia (Tahun)", ylab = "Frekuensi",
col = "#4E79A7",border = "white",breaks = 15
)
abline(v = mean(df$age_years), col = "#E15759", lwd = 2, lty = 2)
legend("topright", legend = paste("Rata-rata:", round(mean(df$age_years), 1), "thn"),
       col = "#E15759", lty = 2, lwd = 2)
dev.off()

#Grafik 3: Distribusi Jenis Kelamin (gender)
png("output/03_distribusi_gender.png", width = 800, height = 600, res = 120)
gender_counts <- table(df$gender)
bp3 <- barplot(gender_counts, main = "Distribusi Jenis Kelamin Pasien", xlab = "Gender (1 = Perempuan, 2 = Laki-laki)", ylab = "Jumlah Pasien",
col = c("#EDC948", "#4E79A7"), ylim = c(0, max(gender_counts) * 1.15)
)
text(bp3, gender_counts, labels = gender_counts, pos = 3, cex = 0.9)
dev.off()

#Grafik 4: Distribusi Kolesterol (cholesterol)
png("output/04_distribusi_kolesterol.png", width = 800, height = 600, res = 120)
chol_counts <- table(df$cholesterol)
bp4 <- barplot(chol_counts,main = "Distribusi Tingkat Kolesterol", xlab = "Kolesterol (1 = Normal, 2 = Di Atas Normal, 3 = Jauh Di Atas Normal)",
ylab = "Jumlah Pasien", col = c("#59A14F", "#F28E2B", "#E15759"), ylim = c(0, max(chol_counts) * 1.15)
)
text(bp4, chol_counts, labels = chol_counts, pos = 3, cex = 0.9)
dev.off()

#Grafik 5: Distribusi Glukosa (gluc)
png("output/05_distribusi_glukosa.png", width = 800, height = 600, res = 120)
gluc_counts <- table(df$gluc)
bp5 <- barplot(gluc_counts,main = "Distribusi Tingkat Glukosa",xlab = "Glukosa (1 = Normal, 2 = Di Atas Normal, 3 = Jauh Di Atas Normal)",
ylab = "Jumlah Pasien", col = c("#76B7B2", "#F28E2B", "#E15759"), ylim = c(0, max(gluc_counts) * 1.15)
)
text(bp5, gluc_counts, labels = gluc_counts, pos = 3, cex = 0.9)
dev.off()

cat("Selesai! 5 grafik EDA berhasil disimpan ke folder 'output/'.\n")