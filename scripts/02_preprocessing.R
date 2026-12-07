library(dplyr)

# 1. Baca data mentah
data_mentah <- read.csv("data/cardio_train.csv", sep = ";")
print(paste("Jumlah baris awal:", nrow(data_mentah)))


# 2. Hapus kolom ID dan data kembar (duplikat)
# kolom id dibuang dulu biar baris yang datanya kembar bisa ketahuan
data_tanpa_id <- select(data_mentah, -id)
data_unik <- distinct(data_tanpa_id)
print(paste("Jumlah baris setelah hapus duplikat:", nrow(data_unik)))


# 3. Buang data yang angkanya gak masuk akal (outlier medis)
# saring satu per satu biar gampang dicek kalau ada yang keliru
data_bersih <- filter(
  data_unik,
  ap_hi >= 70 & ap_hi <= 250,   # tensi atas wajar
  ap_lo >= 40 & ap_lo <= 200,   # tensi bawah wajar
  ap_hi > ap_lo,                # tensi atas harus lebih besar dari tensi bawah
  height >= 120 & height <= 220, # tinggi badan 120 - 220 cm
  weight >= 30 & weight <= 200   # berat badan 30 - 200 kg
)
print(paste("Jumlah baris setelah buang data aneh:", nrow(data_bersih)))


# 4. Bikin kolom baru dan kelompokkan angka jadi kategori (binning)
# hitung umur dalam tahun dan hitung BMI (berat dibagi tinggi meter kuadrat)
data_bersih$usia_tahun <- data_bersih$age / 365.25
data_bersih$nilai_bmi <- data_bersih$weight / ((data_bersih$height / 100) ^ 2)

# kelompokkan umur
data_bersih$kelompok_usia <- cut(
  data_bersih$usia_tahun,
  breaks = c(0, 45, 52, 58, 100),
  labels = c("DewasaMuda", "ParuhBayaAwal", "ParuhBayaAkhir", "PraLansia")
)

# kelompokkan BMI
data_bersih$kategori_bmi <- cut(
  data_bersih$nilai_bmi,
  breaks = c(0, 18.5, 24.9, 29.9, 100),
  labels = c("Underweight", "Normal", "Overweight", "Obesitas")
)

# kelompokkan tekanan darah (pakai if-else bertingkat biar jelas)
data_bersih$kategori_tensi <- ifelse(
  data_bersih$ap_hi < 120 & data_bersih$ap_lo < 80,
  "Normal",
  ifelse(data_bersih$ap_hi < 140 & data_bersih$ap_lo < 90, "Prehipertensi", "Hipertensi")
)


# 5. Ubah kolom kategori jadi tipe factor satu per satu (tanpa loop lapply)
data_bersih$gender <- factor(data_bersih$gender)
data_bersih$cholesterol <- factor(data_bersih$cholesterol)
data_bersih$gluc <- factor(data_bersih$gluc)
data_bersih$smoke <- factor(data_bersih$smoke)
data_bersih$alco <- factor(data_bersih$alco)
data_bersih$active <- factor(data_bersih$active)
data_bersih$kelompok_usia <- droplevels(factor(data_bersih$kelompok_usia))
data_bersih$kategori_bmi <- droplevels(factor(data_bersih$kategori_bmi))
data_bersih$kategori_tensi <- droplevels(factor(data_bersih$kategori_tensi))

# kolom target tetap dinamai "target" supaya nyambung sama file 03_naive_bayes.R
data_bersih$target <- factor(
  data_bersih$cardio,
  levels = c(0, 1),
  labels = c("Normal", "CardioDisease")
)


# 6. Simpan versi lengkap sebelum seleksi fitur (buat bahan perbandingan akurasi)
# buang kolom angka mentah yang sudah diwakili sama kolom kategori
data_lengkap <- select(
  data_bersih,
  -age, -usia_tahun, -height, -weight, -nilai_bmi, -ap_hi, -ap_lo, -cardio
)

saveRDS(data_lengkap, "data/cardio_full_features.rds")
print(paste("Data sebelum reduksi disimpan. Jumlah kolom:", ncol(data_lengkap)))


# 7. Seleksi fitur pakai uji Chi-Square (kalau p-value < 0.05 berarti kolomnya kepakai)
daftar_kolom <- c(
  "gender", "cholesterol", "gluc", "smoke", "alco",
  "active", "kelompok_usia", "kategori_bmi", "kategori_tensi"
)

fitur_lolos <- c() # wadah kosong buat nyimpen nama kolom yang lolos uji

for (nama_kolom in daftar_kolom) {
  tabel_silang <- table(data_lengkap[[nama_kolom]], data_lengkap$target)
  hasil_uji <- chisq.test(tabel_silang)
  nilai_p <- hasil_uji$p.value

  # cek apakah nilainya valid dan di bawah 0.05
  if (!is.na(nilai_p) && nilai_p < 0.05) {
    print(paste(nama_kolom, "-> LOLOS (p-value:", round(nilai_p, 5), ")"))
    fitur_lolos <- c(fitur_lolos, nama_kolom)
  } else {
    print(paste(nama_kolom, "-> DIBUANG (p-value:", round(nilai_p, 5), ")"))
  }
}


# 8. Ambil kolom yang lolos saja + kolom target, lalu simpan jadi data final
kolom_final <- c(fitur_lolos, "target")
data_final <- select(data_lengkap, all_of(kolom_final))

print(paste("Jumlah baris final:", nrow(data_final), "| Jumlah kolom final:", ncol(data_final)))
saveRDS(data_final, "data/cardio_clean.rds")
