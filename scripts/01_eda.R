library(ggplot2)
library(dplyr)

# bikin folder output kalau belum ada
if (!dir.exists("output")) {
  dir.create("output")
}

# 1. Baca dataset
# pemisahnya pakai titik koma (;) bukan koma
data_pasien <- read.csv("data/cardio_train.csv", sep = ";")

# ubah umur dari hari ke tahun biar gampang dibaca
data_pasien$usia_tahun <- round(data_pasien$age / 365.25, 1)


# 2. Cek ukuran dan isi data
print(dim(data_pasien))
str(data_pasien)
summary(data_pasien)


# 3. Cek data kosong, duplikat, sama tensi yang aneh
# cek nilai kosong (NA)
jumlah_na <- colSums(is.na(data_pasien))
print(jumlah_na)

# cek baris duplikat (kolom id dibuang dulu soalnya id pasti beda tiap baris)
data_tanpa_id <- select(data_pasien, -id)
baris_duplikat <- duplicated(data_tanpa_id)
jumlah_duplikat <- sum(baris_duplikat)
print(paste("Jumlah data duplikat:", jumlah_duplikat))

# cek tensi yang gak masuk akal (misal minus, 0, atau tensi atas lebih kecil dari bawah)
tensi_aneh <- data_pasien$ap_hi < 70 | data_pasien$ap_hi > 250 |
              data_pasien$ap_lo < 40 | data_pasien$ap_lo > 200 |
              data_pasien$ap_hi <= data_pasien$ap_lo
print(paste("Jumlah tensi tidak wajar:", sum(tensi_aneh)))


# 4. Rapikan label target (0 = Sehat, 1 = Sakit)
data_pasien$status_sakit <- factor(
  data_pasien$cardio,
  levels = c(0, 1),
  labels = c("Sehat", "Sakit")
)

tabel_status <- table(data_pasien$status_sakit)
persen_status <- round(prop.table(tabel_status) * 100, 2)
print(tabel_status)
print(persen_status)


# 5. Bikin grafik satu per satu dan simpan ke folder output

# Grafik 1: Jumlah pasien sehat vs sakit
g1 <- ggplot(data_pasien, aes(x = status_sakit, fill = status_sakit)) +
  geom_bar(width = 0.5) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.5) +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(
    title = "Jumlah Pasien Sehat vs Sakit Kardiovaskular",
    x = "Status",
    y = "Jumlah Pasien",
    fill = "Status"
  )

print(g1)
ggsave("output/01_distribusi_target.png", plot = g1, width = 6, height = 4, dpi = 300)


# Grafik 2: Pengaruh kolesterol
data_pasien$ket_kolesterol <- factor(
  data_pasien$cholesterol,
  levels = c(1, 2, 3),
  labels = c("Normal", "Agak Tinggi", "Sangat Tinggi")
)

g2 <- ggplot(data_pasien, aes(x = ket_kolesterol, fill = status_sakit)) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(
    title = "Kolesterol vs Penyakit Kardiovaskular",
    x = "Kategori Kolesterol",
    y = "Jumlah Pasien",
    fill = "Status"
  )

print(g2)
ggsave("output/02_cholesterol_vs_target.png", plot = g2, width = 7, height = 4, dpi = 300)


# Grafik 3: Sebaran usia pasien
g3 <- ggplot(data_pasien, aes(x = status_sakit, y = usia_tahun, fill = status_sakit)) +
  geom_boxplot() +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(
    title = "Sebaran Usia Pasien Sehat vs Sakit",
    x = "Status",
    y = "Usia (Tahun)",
    fill = "Status"
  )

print(g3)
ggsave("output/03_age_boxplot.png", plot = g3, width = 6, height = 4, dpi = 300)


# Grafik 4: Persentase sakit berdasarkan jenis kelamin
data_pasien$ket_gender <- factor(
  data_pasien$gender,
  levels = c(1, 2),
  labels = c("Perempuan", "Laki-laki")
)

g4 <- ggplot(data_pasien, aes(x = ket_gender, fill = status_sakit)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(
    title = "Proporsi Sakit Kardiovaskular per Jenis Kelamin",
    x = "Jenis Kelamin",
    y = "Persentase",
    fill = "Status"
  )

print(g4)
ggsave("output/04_gender_vs_target.png", plot = g4, width = 6, height = 4, dpi = 300)


# Grafik 5: Sebaran tensi atas (ap_hi)
# saring dulu data yang tensinya wajar biar grafiknya gak gepeng
data_tensi_normal <- filter(data_pasien, ap_hi >= 70 & ap_hi <= 250)

g5 <- ggplot(data_tensi_normal, aes(x = status_sakit, y = ap_hi, fill = status_sakit)) +
  geom_boxplot() +
  scale_fill_manual(values = c("#2b8cbe", "#e34a33")) +
  theme_minimal() +
  labs(
    title = "Sebaran Tekanan Darah Sistolik (ap_hi)",
    x = "Status",
    y = "Tensi Sistolik (mmHg)",
    fill = "Status"
  )

print(g5)
ggsave("output/05_blood_pressure_vs_target.png", plot = g5, width = 6, height = 4, dpi = 300)
