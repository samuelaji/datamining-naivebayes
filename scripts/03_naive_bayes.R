library(e1071)
library(caret)
library(ggplot2)

# 1. Baca data bersih yang sudah diseleksi fiturnya
data_bersih <- readRDS("data/cardio_clean.rds")


# 2. Bagi data jadi 80% data latih (train) dan 20% data uji (test)
# set.seed(2026) dipakai supaya pembagian acaknya selalu sama tiap kali dijalankan
set.seed(2026)
indeks_latih <- createDataPartition(data_bersih$target, p = 0.8, list = FALSE)

data_latih <- data_bersih[indeks_latih, ]
data_uji   <- data_bersih[-indeks_latih, ] # tanda minus (-) artinya ambil sisanya (20%)


# 3. Skenario 1 (Utama): Latih model Naive Bayes pakai Laplace = 1
model_utama <- naiveBayes(target ~ ., data = data_latih, laplace = 1)
tebakan_utama <- predict(model_utama, newdata = data_uji)

cm_utama <- confusionMatrix(
  tebakan_utama,
  data_uji$target,
  positive = "CardioDisease",
  mode = "everything"
)

# Ambil angka persentase evaluasi satu per satu biar gampang dibaca
akurasi_1   <- round(cm_utama$overall["Accuracy"] * 100, 2)
precision_1 <- round(cm_utama$byClass["Precision"] * 100, 2)
recall_1    <- round(cm_utama$byClass["Sensitivity"] * 100, 2)
f1_1        <- round(cm_utama$byClass["F1"] * 100, 2)


# 4. Skenario 2: Coba kalau tanpa Laplace Smoothing (Laplace = 0)
model_tanpa_laplace <- naiveBayes(target ~ ., data = data_latih, laplace = 0)
tebakan_tanpa_laplace <- predict(model_tanpa_laplace, newdata = data_uji)

cm_tanpa_laplace <- confusionMatrix(
  tebakan_tanpa_laplace,
  data_uji$target,
  positive = "CardioDisease",
  mode = "everything"
)

akurasi_2   <- round(cm_tanpa_laplace$overall["Accuracy"] * 100, 2)
precision_2 <- round(cm_tanpa_laplace$byClass["Precision"] * 100, 2)
recall_2    <- round(cm_tanpa_laplace$byClass["Sensitivity"] * 100, 2)
f1_2        <- round(cm_tanpa_laplace$byClass["F1"] * 100, 2)


# 5. Skenario 3: Bandingkan kalau pakai data SEBELUM seleksi fitur
data_lengkap <- readRDS("data/cardio_full_features.rds")

set.seed(2026)
indeks_latih_lengkap <- createDataPartition(data_lengkap$target, p = 0.8, list = FALSE)
latih_lengkap <- data_lengkap[indeks_latih_lengkap, ]
uji_lengkap   <- data_lengkap[-indeks_latih_lengkap, ]

model_lengkap <- naiveBayes(target ~ ., data = latih_lengkap, laplace = 1)
tebakan_lengkap <- predict(model_lengkap, newdata = uji_lengkap)

cm_lengkap <- confusionMatrix(
  tebakan_lengkap,
  uji_lengkap$target,
  positive = "CardioDisease",
  mode = "everything"
)

akurasi_3   <- round(cm_lengkap$overall["Accuracy"] * 100, 2)
precision_3 <- round(cm_lengkap$byClass["Precision"] * 100, 2)
recall_3    <- round(cm_lengkap$byClass["Sensitivity"] * 100, 2)
f1_3        <- round(cm_lengkap$byClass["F1"] * 100, 2)


# 6. Gabungkan ketiga hasil tadi jadi satu tabel perbandingan
tabel_perbandingan <- data.frame(
  Skenario = c(
    "Sebelum Seleksi Fitur (Laplace = 1)",
    "Setelah Seleksi Fitur (Laplace = 1)",
    "Setelah Seleksi Fitur (Laplace = 0)"
  ),
  Akurasi   = c(akurasi_3, akurasi_1, akurasi_2),
  Precision = c(precision_3, precision_1, precision_2),
  Recall    = c(recall_3, recall_1, recall_2),
  F1_Score  = c(f1_3, f1_1, f1_2)
)

print(tabel_perbandingan)
print(cm_utama)


# 7. Gambar grafik Confusion Matrix dari model utama dan simpan sebagai 06_confusion_matrix.png
data_kotak_cm <- as.data.frame(cm_utama$table)

grafik_cm <- ggplot(data_kotak_cm, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), size = 6, fontface = "bold", color = "white") +
  scale_fill_gradient(low = "#6baed6", high = "#08519c") +
  theme_minimal() +
  labs(
    title = "Confusion Matrix Model Naive Bayes",
    subtitle = paste0("Akurasi: ", akurasi_1, "% | Precision: ", precision_1, "% | Recall: ", recall_1, "%"),
    x = "Kondisi Asli Pasien",
    y = "Hasil Tebakan Model"
  )

print(grafik_cm)
ggsave("output/06_confusion_matrix.png", plot = grafik_cm, width = 6, height = 5, dpi = 300)
