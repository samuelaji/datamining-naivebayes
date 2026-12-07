library(e1071)
library(caret)
library(ggplot2)

df_clean <- readRDS("data/cardio_clean.rds")

evaluasi_nb <- function(dataset, nama_skenario, nilai_laplace = 1) {
  set.seed(2026)
  idx <- createDataPartition(dataset$target, p = 0.8, list = FALSE)
  train_d <- dataset[idx, ]
  test_d  <- dataset[-idx, ]

  model <- naiveBayes(target ~ ., data = train_d, laplace = nilai_laplace)
  pred  <- predict(model, newdata = test_d)
  cm    <- confusionMatrix(pred, test_d$target, positive = "CardioDisease", mode = "everything")

  return(list(
    skenario  = nama_skenario,
    accuracy  = round(cm$overall["Accuracy"] * 100, 2),
    precision = round(cm$byClass["Precision"] * 100, 2),
    recall    = round(cm$byClass["Sensitivity"] * 100, 2),
    f1        = round(cm$byClass["F1"] * 100, 2),
    cm_obj    = cm
  ))
}

hasil_clean_lap1 <- evaluasi_nb(df_clean, "Setelah Seleksi Fitur (Laplace = 1)", 1)
hasil_clean_lap0 <- evaluasi_nb(df_clean, "Setelah Seleksi Fitur (Laplace = 0)", 0)

if (file.exists("data/cardio_full_features.rds")) {
  df_full <- readRDS("data/cardio_full_features.rds")
  hasil_full <- evaluasi_nb(df_full, "Sebelum Seleksi Fitur (Laplace = 1)", 1)
  tabel_perbandingan <- rbind(
    data.frame(Skenario = hasil_full$skenario, Akurasi = hasil_full$accuracy,
               Precision = hasil_full$precision, Recall = hasil_full$recall, F1_Score = hasil_full$f1),
    data.frame(Skenario = hasil_clean_lap1$skenario, Akurasi = hasil_clean_lap1$accuracy,
               Precision = hasil_clean_lap1$precision, Recall = hasil_clean_lap1$recall, F1_Score = hasil_clean_lap1$f1),
    data.frame(Skenario = hasil_clean_lap0$skenario, Akurasi = hasil_clean_lap0$accuracy,
               Precision = hasil_clean_lap0$precision, Recall = hasil_clean_lap0$recall, F1_Score = hasil_clean_lap0$f1)
  )
} else {
  tabel_perbandingan <- rbind(
    data.frame(Skenario = hasil_clean_lap1$skenario, Akurasi = hasil_clean_lap1$accuracy,
               Precision = hasil_clean_lap1$precision, Recall = hasil_clean_lap1$recall, F1_Score = hasil_clean_lap1$f1),
    data.frame(Skenario = hasil_clean_lap0$skenario, Akurasi = hasil_clean_lap0$accuracy,
               Precision = hasil_clean_lap0$precision, Recall = hasil_clean_lap0$recall, F1_Score = hasil_clean_lap0$f1)
  )
}

cat("\n=== TABEL PERBANDINGAN PERFORMA MODEL ===\n")
print(tabel_perbandingan)
print(hasil_clean_lap1$cm_obj)

cm_df <- as.data.frame(hasil_clean_lap1$cm_obj$table)
p_cm <- ggplot(cm_df, aes(x = Reference, y = Prediction, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Freq), size = 6, fontface = "bold", color = "white") +
  scale_fill_gradient(low = "#6baed6", high = "#08519c") +
  theme_minimal() +
  labs(title = "Confusion Matrix Model Naive Bayes",
       subtitle = paste0("Akurasi: ", hasil_clean_lap1$accuracy, "% | ",
                         "Precision: ", hasil_clean_lap1$precision, "% | ",
                         "Recall: ", hasil_clean_lap1$recall, "%"),
       x = "Kelas Aktual (Sebenarnya)", y = "Kelas Prediksi Model")

print(p_cm)
ggsave("output/04_confusion_matrix.png", plot = p_cm, width = 6, height = 5, dpi = 300)
