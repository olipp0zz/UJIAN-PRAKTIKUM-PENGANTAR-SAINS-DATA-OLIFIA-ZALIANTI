# ============================================================
# UJIAN PRAKTIKUM PENGANTAR SAINS DATA 2026 - PAKET C
# Implementasi menggunakan R
# Nama  : OLIFIA ZALIANTI
# NIM   : F1A224042
# Kelas : B
# Paket : C

cat("==============================================\\n")
cat("UJIAN PRAKTIKUM PENGANTAR SAINS DATA 2026\\n")
cat("Nama  : OLIFIA ZALIANTI\\n")
cat("NIM   : F1A224042\\n")
cat("Kelas : B\\n")
cat("PAKET C\\n")
cat("==============================================\\n\\n")


set.seed(123)
output_dir <- "output_paket_c"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# Paket rpart digunakan untuk klasifikasi pohon keputusan.
if (!requireNamespace("rpart", quietly = TRUE)) {
  install.packages("rpart", repos = "https://cloud.r-project.org")
}
library(rpart)

url_profil <- paste0(
  "https://raw.githubusercontent.com/irzal/dataset-kuliah/",
  "refs/heads/main/profil_belajar_siswa.csv"
)
url_nilai <- paste0(
  "https://raw.githubusercontent.com/irzal/dataset-kuliah/",
  "refs/heads/main/nilai_siswa.csv"
)
url_ads <- paste0(
  "https://raw.githubusercontent.com/YBIFoundation/Dataset/",
  "main/Advertising.csv"
)

# Fungsi bantu untuk menyimpan tabel.
save_csv <- function(x, filename) {
  write.csv(x, file.path(output_dir, filename),
            row.names = FALSE, na = "")
}

# Fungsi ringkasan struktur dan statistik.
eda_dataset <- function(data, nama) {
  cat("\n\n==============================\n")
  cat("EDA:", nama, "\n")
  cat("==============================\n")
  cat("Dimensi:", nrow(data), "baris x", ncol(data), "kolom\n")
  cat("\nNama variabel:\n")
  print(names(data))
  cat("\nStruktur:\n")
  str(data)
  cat("\nRingkasan statistik:\n")
  print(summary(data))

  tipe <- data.frame(
    Variabel = names(data),
    Tipe_Data = vapply(data, function(x) paste(class(x), collapse = "/"),
                       character(1))
  )
  save_csv(tipe, paste0("tipe_data_", nama, ".csv"))

  # Frekuensi variabel kategorik.
  kategorik <- names(data)[vapply(data, function(x)
    is.character(x) || is.factor(x), logical(1))]
  for (v in kategorik) {
    cat("\nFrekuensi", v, ":\n")
    print(table(data[[v]], useNA = "ifany"))
  }

  # Statistik deskriptif numerik.
  numerik <- names(data)[vapply(data, is.numeric, logical(1))]
  if (length(numerik) > 0) {
    stat <- do.call(rbind, lapply(numerik, function(v) {
      x <- data[[v]]
      data.frame(
        Variabel = v,
        N = sum(!is.na(x)),
        Missing = sum(is.na(x)),
        Mean = mean(x, na.rm = TRUE),
        SD = sd(x, na.rm = TRUE),
        Minimum = min(x, na.rm = TRUE),
        Median = median(x, na.rm = TRUE),
        Maksimum = max(x, na.rm = TRUE)
      )
    }))
    save_csv(stat, paste0("statistik_numerik_", nama, ".csv"))
    print(stat)
  }
}

# Fungsi pemeriksaan kualitas data.
quality_check <- function(data, nama) {
  hasil <- data.frame(
    Dataset = nama,
    Jumlah_Baris = nrow(data),
    Jumlah_Kolom = ncol(data),
    Total_Missing = sum(is.na(data)),
    Baris_Duplikat = sum(duplicated(data))
  )
  cat("\nPemeriksaan kualitas", nama, ":\n")
  print(hasil)
  save_csv(hasil, paste0("kualitas_", nama, ".csv"))
  invisible(hasil)
}

# Fungsi imputasi nilai hilang.
mode_value <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return("Tidak diketahui")
  names(which.max(table(x)))
}

impute_data <- function(data) {
  for (v in names(data)) {
    if (anyNA(data[[v]])) {
      if (is.numeric(data[[v]])) {
        med <- median(data[[v]], na.rm = TRUE)
        if (!is.finite(med)) med <- 0
        data[[v]][is.na(data[[v]])] <- med
      } else {
        mv <- mode_value(as.character(data[[v]]))
        data[[v]][is.na(data[[v]])] <- mv
      }
    }
  }
  data
}

# Stratified 80:20 split.
stratified_split <- function(y, train_prop = 0.80) {
  train_idx <- unlist(lapply(split(seq_along(y), y), function(idx) {
    n_train <- floor(length(idx) * train_prop)
    if (length(idx) > 1) n_train <- max(1, min(n_train, length(idx) - 1))
    sample(idx, n_train)
  }))
  sort(train_idx)
}

# Metrik klasifikasi untuk seluruh kelas.
classification_metrics <- function(actual, predicted) {
  actual <- factor(actual)
  predicted <- factor(predicted, levels = levels(actual))
  cm <- table(Aktual = actual, Prediksi = predicted)
  kelas <- levels(actual)

  per_class <- do.call(rbind, lapply(kelas, function(k) {
    tp <- cm[k, k]
    fp <- sum(cm[, k]) - tp
    fn <- sum(cm[k, ]) - tp
    precision <- if ((tp + fp) == 0) 0 else tp / (tp + fp)
    recall <- if ((tp + fn) == 0) 0 else tp / (tp + fn)
    f1 <- if ((precision + recall) == 0) 0 else
      2 * precision * recall / (precision + recall)
    data.frame(Kelas = k, Precision = precision,
               Recall = recall, F1_Score = f1)
  }))

  overall <- data.frame(
    Accuracy = sum(diag(cm)) / sum(cm),
    Precision_Macro = mean(per_class$Precision),
    Recall_Macro = mean(per_class$Recall),
    F1_Macro = mean(per_class$F1_Score)
  )
  list(confusion = cm, per_class = per_class, overall = overall)
}

# 1. DATA COLLECTION DAN EDA
cat("Mengunduh dataset dari GitHub...\n")
profil_raw <- read.csv(url_profil, stringsAsFactors = FALSE,
                       na.strings = c("", "NA"))
nilai_raw <- read.csv(url_nilai, stringsAsFactors = FALSE,
                      na.strings = c("", "NA"))
ads_raw <- read.csv(url_ads, stringsAsFactors = FALSE,
                    na.strings = c("", "NA"))

eda_dataset(profil_raw, "profil")
eda_dataset(nilai_raw, "nilai")
eda_dataset(ads_raw, "advertising")

quality_check(profil_raw, "profil")
quality_check(nilai_raw, "nilai")
quality_check(ads_raw, "advertising")

# 2. DATA CLEANING DAN FEATURE ENGINEERING
# Hapus baris duplikat.
profil <- profil_raw[!duplicated(profil_raw), ]
nilai <- nilai_raw[!duplicated(nilai_raw), ]
ads <- ads_raw[!duplicated(ads_raw), ]

# Pastikan kolom numerik terbaca sebagai numerik.
kolom_profil_num <- c("Kehadiran_Persen", "Jam_Belajar_Per_Minggu",
                      "Rata_Tugas_Smt1", "Rata_UTS_Smt1",
                      "Rata_Akhir_Smt1")
for (v in intersect(kolom_profil_num, names(profil))) {
  profil[[v]] <- as.numeric(profil[[v]])
}

kolom_nilai_num <- c("Semester", "Nilai_Tugas", "Nilai_UTS",
                     "Nilai_UAS", "Nilai_Akhir")
for (v in intersect(kolom_nilai_num, names(nilai))) {
  nilai[[v]] <- as.numeric(nilai[[v]])
}

for (v in names(ads)) ads[[v]] <- as.numeric(ads[[v]])

# Penanganan nilai tidak wajar: kehadiran dan nilai akademik harus 0-100.
if ("Kehadiran_Persen" %in% names(profil)) {
  profil$Kehadiran_Persen[
    profil$Kehadiran_Persen < 0 | profil$Kehadiran_Persen > 100
  ] <- NA
}
nilai_akademik <- c("Rata_Tugas_Smt1", "Rata_UTS_Smt1", "Rata_Akhir_Smt1")
for (v in intersect(nilai_akademik, names(profil))) {
  profil[[v]][profil[[v]] < 0 | profil[[v]] > 100] <- NA
}
for (v in intersect(c("Nilai_Tugas", "Nilai_UTS", "Nilai_UAS",
                      "Nilai_Akhir"), names(nilai))) {
  nilai[[v]][nilai[[v]] < 0 | nilai[[v]] > 100] <- NA
}

# Integrasi: gunakan nilai Semester 1 saja agar tidak memakai nilai semester 2
# yang berpotensi berhubungan langsung dengan target Status_Smt2.
nilai_smt1 <- subset(nilai, Semester == 1)
nilai_agregat <- aggregate(
  cbind(Nilai_Tugas, Nilai_UTS, Nilai_UAS, Nilai_Akhir) ~ NIS,
  data = nilai_smt1, FUN = function(x) mean(x, na.rm = TRUE)
)
names(nilai_agregat)[-1] <- paste0("Rerata_", names(nilai_agregat)[-1])

student <- merge(profil, nilai_agregat, by = "NIS", all.x = TRUE)

# Minimal dua fitur baru.
student$Kelompok_Jam_Belajar <- cut(
  student$Jam_Belajar_Per_Minggu,
  breaks = c(-Inf, 4, 8, Inf),
  labels = c("Rendah", "Sedang", "Tinggi"),
  right = TRUE
)
student$Kategori_Kehadiran <- cut(
  student$Kehadiran_Persen,
  breaks = c(-Inf, 74, 89, Inf),
  labels = c("Rendah", "Sedang", "Tinggi"),
  right = TRUE
)

# Fitur tambahan: rerata nilai akademik semester 1.
nilai_features <- grep("^Rerata_", names(student), value = TRUE)
student$Rerata_Nilai_Smt1 <- rowMeans(student[, nilai_features, drop = FALSE],
                                      na.rm = TRUE)

# Identitas NIS tidak digunakan sebagai prediktor.
student <- impute_data(student)
student$Status_Smt2 <- as.factor(student$Status_Smt2)

# Simpan dataset bersih dan terintegrasi.
save_csv(student, "student_integrated.csv")
cat("\nDimensi student_integrated:", dim(student), "\n")
cat("Distribusi target Status_Smt2:\n")
print(table(student$Status_Smt2))

# Siapkan Advertising.
ads <- impute_data(ads)
save_csv(ads, "advertising_clean.csv")

# 3. SUPERVISED LEARNING - KLASIFIKASI
# Buang identitas NIS dari fitur model.
predictor_names <- setdiff(names(student), c("NIS", "Status_Smt2"))
# Buang kolom konstan agar model lebih stabil.
predictor_names <- predictor_names[vapply(
  student[predictor_names],
  function(x) length(unique(x)) > 1,
  logical(1)
)]

set.seed(123)
idx_train <- stratified_split(student$Status_Smt2, 0.80)
train_data <- student[idx_train, c("Status_Smt2", predictor_names),
                      drop = FALSE]
test_data <- student[-idx_train, c("Status_Smt2", predictor_names),
                     drop = FALSE]

# Pastikan faktor pada testing memiliki level yang sama dengan training.
for (v in predictor_names) {
  if (is.character(train_data[[v]])) train_data[[v]] <- factor(train_data[[v]])
  if (is.character(test_data[[v]])) test_data[[v]] <- factor(test_data[[v]])
  if (is.factor(train_data[[v]])) {
    test_data[[v]] <- factor(test_data[[v]],
                             levels = levels(train_data[[v]]))
    # Level baru pada testing dipetakan ke level paling sering pada training.
    if (anyNA(test_data[[v]])) {
      test_data[[v]][is.na(test_data[[v]])] <-
        names(which.max(table(train_data[[v]])))
    }
  }
}

formula_cls <- as.formula(
  paste("Status_Smt2 ~", paste(predictor_names, collapse = " + "))
)
model_cls <- rpart(
  formula_cls,
  data = train_data,
  method = "class",
  control = rpart.control(cp = 0.01, minsplit = 10)
)

pred_cls <- predict(model_cls, newdata = test_data, type = "class")
eval_cls <- classification_metrics(test_data$Status_Smt2, pred_cls)

cat("\nConfusion matrix klasifikasi:\n")
print(eval_cls$confusion)
cat("\nMetrik per kelas:\n")
print(eval_cls$per_class)
cat("\nMetrik keseluruhan (macro):\n")
print(eval_cls$overall)

prediksi_klasifikasi <- data.frame(
  Data_Index = which(seq_len(nrow(student)) %in% setdiff(seq_len(nrow(student)),
                                                        idx_train)),
  Aktual = as.character(test_data$Status_Smt2),
  Prediksi = as.character(pred_cls)
)
save_csv(prediksi_klasifikasi, "classification_predictions.csv")
save_csv(as.data.frame.matrix(eval_cls$confusion),
         "classification_confusion_matrix.csv")
save_csv(eval_cls$per_class, "classification_metrics_per_class.csv")
save_csv(eval_cls$overall, "classification_metrics_overall.csv")

# Visualisasi confusion matrix.
png(file.path(output_dir, "confusion_matrix.png"),
    width = 1000, height = 800, res = 120)
par(mar = c(6, 6, 4, 2))
image(
  x = seq_len(ncol(eval_cls$confusion)),
  y = seq_len(nrow(eval_cls$confusion)),
  z = t(as.matrix(eval_cls$confusion[nrow(eval_cls$confusion):1, ])),
  axes = FALSE, xlab = "Prediksi", ylab = "Aktual",
  main = "Confusion Matrix - Klasifikasi Status Semester 2"
)
axis(1, at = seq_len(ncol(eval_cls$confusion)),
     labels = colnames(eval_cls$confusion))
axis(2, at = seq_len(nrow(eval_cls$confusion)),
     labels = rev(rownames(eval_cls$confusion)), las = 1)
for (i in seq_len(nrow(eval_cls$confusion))) {
  for (j in seq_len(ncol(eval_cls$confusion))) {
    text(j, nrow(eval_cls$confusion) - i + 1,
         eval_cls$confusion[i, j], cex = 1.4)
  }
}
dev.off()

# 4. UNSUPERVISED LEARNING - CLUSTERING
# Clustering menggunakan variabel numerik profil dan rerata nilai semester 1.
cluster_vars <- intersect(
  c("Kehadiran_Persen", "Jam_Belajar_Per_Minggu",
    "Rata_Tugas_Smt1", "Rata_UTS_Smt1", "Rata_Akhir_Smt1",
    "Rerata_Nilai_Smt1"),
  names(student)
)
cluster_data <- student[, cluster_vars, drop = FALSE]
cluster_data <- impute_data(cluster_data)

# Hilangkan fitur dengan varians nol.
cluster_vars <- cluster_vars[vapply(cluster_data, function(x)
  sd(x, na.rm = TRUE) > 0, logical(1))]
cluster_data <- cluster_data[, cluster_vars, drop = FALSE]
scaled_cluster <- scale(cluster_data)

set.seed(123)
k <- 3
km <- kmeans(scaled_cluster, centers = k, nstart = 25)
student_clustered <- student
student_clustered$Cluster <- factor(km$cluster)
save_csv(student_clustered, "student_clustered.csv")

# Ringkasan karakteristik cluster.
cluster_summary <- aggregate(
  student[, cluster_vars, drop = FALSE],
  by = list(Cluster = km$cluster),
  FUN = mean
)
save_csv(cluster_summary, "cluster_summary.csv")
cat("\nJumlah anggota setiap cluster:\n")
print(table(student_clustered$Cluster))
cat("\nRata-rata karakteristik cluster:\n")
print(cluster_summary)

# Visualisasi cluster pada dua komponen utama PCA.
pca <- prcomp(scaled_cluster, center = FALSE, scale. = FALSE)
pca_df <- data.frame(
  PC1 = pca$x[, 1],
  PC2 = pca$x[, 2],
  Cluster = factor(km$cluster)
)
png(file.path(output_dir, "student_clusters.png"),
    width = 1000, height = 800, res = 120)
plot(pca_df$PC1, pca_df$PC2,
     col = as.integer(pca_df$Cluster), pch = 19,
     xlab = "Komponen Utama 1", ylab = "Komponen Utama 2",
     main = "Visualisasi Clustering Siswa (K-means, k = 3)")
legend("topright", legend = paste("Cluster", levels(pca_df$Cluster)),
       col = seq_len(k), pch = 19)
dev.off()

# 5. REGRESI - ADVERTISING DENGAN TARGET SALES
set.seed(123)
idx_ads_train <- sample(seq_len(nrow(ads)),
                        size = floor(0.80 * nrow(ads)))
ads_train <- ads[idx_ads_train, , drop = FALSE]
ads_test <- ads[-idx_ads_train, , drop = FALSE]

model_reg <- lm(Sales ~ ., data = ads_train)
pred_sales <- predict(model_reg, newdata = ads_test)

mae <- mean(abs(ads_test$Sales - pred_sales))
rmse <- sqrt(mean((ads_test$Sales - pred_sales)^2))
r_squared <- 1 - sum((ads_test$Sales - pred_sales)^2) /
  sum((ads_test$Sales - mean(ads_test$Sales))^2)

reg_metrics <- data.frame(
  Model = "Linear Regression",
  Target = "Sales",
  MAE = mae,
  RMSE = rmse,
  R_Squared = r_squared,
  Jumlah_Data_Training = nrow(ads_train),
  Jumlah_Data_Testing = nrow(ads_test)
)
cat("\nMetrik regresi Advertising:\n")
print(reg_metrics)
save_csv(reg_metrics, "regression_metrics.csv")

reg_predictions <- data.frame(
  Aktual_Sales = ads_test$Sales,
  Prediksi_Sales = as.numeric(pred_sales),
  Residual = ads_test$Sales - as.numeric(pred_sales)
)
save_csv(reg_predictions, "regression_predictions.csv")

# Visualisasi aktual vs prediksi.
png(file.path(output_dir, "regression_actual_vs_predicted.png"),
    width = 1000, height = 800, res = 120)
plot(ads_test$Sales, pred_sales, pch = 19,
     xlab = "Sales Aktual", ylab = "Sales Prediksi",
     main = "Regresi Advertising: Aktual vs Prediksi")
abline(0, 1, lty = 2, lwd = 2)
dev.off()

# 6. VALIDASI DAN RINGKASAN EKSPOR
cat("\n====================================\n")
cat("PIPELINE SELESAI\n")
cat("Folder output:", normalizePath(output_dir), "\n")
cat("File yang dihasilkan:\n")
print(list.files(output_dir))
cat("====================================\n")
