# Pasang paket jika belum ada:
# install.packages(c("rpart", "rpart.plot"))

library(rpart)
library(rpart.plot)

# Fungsi menghitung entropy berbasis log2 (satuan bit)
hitung_entropy <- function(y_vec) {
  y_vec <- y_vec[!is.na(y_vec)]
  n <- length(y_vec)
  if (n == 0) return(0.0)
  probs <- as.numeric(table(y_vec)) / n
  probs <- probs[probs > 0]
  -sum(probs * log2(probs))
}

# Fungsi mencetak entropy & information gain pada node di kedalaman `target_depth`
tampilkan_info_tahap <- function(fit_rpart, data_node, target_depth, depth = 0, jalur = "ROOT") {
  if (depth > target_depth || nrow(data_node) == 0) return(invisible(NULL))

  h_node <- hitung_entropy(data_node$Dropout)
  frame_row_idx <- as.numeric(rownames(fit_rpart$frame))
  # Cari baris frame yang paling sesuai dengan node saat ini
  current_node_id <- if (depth == 0) 1L else NA_integer_

  if (depth == target_depth) {
    cat(sprintf("  [%s] n=%d | Entropy=%.4f\n", jalur, nrow(data_node), h_node))

    # Cek apakah ada split yang keluar dari data_node ini menggunakan model rpart
    pred_node <- predict(fit_rpart, newdata = data_node, type = "vector")
    # Cari aturan split pertama pada frame yang memecah data_node
    split_found <- FALSE

    for (i in seq_len(nrow(fit_rpart$frame))) {
      row_f <- fit_rpart$frame[i, ]
      if (row_f$var != "<leaf>" && row_f$n == nrow(data_node)) {
        split_idx <- which(rownames(fit_rpart$splits) == rownames(row_f))
        if (length(split_idx) > 0) {
          s_row <- fit_rpart$splits[split_idx[1], , drop = FALSE]
          var_name <- rownames(s_row)[1]
          thresh <- s_row[1, "index"]
          ncat <- s_row[1, "ncat"]

          if (var_name %in% names(data_node) && is.numeric(data_node[[var_name]])) {
            mask_left <- data_node[[var_name]] < thresh
            mask_left[is.na(mask_left)] <- FALSE
            y_left <- data_node$Dropout[mask_left]
            y_right <- data_node$Dropout[!mask_left]

            if (length(y_left) > 0 && length(y_right) > 0) {
              h_left <- hitung_entropy(y_left)
              h_right <- hitung_entropy(y_right)
              w_left <- length(y_left) / nrow(data_node)
              w_right <- length(y_right) / nrow(data_node)
              weighted_h <- w_left * h_left + w_right * h_right
              ig <- h_node - weighted_h

              cat(sprintf("    Split            : %s < %.4f\n", var_name, thresh))
              cat(sprintf("    Entropy Kiri     : %.4f (n=%d, bobot=%.2f%%)\n", h_left, length(y_left), w_left * 100))
              cat(sprintf("    Entropy Kanan    : %.4f (n=%d, bobot=%.2f%%)\n", h_right, length(y_right), w_right * 100))
              cat(sprintf("    Weighted Child   : %.4f\n", weighted_h))
              cat(sprintf("    Information Gain : %.4f\n", ig))
              split_found <- TRUE
              break
            }
          }
        }
      }
    }

    if (!split_found) {
      tbl <- table(data_node$Dropout)
      mayoritas <- names(which.max(tbl))
      cat(sprintf("    -> Leaf / tidak ada split lanjutan pada tahap ini (mayoritas: %s)\n", mayoritas))
    }
    return(invisible(NULL))
  }

  # Jika belum mencapai target_depth, telusuri split pertama yang cocok dengan ukuran node
  for (i in seq_len(nrow(fit_rpart$frame))) {
    row_f <- fit_rpart$frame[i, ]
    if (row_f$var != "<leaf>" && row_f$n == nrow(data_node)) {
      split_idx <- which(rownames(fit_rpart$splits) == rownames(row_f))
      if (length(split_idx) > 0) {
        s_row <- fit_rpart$splits[split_idx[1], , drop = FALSE]
        var_name <- rownames(s_row)[1]
        thresh <- s_row[1, "index"]

        if (var_name %in% names(data_node) && is.numeric(data_node[[var_name]])) {
          mask_left <- data_node[[var_name]] < thresh
          mask_left[is.na(mask_left)] <- FALSE
          data_left <- data_node[mask_left, , drop = FALSE]
          data_right <- data_node[!mask_left, , drop = FALSE]

          tampilkan_info_tahap(
            fit_rpart = fit_rpart,
            data_node = data_left,
            target_depth = target_depth,
            depth = depth + 1,
            jalur = sprintf("%s -> Kiri (%s < %.2f)", jalur, var_name, thresh)
          )
          tampilkan_info_tahap(
            fit_rpart = fit_rpart,
            data_node = data_right,
            target_depth = target_depth,
            depth = depth + 1,
            jalur = sprintf("%s -> Kanan (%s >= %.2f)", jalur, var_name, thresh)
          )
          break
        }
      }
    }
  }
}

# Fungsi mencetak ringkasan metrik per level dari rpart$frame + visualisasi bertahap
tampilkan_pohon_dan_metrik_per_level <- function(fit_rpart, train_df, max_depth) {
  for (d in seq_len(max_depth)) {
    cat("\n", strrep("=", 80), "\n", sep = "")
    cat(sprintf("TAHAP %d | VISUALISASI POHON SAMPAI KEDALAMAN (maxdepth=%d)\n", d, d))
    cat(sprintf("Rincian Entropy pada node level %d:\n", d - 1))
    cat(strrep("-", 80), "\n", sep = "")

    tampilkan_info_tahap(
      fit_rpart = fit_rpart,
      data_node = train_df,
      target_depth = d - 1,
      depth = 0,
      jalur = "ROOT"
    )

    # Pangkas pohon sementara ke kedalaman `d` untuk divisualisasikan satu per satu
    fit_pruned <- prune(fit_rpart, cp = fit_rpart$cptable[min(d + 1, nrow(fit_rpart$cptable)), "CP"])
    nama_file <- sprintf("decision_tree_depth_%d.png", d)

    png(nama_file, width = 1600 + d * 200, height = 900 + d * 120, res = 150)
    rpart.plot(
      fit_pruned,
      type = 2,
      extra = 104,
      fallen.leaves = TRUE,
      main = sprintf("Decision Tree - Tampilan Bertahap (maxdepth=%d)", d)
    )
    dev.off()

    # Tampilkan juga di viewer/plot window R
    rpart.plot(
      fit_pruned,
      type = 2,
      extra = 104,
      fallen.leaves = TRUE,
      main = sprintf("Decision Tree - Tampilan Bertahap (maxdepth=%d)", d)
    )
    cat(sprintf("\nMenyimpan: %s\n", nama_file))
  }
}

main <- function() {
  df <- read.csv("student_dropout_dataset_clean.csv", stringsAsFactors = TRUE)

  # Hapus kolom Student_ID jika ada
  if ("Student_ID" %in% names(df)) {
    df$Student_ID <- NULL
  }

  # Ubah target Dropout menjadi factor ("Tidak", "Dropout")
  df$Dropout <- ifelse(
    as.character(df$Dropout) == "0", "Tidak",
    ifelse(as.character(df$Dropout) == "1", "Dropout", as.character(df$Dropout))
  )
  df$Dropout <- factor(df$Dropout, levels = c("Tidak", "Dropout"))

  # Bagi data 80:20 (set.seed(1) untuk reproduksibilitas)
  set.seed(1)
  n_total <- nrow(df)
  idx_test <- sample(seq_len(n_total), size = floor(0.2 * n_total))
  train_df <- df[-idx_test, , drop = FALSE]
  test_df <- df[idx_test, , drop = FALSE]

  max_depth_model <- 5
  min_leaf <- 10

  # Model Decision Tree dengan split = "information" (entropy)
  model <- rpart(
    Dropout ~ .,
    data = train_df,
    method = "class",
    parms = list(split = "information"),
    control = rpart.control(
      maxdepth = max_depth_model,
      minbucket = min_leaf,
      cp = 0.0
    )
  )

  # Tampilkan metrik entropy & information gain tiap tahap lalu simpan/tampilkan plot per level
  tampilkan_pohon_dan_metrik_per_level(
    fit_rpart = model,
    train_df = train_df,
    max_depth = max_depth_model
  )

  # Evaluasi pada data uji
  prediksi <- predict(model, newdata = test_df, type = "class")
  prediksi <- factor(prediksi, levels = c("Tidak", "Dropout"))

  cm <- table(Aktual = test_df$Dropout, Prediksi = prediksi)
  cat("\nConfusion Matrix:\n")
  print(cm)

  acc <- mean(prediksi == test_df$Dropout, na.rm = TRUE)
  cat(sprintf("\nAccuracy: %.4f\n", acc))
}

main()