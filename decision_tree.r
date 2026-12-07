library(rpart)
library(rpart.plot)

df <- read.csv("student_dropout_dataset_clean.csv", stringsAsFactors = TRUE)

# ---- Persiapan data ----
df$Student_ID <- NULL
lv <- c("Tidak", "Dropout")
df$Dropout <- factor(df$Dropout, levels = c(0, 1), labels = lv)

# ---- Bagi data 80:20 ----
set.seed(1)
idx   <- sample(nrow(df), floor(0.8 * nrow(df)))
train <- df[idx, ]
test  <- df[-idx, ]

# ---- Fungsi entropy (satuan bit, log2) ----
hitung_entropy <- function(y_vec) {
  y_vec <- y_vec[!is.na(y_vec)]
  n <- length(y_vec)
  if (n == 0) return(0.0)
  probs <- as.numeric(table(y_vec)) / n
  probs <- probs[probs > 0]
  -sum(probs * log2(probs))
}

# Entropy dari jumlah tiap kelas (mis. c(Tidak, Dropout)) hasil rpart$frame
entropy_dari_jumlah <- function(cnt) {
  p <- cnt / sum(cnt)
  p <- p[p > 0]
  -sum(p * log2(p))
}

# ---- Cetak entropy & information gain semua node pada kedalaman `target_depth` ----
tampilkan_info_tahap <- function(fit_rpart, target_depth) {
  fr  <- fit_rpart$frame
  id  <- as.numeric(rownames(fr))        # nomor node (anak kiri = 2*id, kanan = 2*id+1)
  dep <- floor(log2(id))                 # kedalaman node (root = 0)
  cnt <- fr$yval2[, 2:3, drop = FALSE]   # jumlah kelas: Tidak, Dropout
  lab <- labels(fit_rpart)               # kondisi split menuju tiap node

  for (i in which(dep == target_depth)) {
    h_node <- entropy_dari_jumlah(cnt[i, ])
    cat(sprintf("  [Node %d] n=%d | Entropy=%.4f\n", id[i], fr$n[i], h_node))

    if (as.character(fr$var[i]) == "<leaf>") {
      mayoritas <- lv[which.max(cnt[i, ])]
      cat(sprintf("    -> Leaf / tidak ada split lanjutan (mayoritas: %s)\n", mayoritas))
      next
    }

    il <- which(id == 2 * id[i])
    ir <- which(id == 2 * id[i] + 1)
    h_left  <- entropy_dari_jumlah(cnt[il, ])
    h_right <- entropy_dari_jumlah(cnt[ir, ])
    w_left  <- fr$n[il] / fr$n[i]
    w_right <- fr$n[ir] / fr$n[i]
    weighted_h <- w_left * h_left + w_right * h_right
    ig <- h_node - weighted_h

    cat(sprintf("    Split            : %s\n", as.character(fr$var[i])))
    cat(sprintf("    Kiri  (%s)\n", lab[il]))
    cat(sprintf("    Kanan (%s)\n", lab[ir]))
    cat(sprintf("    Entropy Kiri     : %.4f (n=%d, bobot=%.2f%%)\n", h_left, fr$n[il], w_left * 100))
    cat(sprintf("    Entropy Kanan    : %.4f (n=%d, bobot=%.2f%%)\n", h_right, fr$n[ir], w_right * 100))
    cat(sprintf("    Weighted Child   : %.4f\n", weighted_h))
    cat(sprintf("    Information Gain : %.4f\n", ig))
  }
}

# ---- Tampilan bertahap dari SATU pohon (dipotong per kedalaman) ----
tampilkan_pohon_bertahap <- function(fit_rpart, max_depth) {
  id       <- as.numeric(rownames(fit_rpart$frame))
  dep      <- floor(log2(id))
  internal <- as.character(fit_rpart$frame$var) != "<leaf>"

  for (d in seq_len(max_depth)) {
    cat("\n", strrep("=", 80), "\n", sep = "")
    cat(sprintf("TAHAP %d | POHON SAMPAI KEDALAMAN %d\n", d, d))
    cat(sprintf("Rincian Entropy pada node level %d:\n", d - 1))
    cat(strrep("-", 80), "\n", sep = "")

    tampilkan_info_tahap(fit_rpart, target_depth = d - 1)

    # Node internal di kedalaman d dijadikan daun
    toss  <- id[dep == d & internal]
    fit_d <- if (length(toss) > 0) snip.rpart(fit_rpart, toss = toss) else fit_rpart

    nama_file <- sprintf("pohon_tahap_%d.png", d)
    png(nama_file, width = 1600 + d * 300, height = 900 + d * 150, res = 150)
    rpart.plot(fit_d, type = 4, extra = 104, fallen.leaves = TRUE,
               varlen = 0, faclen = 0, roundint = FALSE, Margin = 0.03,
               main = sprintf("Decision Tree - Kedalaman %d", d))
    invisible(dev.off())
    cat(sprintf("\nMenyimpan: %s\n", nama_file))
  }
}

# ---- Model lengkap (maxdepth = 5) ----
model <- rpart(Dropout ~ ., data = train, method = "class",
               parms   = list(split = "information"),
               control = rpart.control(maxdepth = 5, minbucket = 10, cp = 0))

# ---- Model ringkas untuk slide (maxdepth = 3) ----
model_kecil <- rpart(Dropout ~ ., data = train, method = "class",
                     parms   = list(split = "information"),
                     control = rpart.control(maxdepth = 3, minbucket = 10, cp = 0))

# ---- Entropy & Information Gain per tahap ----
# Cek silang entropy root (hitung manual), harus sama dengan Node 1 di Tahap 1
cat("Entropy root (hitung manual):", round(hitung_entropy(train$Dropout), 4), "\n")
tampilkan_pohon_bertahap(model, max_depth = 5)

# ---- Visualisasi: pohon LENGKAP ----
# PDF (vektor): bisa di-zoom sebesar apa pun, tulisan tetap tajam
pdf("pohon_dropout.pdf", width = 30, height = 15)
rpart.plot(model, type = 4, extra = 104,
           fallen.leaves = TRUE, varlen = 0, faclen = 0,
           roundint = FALSE, Margin = 0.03)
invisible(dev.off())

# PNG besar (untuk dimasukkan ke laporan/slide)
png("pohon_dropout.png", width = 6000, height = 3000, res = 200)
rpart.plot(model, type = 4, extra = 104,
           fallen.leaves = TRUE, varlen = 0, faclen = 0,
           roundint = FALSE, Margin = 0.03)
invisible(dev.off())

# ---- Visualisasi: pohon RINGKAS (slide) ----
png("pohon_dropout_kecil.png", width = 2400, height = 1200, res = 150)
rpart.plot(model_kecil, type = 4, extra = 104,
           fallen.leaves = TRUE, varlen = 0, faclen = 0,
           roundint = FALSE, Margin = 0.03)
invisible(dev.off())

# Buka pohon lengkap secara otomatis
shell.exec(normalizePath("pohon_dropout.pdf"))
# shell.exec(normalizePath("pohon_dropout.png"))         # versi PNG
# shell.exec(normalizePath("pohon_dropout_kecil.png"))   # versi ringkas

# ---- Aturan keputusan (teks, pohon lengkap) ----
print(rpart.rules(model, cover = TRUE, extra = 104))

# ---- Atribut terpenting ----
print(round(model$variable.importance, 1))

# ---- Evaluasi data uji (model lengkap) ----
prediksi <- predict(model, test, type = "class")
cm <- table(Prediksi = factor(prediksi, levels = lv),
            Aktual   = factor(test$Dropout, levels = lv))
print(cm)

TP <- cm["Dropout", "Dropout"]
FP <- cm["Dropout", "Tidak"]
FN <- cm["Tidak",   "Dropout"]
TN <- cm["Tidak",   "Tidak"]

acc       <- (TP + TN) / sum(cm)
precision <- TP / (TP + FP)
recall    <- TP / (TP + FN)
f1        <- 2 * precision * recall / (precision + recall)

cat(sprintf("\nAccuracy : %.4f\nPrecision: %.4f\nRecall   : %.4f\nF1-score : %.4f\n",
            acc, precision, recall, f1))