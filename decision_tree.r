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

# ---- Model lengkap (maxdepth = 5) ----
model <- rpart(Dropout ~ ., data = train, method = "class",
               parms   = list(split = "information"),
               control = rpart.control(maxdepth = 5, minbucket = 10, cp = 0))

# ---- Model ringkas untuk slide (maxdepth = 3) ----
model_kecil <- rpart(Dropout ~ ., data = train, method = "class",
                     parms   = list(split = "information"),
                     control = rpart.control(maxdepth = 3, minbucket = 10, cp = 0))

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
FN