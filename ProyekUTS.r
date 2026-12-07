
# Kelompok DT

# setwd("d:/Proyek_Penambangan/Decision_Tree")

# ===================== Baca Data =====================
data <- read.csv("student_dropout_dataset_v3.csv",
                 sep = ";",
                 na.strings = c("", "NA", "N/A", "NaN", "null", "None"))

# ===================== Konversi Data Numerik =====================
kolom_num <- c("Age", "Family_Income", "Study_Hours_per_Day",
               "Attendance_Rate", "Assignment_Delay_Days",
               "Travel_Time_Minutes", "Stress_Index",
               "GPA", "Semester_GPA", "CGPA")

data[kolom_num] <- lapply(data[kolom_num], function(x) {
  as.numeric(gsub(",", ".", as.character(x)))
})

# ===================== Informasi Data =====================
print(head(data))
print(dim(data))
str(data)
summary(data)

# ==================== Pengecekan Data ====================

# --- Cek Missing Value ---
print("Cek Missing Value")
tabel_kosong <- data.frame(
  Jumlah_Kosong = colSums(is.na(data))
)
print(tabel_kosong)

# --- Cek Data Duplikat ---
print("Cek Data Duplikat")
duplikat_rows <- data[duplicated(data), ]

tabel_duplikat <- data.frame(
  Jumlah_Duplikat = nrow(duplikat_rows)
)
print(tabel_duplikat)

# --- Cek Outlier ---
print("Cek Outlier")

hitung_outlier <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1

  batas_bawah <- q1 - 1.5 * iqr
  batas_atas <- q3 + 1.5 * iqr

  jumlah <- sum(x < batas_bawah | x > batas_atas,
                na.rm = TRUE)

  c(Batas_Bawah = batas_bawah,
    Batas_Atas = batas_atas,
    Jumlah_Outlier = jumlah)
}

tabel_outlier <- data.frame(
  Kolom = kolom_num,
  t(sapply(data[kolom_num], hitung_outlier)),
  row.names = NULL
)

print(tabel_outlier)

# --- Boxplot Outlier ---
graphics.off()

png("boxplot_outlier.png", width = 1400, height = 700)

par(mfrow = c(2, 5))

for (k in kolom_num) {
  boxplot(data[[k]], main = k)
}

par(mfrow = c(1, 1))
dev.off()

# ===================== Preprocessing =====================

# --- Tentukan Kolom Kategorik ---
kolom_kat <- setdiff(names(data), kolom_num)

print(paste("Kolom kategorik:",
            paste(kolom_kat, collapse = ", ")))

# --- Mengisi Missing Value Numerik dengan Median ---
for (k in kolom_num) {
  nilai_median <- median(data[[k]], na.rm = TRUE)

  if (is.finite(nilai_median)) {
    data[[k]][is.na(data[[k]])] <- nilai_median
  }
}

print("Missing Value Numerik telah diisi")
print(colSums(is.na(data)))

# --- Mengisi Missing Value Kategorik dengan Modus ---
hitung_modus <- function(x) {
  x <- x[!is.na(x)]

  if (length(x) == 0) {
    return(NA)
  }

  ux <- unique(x)

  ux[which.max(tabulate(match(x, ux)))]
}

for (k in kolom_kat) {
  nilai_modus <- hitung_modus(data[[k]])

  if (length(nilai_modus) > 0 && !is.na(nilai_modus)) {
    data[[k]][is.na(data[[k]])] <- nilai_modus
  } else {
    data[[k]][is.na(data[[k]])] <- "Unknown"
  }
}

# --- Pemeriksaan Missing Value Setelah Preprocessing ---
print("Missing Value Setelah Preprocessing")
print(colSums(is.na(data)))

print(head(data))

# ===================== Simpan Data Bersih =====================
write.csv(data,
          "student_dropout_dataset_clean.csv",
          row.names = FALSE)

print("Data bersih berhasil disimpan")
