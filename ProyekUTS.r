data <- read.csv("student_dropout_dataset_v3.csv", sep = ";")

# 1. EDA  (Eksplorasi Data)
# 1.a Gambaran umum data ---
print(head(data))
print(dim(data))          # dimensi data
print(str(data))          # struktur data (Attendance_Rate terbaca chr -> ada masalah)
print(summary(data))      # ringkasan data

# 1.b Cek missing value ---
print("Cek Missing Value")
tabel_kosong <- data.frame(Jumlah_Kosong = colSums(is.na(data)))
print(tabel_kosong)

# 1.c Cek data duplikat ---
print("Cek Data Duplikat")
duplikat_rows <- data[duplicated(data), ]
tabel_duplikat <- data.frame(Jumlah_Duplikat = nrow(duplikat_rows))
print(tabel_duplikat)

# 1.d Perbaiki kolom Attendance_Rate --Preprocessing data---
fix_att <- function(x) {
  x <- as.character(x)data <- read.csv("student_dropout_dataset_v3.csv", sep = ";")

# 1. EDA  (Eksplorasi Data)
# 1.a Gambaran umum data ---
print(head(data))
print(dim(data))          # dimensi data
print(str(data))          # struktur data (Attendance_Rate terbaca chr -> ada masalah)
print(summary(data))      # ringkasan data

# 1.b Cek missing value ---
print("Cek Missing Value")
tabel_kosong <- data.frame(Jumlah_Kosong = colSums(is.na(data)))
print(tabel_kosong)

# 1.c Cek data duplikat ---
print("Cek Data Duplikat")
duplikat_rows <- data[duplicated(data), ]
tabel_duplikat <- data.frame(Jumlah_Duplikat = nrow(duplikat_rows))
print(tabel_duplikat)

# Preprocessing data 1 : Perbaiki kolom Attendance_Rate 
fix_att <- function(x) {
  x <- as.character(x)
  perlu_perbaikan <- grepl("\\..*\\.", x)          # nilai dengan lebih dari 1 titik
  hasil <- suppressWarnings(as.numeric(x))         # nilai normal langsung jadi numerik
  hasil[perlu_perbaikan] <- round(
    as.numeric(gsub("\\.", "", x[perlu_perbaikan])) / 1e15, 1
  )
  hasil
}
data$Attendance_Rate <- fix_att(data$Attendance_Rate)

print(str(data))         


# 1.e Cek outlier ---
print("Cek Outlier")

kolom_num <- c("Age", "Family_Income", "Study_Hours_per_Day", "Attendance_Rate",
               "Assignment_Delay_Days", "Travel_Time_Minutes", "Stress_Index",
               "GPA", "Semester_GPA", "CGPA")

hitung_outlier <- function(x) {
  q1  <- quantile(x, 0.25, na.rm = TRUE)
  q3  <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  batas_bawah <- q1 - 1.5 * iqr
  batas_atas  <- q3 + 1.5 * iqr
  jumlah <- sum(x < batas_bawah | x > batas_atas, na.rm = TRUE)
  c(Batas_Bawah = batas_bawah, Batas_Atas = batas_atas, Jumlah_Outlier = jumlah)
}

# 1.f Tabel outlier ---
tabel_outlier <- data.frame(
  Kolom = kolom_num,
  t(sapply(data[kolom_num], hitung_outlier)),
  row.names = NULL
)
print(tabel_outlier)

# 1.g Boxplot 
graphics.off()
png("boxplot_outlier.png", width = 1400, height = 700)
par(mfrow = c(2, 5))
for (k in kolom_num) boxplot(data[[k]], main = k)
par(mfrow = c(1, 1))
dev.off()

# Preprocessing Data 2 untuk mengisi missing value dan menyimpan data bersih
# 2.a Tentukan kolom numerik & kategorik ---
kolom_kat <- setdiff(names(data), kolom_num)
print(paste("Kolom kategorik:", paste(kolom_kat, collapse = ", ")))

# 2.b Isi missing value kolom numerik dengan median ---
for (k in kolom_num) {
  nilai_median <- median(data[[k]], na.rm = TRUE)
  data[[k]][is.na(data[[k]])] <- nilai_median
}

print("Missing Value telah diisi")
print(colSums(is.na(data)))
print(data)

# 2.c Simpan data bersih ---
write.csv(data, "student_dropout_dataset_clean.csv", row.names = FALSE)
print("Data bersih disimpan ke student_dropout_dataset_clean.csv")
  perlu_perbaikan <- grepl("\\..*\\.", x)          # nilai dengan lebih dari 1 titik
  hasil <- suppressWarnings(as.numeric(x))         # nilai normal langsung jadi numerik
  hasil[perlu_perbaikan] <- round(
    as.numeric(gsub("\\.", "", x[perlu_perbaikan])) / 1e15, 1
  )
  hasil
}
data$Attendance_Rate <- fix_att(data$Attendance_Rate)

print(str(data))         


# 1.d Cek outlier ---
print("Cek Outlier")

kolom_num <- c("Age", "Family_Income", "Study_Hours_per_Day", "Attendance_Rate",
               "Assignment_Delay_Days", "Travel_Time_Minutes", "Stress_Index",
               "GPA", "Semester_GPA", "CGPA")

hitung_outlier <- function(x) {
  q1  <- quantile(x, 0.25, na.rm = TRUE)
  q3  <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  batas_bawah <- q1 - 1.5 * iqr
  batas_atas  <- q3 + 1.5 * iqr
  jumlah <- sum(x < batas_bawah | x > batas_atas, na.rm = TRUE)
  c(Batas_Bawah = batas_bawah, Batas_Atas = batas_atas, Jumlah_Outlier = jumlah)
}

# 1.e Tabel outlier ---
tabel_outlier <- data.frame(
  Kolom = kolom_num,
  t(sapply(data[kolom_num], hitung_outlier)),
  row.names = NULL
)
print(tabel_outlier)

# 1.f Boxplot 
graphics.off()
png("boxplot_outlier.png", width = 1400, height = 700)
par(mfrow = c(2, 5))
for (k in kolom_num) boxplot(data[[k]], main = k)
par(mfrow = c(1, 1))
dev.off()

# 2. Preprocessing Data
# 2.a Tentukan kolom numerik & kategorik ---
kolom_kat <- setdiff(names(data), kolom_num)
print(paste("Kolom kategorik:", paste(kolom_kat, collapse = ", ")))

# 2.b Isi missing value kolom numerik dengan median ---
for (k in kolom_num) {
  nilai_median <- median(data[[k]], na.rm = TRUE)
  data[[k]][is.na(data[[k]])] <- nilai_median
}

print("Missing Value telah diisi")
print(colSums(is.na(data)))
print(data)

# 2.c Simpan data bersih ---
write.csv(data, "student_dropout_dataset_clean.csv", row.names = FALSE)
print("Data bersih disimpan ke student_dropout_dataset_clean.csv")