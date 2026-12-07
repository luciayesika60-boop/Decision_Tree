<<<<<<< HEAD
setwd("d:/Proyek_Penambangan/Decision_Tree")
data <- read.csv("student_dropout_dataset_v3.csv")
=======
#Kelompok DT

# setwd("d:/Proyek_Penambangan/Decision_Tree")
data <- read.csv("student_dropout_dataset_v3.csv", sep = ";")
>>>>>>> c1bae3c3847ecab4c915428511c0c9373d50bf31
print(head(data))
#print(data)

print(dim(data))          # dimensi data
print(str(data))          # struktur data
print(summary(data))      # ringkasan data

# --- Cek Missing Value ---
print("Cek Missing Value")
tabel_kosong <- data.frame(Jumlah_Kosong = colSums(is.na(data)))
print(tabel_kosong)

print("Cek Data Duplikat")
duplikat_rows <- data[duplicated(data), ] 
tabel_duplikat <- data.frame(Jumlah_Duplikat = nrow(duplikat_rows))
print(tabel_duplikat)

# --- Cek Outlier ---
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

tabel_outlier <- data.frame(
  Kolom = kolom_num,
  t(sapply(data[kolom_num], hitung_outlier)),
  row.names = NULL
)
print(tabel_outlier)

# boxplot untuk melihat visual (disimpan ke file)
graphics.off()
png("boxplot_outlier.png", width = 1400, height = 700)
par(mfrow = c(2, 5))
for (k in kolom_num) boxplot(data[[k]], main = k)
par(mfrow = c(1, 1))
dev.off()

# ================= Preprocessing =================
# --- Tentukan kolom numerik & kategorik ---
kolom_kat <- setdiff(names(data), kolom_num)
print(paste("Kolom kategorik:", paste(kolom_kat, collapse = ", ")))

# --- Mengisi Missing Value untuk kolom NUMERIK dengan median ---
for (k in kolom_num) {
  nilai_median <- median(data[[k]], na.rm = TRUE)
  data[[k]][is.na(data[[k]])] <- nilai_median
}

# # --- Mengisi Missing Value untuk kolom KATEGORIK dengan modus ---
# # fungsi modus (karena R tidak punya mode() bawaan seperti Python)
# hitung_modus <- function(x) {
#   x <- x[!is.na(x)]
#   if (length(x) == 0) return(NA)
#   uniq <- unique(x)
#   uniq[which.max(tabulate(match(x, uniq)))]
# }

for (k in kolom_kat) {
  nilai_modus <- hitung_modus(data[[k]])
  if (!is.na(nilai_modus)) {
    data[[k]][is.na(data[[k]])] <- nilai_modus
  } else {
    # jika seluruh kolom NA, isi dengan "Unknown"
    data[[k]][is.na(data[[k]])] <- "Unknown"
  }
}

print("Missing Value telah diisi")
print(colSums(is.na(data)))
print(data)

# --- Simpan ke CSV baru ---
write.csv(data, "student_dropout_dataset_clean.csv", row.names = FALSE)
print("Data bersih disimpan ke student_dropout_dataset_clean.csv")