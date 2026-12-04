library(rpart)
library(rpart.plot)

df <- read.csv("student_dropout_dataset_clean.csv", stringsAsFactors = TRUE)

df$Student_ID <- NULL
df$Dropout <- factor(df$Dropout, levels = c(0, 1), labels = c("Tidak", "Dropout"))

# bagi data 80:20
set.seed(1)
idx   <- sample(nrow(df), floor(0.8 * nrow(df)))
train <- df[idx, ]
test  <- df[-idx, ]

# model
model <- rpart(Dropout ~ ., data = train, method = "class",
               parms   = list(split = "information"),
               control = rpart.control(maxdepth = 5, minbucket = 10, cp = 0))
rpart.plot(model, extra = 104)

# evaluasi
prediksi <- predict(model, test, type = "class")
print(table(Prediksi = prediksi, Aktual = test$Dropout))
cat("Accuracy:", mean(prediksi == test$Dropout), "\n")