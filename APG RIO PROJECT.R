*FULL CODE R YANG DIPAKE UNTUK OUTPUT DIATAS*
# Memuat paket yang diperlukan
install.packages (" MASS") 
install.packages ("lava")
install.packages ("stringr") 
install.packages("broom")
install.packages ("caret")
install.packages ("heplots")
install.packages ("dplyr")
install.packages ("tidyverse")

library(MASS)
library(caret)
library(heplots)
library(dplyr)
library(tidyverse)


# 1. Memuat Data (Gunakan pemisah titik koma ';')
data_anggur <- read.csv2("C:\\Users\\Rio\\Downloads\\data set wine putih.csv", header = TRUE)

# 2. Membersihkan Nama Kolom
names(data_anggur) <- make.names(names(data_anggur), unique=TRUE)
names(data_anggur) <- gsub("\\.", "_", names(data_anggur))

# 3. Mengubah Variabel Target 'quality' menjadi Faktor (Kategori)
# Ini penting untuk klasifikasi LDA/QDA
data_anggur$quality <- as.factor(data_anggur$quality)

# Menentukan formula model (quality sebagai respons, semua yang lain sebagai prediktor)
#formula_model <- quality ~ .
data_anggur <- data_anggur %>%
  mutate(across(1:11, as.numeric))

### SKENARIO 1: Pembagian 60% Training : 40% Testing ###

set.seed(123)
# Membuat indeks untuk data latih (60%) secara strata (mempertahankan proporsi quality)
index_train_60 <- createDataPartition(data_anggur$quality, p = 0.60, list = FALSE)
train_data_60 <- data_anggur[index_train_60, ]
test_data_60 <- data_anggur[-index_train_60, ]

cat("----------------------------------------------------------------------\n")
cat("## Hasil Analisis untuk Pembagian Data 60:40 \n", "\nUkuran Data Training:", nrow(train_data_60), "observasi\n", "\nUkuran Data Testing:", nrow(test_data_60), "observasi\n")
cat("----------------------------------------------------------------------\n")

# Cek kolom yang seharusnya numeric
num_vars <- setdiff(names(train_data_60), "quality")

# Buat formula model
formula_model <- as.formula(paste("quality ~", paste(num_vars, collapse = " + ")))

uji <- boxM(train_data_60[,1:11], train_data_60$quality)
uji

qda.white.64 <- qda(quality~., train_data_60)
qda.test.64 <- predict(qda.white.64, test_data_60)
actual_classes_64 <- test_data_60$quality
confusion_matrix_64 <- confusionMatrix(data=qda.test.64$class, test_data_60$quality)

cat("\n### Model QDA (60:40) ###\n")
print(confusion_matrix_64)

### SKENARIO 2: Pembagian 70% Training : 30% Testing ###
set.seed(325)
# Membuat indeks untuk data latih (70%) secara strata (mempertahankan proporsi quality)
index_train_70 <- createDataPartition(data_anggur$quality, p = 0.70, list = FALSE)
train_data_70 <- data_anggur[index_train_70, ]
test_data_70 <- data_anggur[-index_train_70, ]

cat("----------------------------------------------------------------------\n")
cat("## Hasil Analisis untuk Pembagian Data 70:30 \n", "\nUkuran Data Training:", nrow(train_data_70), "observasi\n", "\nUkuran Data Testing:", nrow(test_data_70), "observasi\n")
cat("----------------------------------------------------------------------\n")

# Cek kolom yang seharusnya numeric
num_vars <- setdiff(names(train_data_70), "quality")

# Buat formula model
formula_model <- as.formula(paste("quality ~", paste(num_vars, collapse = " + ")))

uji_73 <- boxM(train_data_70[,1:11], train_data_70$quality)
uji_73

qda.white.73 <- qda(quality~., train_data_70)
qda.test.73 <- predict(qda.white.73, test_data_70)
actual_classes_73 <- test_data_70$quality
confusion_matrix_73 <- confusionMatrix(data=qda.test.73$class, test_data_70$quality)

cat("\n### Model QDA (70:30) ###\n")
print(confusion_matrix_73)