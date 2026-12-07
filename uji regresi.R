# =====================================================================
# Analisis Regresi Linier: Biaya Asuransi Kesehatan (Medical Cost)
# Dataset: insurance.csv (1.338 baris, 7 variabel)
# =====================================================================

# ---------------------------------------------------------------------
# 0. Paket yang dibutuhkan
#    (install cukup sekali; hapus tanda # di dua baris pertama jika belum terpasang)
# ---------------------------------------------------------------------
# install.packages(c("car", "lmtest", "sandwich"))
library(car)       # vif()
library(lmtest)    # bptest(), dwtest(), coeftest()
library(sandwich)  # vcovHC() untuk robust standard error

# ---------------------------------------------------------------------
# 1. Impor dan cek data
# ---------------------------------------------------------------------
data <- read.csv(file.choose())   # pilih file insurance.csv

head(data)                        # 6 baris pertama
str(data)                         # struktur data
colSums(is.na(data))              # jumlah missing value per kolom

# ---------------------------------------------------------------------
# 2. Pembersihan data
# ---------------------------------------------------------------------
data <- unique(data)              # hapus baris duplikat (1338 -> 1337)

data$sex    <- factor(data$sex)       # ubah teks menjadi kategori
data$smoker <- factor(data$smoker)
data$region <- factor(data$region)

nrow(data)
summary(data)                     # statistik deskriptif

# ---------------------------------------------------------------------
# 3. Visualisasi data (disimpan sebagai file PNG)
# ---------------------------------------------------------------------
png("1_histogram_charges.png", width = 1600, height = 1200, res = 200)
hist(data$charges, main = "Distribusi Biaya Asuransi", xlab = "Charges")
dev.off()

png("2_boxplot_smoker.png", width = 1600, height = 1200, res = 200)
boxplot(charges ~ smoker, data = data,
        main = "Charges berdasarkan Status Perokok")
dev.off()

png("4_bmi_vs_charges.png", width = 1800, height = 1200, res = 200)
plot(data$bmi, data$charges, pch = 16,
     col = ifelse(data$smoker == "yes", "red", "blue"),
     xlab = "BMI", ylab = "Charges",
     main = "BMI vs Charges berdasarkan Status Perokok")
legend("topleft", legend = c("Perokok", "Bukan perokok"),
       col = c("red", "blue"), pch = 16)
dev.off()

# ---------------------------------------------------------------------
# 4. Model 1: regresi linier biasa
# ---------------------------------------------------------------------
model <- lm(charges ~ age + sex + bmi + children + smoker + region,
            data = data)
summary(model)

# Uji asumsi model 1
par(mfrow = c(2, 2)); plot(model); par(mfrow = c(1, 1))
vif(model)                        # multikolinearitas
shapiro.test(residuals(model))    # normalitas residual
bptest(model)                     # homoskedastisitas
dwtest(model)                     # autokorelasi

# ---------------------------------------------------------------------
# 5. Model 2: transformasi log pada Y
# ---------------------------------------------------------------------
model2 <- lm(log(charges) ~ age + sex + bmi + children + smoker + region,
             data = data)
summary(model2)

shapiro.test(residuals(model2))
bptest(model2)
par(mfrow = c(2, 2)); plot(model2); par(mfrow = c(1, 1))

# ---------------------------------------------------------------------
# 6. Model 3: log(charges) + interaksi BMI x perokok (model akhir)
# ---------------------------------------------------------------------
model3 <- lm(log(charges) ~ age + sex + bmi + children + smoker + region +
               smoker:bmi, data = data)
summary(model3)

# Perbandingan model (AIC lebih kecil = lebih baik).
# Model 1 tidak sebanding dengan model 2 dan 3 karena skala Y berbeda.
AIC(model, model2, model3)

# ---------------------------------------------------------------------
# 7. Uji asumsi model 3
# ---------------------------------------------------------------------
shapiro.test(residuals(model3))
bptest(model3)

png("3_diagnostik_model3.png", width = 2000, height = 2000, res = 200)
par(mfrow = c(2, 2))
plot(model3)
par(mfrow = c(1, 1))
dev.off()

# ---------------------------------------------------------------------
# 8. Robust standard error (HC3) model 3
# ---------------------------------------------------------------------
coeftest(model3, vcov = vcovHC(model3, type = "HC3"))
