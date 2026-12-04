# Memanggil package
library(readxl)
library(dplyr)
library(tidyr)
library(ez)
library(car)
library(lmtest)

# Import dataset
data <- read_excel("DATA VISDAT.xlsx")

# Melihat nama variabel
names(data)

# Melihat struktur data
str(data)

# REPEATED MEASURES ANOVA
# Memilih variabel
data_rm <- data %>%
  select(provinsi, tpt_ags24, tpt_ags25, tpt_ags26) %>%
  drop_na()

# Mengubah data menjadi format long
data_long <- data_rm %>%
  pivot_longer(
    cols = c(tpt_ags24, tpt_ags25, tpt_ags26),
    names_to = "tahun",
    values_to = "TPT"
  )

# Mengubah tahun menjadi faktor
data_long$tahun <- factor(
  data_long$tahun,
  levels = c("tpt_ags24", "tpt_ags25", "tpt_ags26"),
  labels = c("2024", "2025", "2026")
)

# Mengubah provinsi menjadi faktor
data_long$provinsi <- factor(data_long$provinsi)

# Mengubah kembali ke format wide untuk menghitung selisih
data_normalitas <- data_rm

# Menghitung selisih TPT antar tahun
selisih_24_25 <- data_normalitas$tpt_ags24 -
  data_normalitas$tpt_ags25

selisih_24_26 <- data_normalitas$tpt_ags24 -
  data_normalitas$tpt_ags26

selisih_25_26 <- data_normalitas$tpt_ags25 -
  data_normalitas$tpt_ags26

# Uji Shapiro-Wilk
shapiro.test(selisih_24_25)
shapiro.test(selisih_24_26)
shapiro.test(selisih_25_26)

# Uji Repeated Measures ANOVA
hasil_anova <- ezANOVA(
  data = data_long,
  dv = .(TPT),
  wid = .(provinsi),
  within = .(tahun),
  detailed = TRUE,
  type = 3
)

# Menampilkan hasil ANOVA
print(hasil_anova)

# REGRESI LINEAR BERGANDA

# Memilih variabel penelitian
data_rlb <- data %>%
  select(
    tpt_ags25,
    tpak_ags25,
    pdrbhk25_ribu,
    apm_sma25,
    giniratio25_s2
  ) %>%
  drop_na()

# Membentuk model regresi linear berganda
model_log <- lm(
  tpt_ags25 ~ tpak_ags25 +
    log(pdrbhk25_ribu) +
    apm_sma25 +
    giniratio25_s2,
  data = data_rlb
)

# Melihat hasil model regresi
summary(model_log)

# Mengambil residual model
residual <- residuals(model_log)

# Uji Shapiro-Wilk
shapiro.test(residual)

# Q-Q Plot
qqnorm(residual)
qqline(residual, col = "red")

# Menghitung VIF
vif(model_log)

# Uji Breusch-Pagan
bptest(model_log)

# Plot diagnostik model regresi
par(mfrow = c(2, 2))
plot(model_log)
par(mfrow = c(1, 1))

# Uji simultan
summary(model_log)

# Mengambil R-squared
summary(model_log)$r.squared

# Mengambil Adjusted R-squared
summary(model_log)$adj.r.squared
