# 0. MEMANGGIL PACKAGE YANG DIBUTUHKAN
library(readxl)
library(dplyr)
library(tidyr)
library(ez)
library(car)
library(lmtest)
library(sf)
library(ggplot2)
library(viridis)

# A. EXPLORATORY DATA ANALYSIS (EDA)
# Membaca data
data <- read_excel("C:\\Users\\Hype AMD\\Downloads\\dataset_kell5 (1).xlsx", sheet = "prov")

# Pemeriksaan data
# Jumlah observasi dan variabel
print(dim(data))

# Jumlah missing value
print(sum(is.na(data)))

# Missing value setiap variabel
print(colSums(is.na(data)))

# Jumlah data duplikat
print(sum(duplicated(data)))

# Jumlah provinsi
print(length(unique(data$provinsi)))

# Memilih variabel penelitian
data_analisis <- data %>%
  select(
    tpt_feb24,
    tpt_feb25,
    tpt_feb26,
    tpt_ags24,
    tpt_ags25,
    tpt_ags26,
    tpak_ags25,
    pdrbhk25_ribu,
    apm_sma25,
    giniratio25_s2
  )
summary(data_analisis)

# B. REPEATED MEASURES ANOVA
# Import dataset
data <- read_excel("C:\\Users\\Hype AMD\\Downloads\\dataset_kell5 (1).xlsx")

# Melihat nama variabel
names(data)

# Melihat struktur data
str(data)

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

# C. REGRESI LINEAR BERGANDA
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

# D. VISUALISASI DATA (PETA & GROUPED BAR CHART)
# Membaca data
data <- read_excel("C:\\Users\\Hype AMD\\Downloads\\dataset_kell5 (1).xlsx")

# Membaca file GeoJSON
peta <- st_read("C:\\Users\\Hype AMD\\Downloads\\38 Provinsi Indonesia - Provinsi.json")

# Mengecek nama provinsi dalam file peta
unique(peta$PROVINSI)

# Menyesuaikan nama provinsi
data <- data %>%
  mutate(
    provinsi = case_when(
      provinsi == "DI Yogyakarta" ~ "Daerah Istimewa Yogyakarta",
      TRUE ~ provinsi
    )
  )

# Menggabungkan data
data_peta <- peta %>%
  left_join(data, by = c("PROVINSI" = "provinsi"))

# Visualisasi 1: Peta PDRB per kapita 2025
ggplot(data_peta) +
  geom_sf(aes(fill = pdrbhk25_ribu),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis(
    option = "plasma",
    name = "PDRB per Kapita\n(Ribu Rupiah)"
  ) +
  labs(
    title = "Persebaran PDRB per Kapita ADHK Tahun 2025 Menurut Provinsi di Indonesia",
    caption = "Sumber: Badan Pusat Statistik (BPS)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    axis.text = element_blank(),
    axis.title = element_blank(),
    panel.grid = element_blank()
  )

# Visualisasi 2: Grouped bar chart TPT Februari 2024-2026
# (5 provinsi dengan TPT tertinggi dan 5 provinsi dengan TPT terendah pada Februari 2026)

# Memilih 5 teratas dan 5 terendah berdasarkan TPT Februari 2026
lima_tertinggi <- data %>% slice_max(tpt_feb26, n = 5, with_ties = FALSE) %>%
  mutate(kelompok = "5 Provinsi dengan TPT Tertinggi")
lima_terendah  <- data %>% slice_min(tpt_feb26, n = 5, with_ties = FALSE) %>%
  mutate(kelompok = "5 Provinsi dengan TPT Terendah")

provinsi_terpilih <- bind_rows(lima_tertinggi, lima_terendah) %>%
  arrange(tpt_feb26)

# Mengambil variabel TPT Februari 2024-2026 untuk provinsi terpilih
data_tpt <- provinsi_terpilih %>%
  select(
    provinsi,
    kelompok,
    tpt_feb24,
    tpt_feb25,
    tpt_feb26
  ) %>%
  pivot_longer(
    cols = starts_with("tpt_feb"),
    names_to = "tahun",
    values_to = "TPT"
  ) %>%
  mutate(
    tahun = dplyr::recode(
      tahun,
      "tpt_feb24" = "Februari 2024",
      "tpt_feb25" = "Februari 2025",
      "tpt_feb26" = "Februari 2026"
    ),
    provinsi = factor(provinsi, levels = provinsi_terpilih$provinsi),
    kelompok = factor(kelompok, levels = c("5 Provinsi dengan TPT Tertinggi",
                                           "5 Provinsi dengan TPT Terendah"))
  )

# Membuat grouped bar chart
grafik_tpt <- ggplot(
  data_tpt,
  aes(x = provinsi, y = TPT, fill = tahun)
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  geom_text(
    aes(label = format(round(TPT, 2), nsmall = 2, decimal.mark = ",")),
    position = position_dodge(width = 0.8),
    hjust = -0.15,
    size = 2.6
  ) +
  coord_flip() +
  facet_wrap(~ kelompok, ncol = 1, scales = "free_y") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  scale_fill_manual(
    values = c(
      "Februari 2024" = "#0000EE",
      "Februari 2025" = "#FFD700",
      "Februari 2026" = "#EE2C2C"
    )
  ) +
  labs(
    title = "Perbandingan Tingkat Pengangguran Terbuka",
    subtitle = "Pengurutan berdasarkan TPT Februari 2026, periode Februari 2024–2026",
    x = "Provinsi",
    y = "Tingkat Pengangguran Terbuka (%)",
    fill = "Periode",
    caption = "Sumber: Badan Pusat Statistik (BPS)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold", hjust = 0, size = 11)
  )

# Menampilkan grafik
grafik_tpt

# E. SCATTERPLOT PDRB PER KAPITA 2025 DAN TPAK AGUSTUS 2025
# Membaca data
data <- read_excel("C:\\Users\\Hype AMD\\Downloads\\dataset_kell5 (1).xlsx")

# Mengambil data lengkap untuk scatterplot
data_scatter <- data[
  complete.cases(
    data[, c("pdrbhk25_ribu", "tpak_ags25")]
  ),
]

# Membuat scatterplot
grafik_scatter <- ggplot(
  data_scatter,
  aes(
    x = pdrbhk25_ribu,
    y = tpak_ags25
  )
) +
  geom_point(
    color = "#800000",
    size = 3,
    alpha = 0.85
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#c32148",
    fill = "#F2E6E6",
    linewidth = 1
  ) +
  labs(
    title = "Hubungan PDRB per Kapita dan TPAK",
    subtitle = "Antarprovinsi di Indonesia Tahun 2025",
    x = "PDRB per Kapita ADHK 2010 (Ribu Rupiah)",
    y = "TPAK Agustus 2025 (%)",
    caption = "Sumber: Badan Pusat Statistik (BPS)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 14
    ),
    plot.subtitle = element_text(size = 11)
  )

# Menampilkan scatterplot
grafik_scatter

