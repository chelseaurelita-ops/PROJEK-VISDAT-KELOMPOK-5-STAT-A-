# Memanggil package
library(sf)
library(ggplot2)
library(dplyr)
library(readxl)
library(viridis)
library(tidyr)

# Membaca data
data <- read_excel("D:/matkeu/dataset_kell5.xlsx")

# Membaca file GeoJSON
peta <- st_read("D:/matkeu/38 Provinsi Indonesia - Provinsi.json")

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

# Membuat peta PDRB per kapita 2025
ggplot(data_peta) +
  geom_sf(aes(fill = pdrbhk25_ribu),
          color = "white",
          linewidth = 0.2) +
  scale_fill_viridis(
    option = "plasma",
    name = "PDRB per Kapita\n(Ribu Rupiah)"
  ) +
  labs(
    title = "Persebaran PDRB per Kapita ADHK 2010",
    subtitle = "Menurut Provinsi di Indonesia Tahun 2025",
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

# Grouped bar chart — Perbandingan TPT Februari 2024–2026
# Mengambil variabel TPT Februari 2024–2026
data_tpt <- data %>%
  select(
    provinsi,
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
    tahun = recode(
      tahun,
      "tpt_feb24" = "Februari 2024",
      "tpt_feb25" = "Februari 2025",
      "tpt_feb26" = "Februari 2026"
    )
  )

# Mengurutkan provinsi berdasarkan TPT Februari 2026
urutan_provinsi <- data %>%
  arrange(tpt_feb26) %>%
  pull(provinsi)

data_tpt$provinsi <- factor(
  data_tpt$provinsi,
  levels = urutan_provinsi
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
  coord_flip() +
  scale_fill_manual(
    values = c(
      "Februari 2024" = "#0000EE",
      "Februari 2025" = "#FFD700",
      "Februari 2026" = "#EE2C2C"
    )
  ) +
  labs(
    title = "Perbandingan Tingkat Pengangguran Terbuka",
    subtitle = "Menurut Provinsi di Indonesia, Februari 2024–2026",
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
    plot.subtitle = element_text(size = 11),
    axis.text.y = element_text(size = 7),
    legend.position = "bottom",
    panel.grid.major.y = element_blank()
  )

# Menampilkan grafik
grafik_tpt
