# E. SCATTERPLOT PDRB PER KAPITA 2025 DAN TPAK AGUSTUS 2025
# Memanggil paket dan data
library(readxl)
library(ggplot2)
data<-read_excel("DATA VISDAT.xlsx")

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
    color = "#7896B2",
    size = 3,
    alpha = 0.85
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#304B68",
    fill = "#DCE5EF",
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
