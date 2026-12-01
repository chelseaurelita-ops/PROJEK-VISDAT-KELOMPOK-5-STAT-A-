library(dplyr)
library(readxl)
#load dataset per sheet
sheet_prov <- read_excel("D:/PROJEK VISDAT/kel5.xlsx", 
                     sheet = "prov") #sheet prov
sheet_ind <- read_excel("D:/PROJEK VISDAT/kel5.xlsx", 
                       sheet = "ind") #sheet indonesia
View(sheet_prov)
View(sheet_ind)
str(sheet_prov)
str(sheet_ind)

#ubah string ke numerik (pada sheet prov)
sheet_prov <- sheet_prov %>%
  mutate(across(
    c(jml_pd_ribu_2025, jml_pd_ribu_2024, apm_sd25, apm_smp25, apm_sma25, apm_sd24, apm_smp24, apm_sma24, giniratio25_s1, giniratio25_s2, giniratio24_s1, giniratio24_s2, uhh_lk25, uhh_pr25, uhh_lk24, uhh_pr24, tpt_feb25, tpt_ags25, tpt_feb24, tpt_ags24,
      tpak_feb25, tpak_ags25, tpak_feb24, tpak_ags24),
    as.numeric
  ))
str(sheet_prov)

#ubah string ke numerik (pada sheet ind)
sheet_ind <- sheet_ind %>%
  mutate(across(
    c(indonesia),
    as.numeric
  ))
str(sheet_ind)
