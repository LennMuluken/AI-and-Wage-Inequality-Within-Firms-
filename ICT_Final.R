## ----setup, include=FALSE---------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "tidyr", "purrr", "haven")


## ---------------------------------------------------------
#Load data sets 
ict2021 <- read_sav("H:/Lenn_Thesis/Data/ICT/ICTBEDRIJVEN2021V1.sav")
ict2022 <- read_sav("H:/Lenn_Thesis/Data/ICT/ICTBEDRIJVEN2022V2.sav")
ict2023 <- read_sav("H:/Lenn_Thesis/Data/ICT/ICTBEDRIJVEN2023V2.sav")
ict2024 <- read_sav("H:/Lenn_Thesis/Data/ICT/ICTBEDRIJVEN2024V1.sav")
ict2025 <- read_sav("H:/Lenn_Thesis/Data/ICT/ICTBEDRIJVEN2025V1.sav")


## ---------------------------------------------------------
#Rename a column 
names(ict2023)[1] <- "be_id"


## ---------------------------------------------------------
#Select variables and create a year variable 
ict2021_new <- ict2021 %>% 
  select(be_id, sbi_digit1, sbi_digit2, ai_gebruikt, ai_text_mining, ai_spraak_herkenning, ai_natural_language_generation, ai_afbeelding_herkenning, ai_machine_learning, ai_robots_procesautomatisering, ai_robots_autonome_voertuigen, ai_marketing_verkoop, ai_productieproces, ai_administratieve_processen, ai_bestuur_bedrijf, ai_logistiek, ai_ict_beveiliging, ai_hrm) %>% 
  mutate(year = 2021)

ict2022_new <- ict2022 %>% 
  select(be_id, sbi_digit1, sbi_digit2, ai_gebruikt, ai_text_mining, ai_natural_language_generation, ai_spraak_herkenning, ai_afbeelding_herkenning, ai_machine_learning, ai_robots_procesautomatisering, ai_robots_autonome_voertuigen, ai_marketing_verkoop, ai_productieproces, ai_administratieve_processen, ai_bestuur_bedrijf, ai_logistiek, ai_ict_beveiliging, ai_hrm) %>%
  mutate(year = 2022)

ict2023_new <- ict2023 %>% 
  select(be_id, sbi_digit1, sbi_digit2, ai_gebruikt, ai_text_mining, ai_spraak_herkenning, ai_natural_language_generation, ai_afbeelding_herkenning, ai_machine_learning, ai_robots_procesautomatisering, ai_robots_autonome_voertuigen, ai_marketing_verkoop, ai_productieproces, ai_administratieve_bestuur_processen, ai_logistiek, ai_ict_beveiliging, ai_boekhouding_controle_beheer, ai_onderzoek_ontwikkeling_innovatie) %>%
  mutate(year = 2023)

ict2024_new <- ict2024 %>% 
  select(be_id, sbi_digit1, sbi_digit2, ai_gebruikt, ai_text_mining, ai_spraak_herkenning, ai_natural_language_generation, ai_afbeelding_herkenning, ai_machine_learning, ai_robots_procesautomatisering, ai_robots_autonome_voertuigen, ai_marketing_verkoop, ai_productieproces, ai_administratieve_bestuur_processen, ai_logistiek, ai_ict_beveiliging, ai_boekhouding_controle_beheer, ai_onderzoek_ontwikkeling_innovatie) %>% 
  mutate(year = 2024)

ict2025_new <- ict2025 %>% 
  select(be_id, sbi_digit1, sbi_digit2, ai_gebruikt, ai_text_mining, ai_spraak_herkenning, ai_natural_language_generation, ai_afbeelding_genereren, ai_afbeelding_herkenning, ai_machine_learning, ai_robots_procesautomatisering, ai_robots_autonome_voertuigen, ai_marketing_verkoop, ai_marketing_verkoop, ai_productieproces, ai_administratieve_bestuur_processen, ai_logistiek, ai_ict_beveiliging, ai_boekhouding_controle_beheer, ai_onderzoek_ontwikkeling_innovatie) %>% 
  mutate(year = 2025)


## ---------------------------------------------------------
#Merge the data sets 
data_sets <- list(ict2021_new, ict2022_new, ict2023_new, ict2024_new, ict2025_new)

panel_long <- bind_rows(data_sets)


## ---------------------------------------------------------
#Number of firms 
panel_long %>% 
  count(n_distinct(be_id))


## ---------------------------------------------------------
#Keep firms that are observed in all waves  
keep_ids <- panel_long %>% 
  distinct(be_id, year) %>% 
  count(be_id, name = "n_waves") %>% 
  filter(n_waves == 5) %>% 
  pull(be_id)

panel_long2 <- panel_long %>% 
  filter(be_id %in% keep_ids)


## ---------------------------------------------------------
#Number of firms 
panel_long2 %>% 
  count(n_distinct(be_id))


## ---------------------------------------------------------
#Exclude employment agencies 
panel_long2$sbi_digit2 <- as.character(panel_long2$sbi_digit2)

panel_long3 <- panel_long2 %>% 
  filter(sbi_digit2 != 78)


## ---------------------------------------------------------
#Number of firms 
panel_long3 %>% 
  count(n_distinct(be_id))


## ---------------------------------------------------------
#Turn the data set into a wide format 
panel_wide <- panel_long3 %>% 
  pivot_wider(
    id_cols = be_id,
    names_from = year, 
    values_from = -c(be_id, year),
    names_glue = "{.value}_{year}")


## ---------------------------------------------------------
#Export data set
saveRDS(panel_wide, file = "H:/Lenn_Thesis/Code/ICT_Final.RDS")

