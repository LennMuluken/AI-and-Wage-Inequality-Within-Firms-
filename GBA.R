## ----setup, include=FALSE---------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "haven", "data.table")


## ---------------------------------------------------------
#Load data
gba <- fread("G:/Bevolking/GBAPERSOONTAB/2023/GBAPERSOON2023TABV1.csv", select = c("RINPERSOON", "GBAGESLACHT", "GBAGEBOORTEJAAR"))


## ---------------------------------------------------------
#Create age variable
gba2021 <- gba %>% 
  mutate(age = (2023 - 2) - GBAGEBOORTEJAAR) %>% 
  select(-GBAGEBOORTEJAAR)

gba2022 <- gba %>% 
  mutate(age = (2023 - 1) - GBAGEBOORTEJAAR) %>% 
  select(-GBAGEBOORTEJAAR)

gba2023 <- gba %>% 
  mutate(age = 2023 - GBAGEBOORTEJAAR) %>% 
  select(-GBAGEBOORTEJAAR)

gba2024 <- gba %>% 
  mutate(age = (2023 + 1) - GBAGEBOORTEJAAR) %>% 
  select(-GBAGEBOORTEJAAR)

gba2025 <- gba %>% 
  mutate(age = (2023 + 2) - GBAGEBOORTEJAAR) %>% 
  select(-GBAGEBOORTEJAAR)


## ---------------------------------------------------------
#Export data 
saveRDS(gba2021, file = "H:/Lenn_Thesis/Code/gba2021.RDS")
saveRDS(gba2022, file = "H:/Lenn_Thesis/Code/gba2022.RDS")
saveRDS(gba2023, file = "H:/Lenn_Thesis/Code/gba2023.RDS")
saveRDS(gba2024, file = "H:/Lenn_Thesis/Code/gba2024.RDS")
saveRDS(gba2025, file = "H:/Lenn_Thesis/Code/gba2025.RDS")

