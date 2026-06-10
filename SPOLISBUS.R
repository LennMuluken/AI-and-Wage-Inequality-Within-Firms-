## ----setup, include=FALSE---------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "haven", "data.table")


## ---------------------------------------------------------
#Read data 
ICT_Final <- readRDS("H:/Lenn_Thesis/Code/ICT_Final.RDS")


## ---------------------------------------------------------
#Read data 
bus2025 <- fread("G:/Spolis/SPOLISBUS/SPOLISBUS2025V4.csv", select = c("RINPERSOON", "SBASISLOON", "SBASISUREN", "SSECT", "SBEID", "SBIJZONDEREBELONING", "SCAO_crypt", "CdCaoInl_crypt"))

bus2024 <- fread("G:/Spolis/SPOLISBUS/SPOLISBUS2024V5.csv", select = c("RINPERSOON", "SBASISLOON", "SBASISUREN", "SSECT", "SBEID", "SBIJZONDEREBELONING", "SCAO_crypt", "CdCaoInl_crypt"))

bus2023 <- fread("G:/Spolis/SPOLISBUS/SPOLISBUS2023V6.csv", select = c("RINPERSOON", "SBASISLOON", "SBASISUREN", "SSECT", "SBEID", "SBIJZONDEREBELONING", "SCAO_crypt", "CdCaoInl_crypt"))

bus2022 <- fread("G:/Spolis/SPOLISBUS/SPOLISBUS2022V6.csv", select = c("RINPERSOON", "SBASISLOON", "SBASISUREN", "SSECT", "SBEID", "SBIJZONDEREBELONING", "SCAO_crypt", "CdCaoInl_crypt"))

bus2021 <- fread("G:/Spolis/SPOLISBUS/SPOLISBUS2021V6.csv", select = c("RINPERSOON", "SBASISLOON", "SBASISUREN", "SSECT", "SBEID", "SBIJZONDEREBELONING", "SCAO_crypt", "CdCaoInl_crypt"))


## ---------------------------------------------------------
#Retain observations that can be linked to firms included in the ICT survey
ICT_Final$be_id <- as.character(ICT_Final$be_id)

bus2025_1 <- bus2025 %>% 
  semi_join(ICT_Final %>% distinct(be_id), by = c("SBEID" = "be_id"))

bus2024_1 <- bus2024 %>% 
  semi_join(ICT_Final %>% distinct(be_id), by = c("SBEID" = "be_id"))

bus2023_1 <- bus2023 %>% 
  semi_join(ICT_Final %>% distinct(be_id), by = c("SBEID" = "be_id"))

bus2022_1 <- bus2022 %>% 
  semi_join(ICT_Final %>% distinct(be_id), by = c("SBEID" = "be_id"))

bus2021_1 <- bus2021 %>% 
  semi_join(ICT_Final %>% distinct(be_id), by = c("SBEID" = "be_id"))


## ---------------------------------------------------------
#Export data 
saveRDS(bus2025_1, file = "H:/Lenn_Thesis/Code/bus2025.RDS")
saveRDS(bus2024_1, file = "H:/Lenn_Thesis/Code/bus2024.RDS")
saveRDS(bus2023_1, file = "H:/Lenn_Thesis/Code/bus2023.RDS")
saveRDS(bus2022_1, file = "H:/Lenn_Thesis/Code/bus2022.RDS")
saveRDS(bus2021_1, file = "H:/Lenn_Thesis/Code/bus2021.RDS")

