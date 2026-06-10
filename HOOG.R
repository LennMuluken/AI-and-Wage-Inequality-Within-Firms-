## ----setup, include=FALSE---------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ---------------------------------------------------------
pacman::p_load("tidyverse", "haven", "data.table")


## ---------------------------------------------------------
hoog2021 <- fread("G:/Onderwijs/HOOGSTEOPLTAB/2021/HOOGSTEOPL2021TABV2.csv")
hoog2022 <- fread("G:/Onderwijs/HOOGSTEOPLTAB/2022/HOOGSTEOPL2022TABV2.csv")
hoog2023 <- fread("G:/Onderwijs/HOOGSTEOPLTAB/2023/HOOGSTEOPL2023TABV2.csv")
hoog2024 <- fread("G:/Onderwijs/HOOGSTEOPLTAB/2024/HOOGSTEOPL2024TABV1.csv")


## ---------------------------------------------------------
#Select variables
hoog2021 <- hoog2021 %>% 
  select(RINPERSOON, GEWICHTHOOGSTEOPL, OPLNIVSOI2021AGG4HBmetNIRWO)

hoog2022 <- hoog2022 %>% 
  select(RINPERSOON, GEWICHTHOOGSTEOPL, OPLNIVSOI2021AGG4HBmetNIRWO)

hoog2023 <- hoog2023 %>% 
  select(RINPERSOON, GEWICHTHOOGSTEOPL, OPLNIVSOI2021AGG4HBmetNIRWO)

hoog2024 <- hoog2024 %>% 
  select(RINPERSOON, GEWICHTHOOGSTEOPL, OPLNIVSOI2021AGG4HBmetNIRWO)


## ---------------------------------------------------------
#Create skill variable 
hoog2021 <- hoog2021 %>% 
  mutate(skill = case_when(
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c("3110", "3111", "3112", "3113", "3210", "3211", "3212", "3213") ~ 1,
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c (
      "1110", "1111", "1112", "1210", "1211", "1212", "1213", "1220", "1221", "1222", "2110", "2111", "2112", "2120", "2121", "2130", "2131", "2132") ~ 0,
    TRUE ~ NA_integer_)) %>% 
  mutate(year = 2021)

hoog2022 <- hoog2022 %>% 
  mutate(skill = case_when(
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c("3110", "3111", "3112", "3113", "3210", "3211", "3212", "3213") ~ 1,
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c (
      "1110", "1111", "1112", "1210", "1211", "1212", "1213", "1220", "1221", "1222", "2110", "2111", "2112", "2120", "2121", "2130", "2131", "2132") ~ 0,
    TRUE ~ NA_integer_)) %>% 
  mutate(year = 2022)

hoog2023 <- hoog2023 %>% 
  mutate(skill = case_when(
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c("3110", "3111", "3112", "3113", "3210", "3211", "3212", "3213") ~ 1,
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c (
      "1110", "1111", "1112", "1210", "1211", "1212", "1213", "1220", "1221", "1222", "2110", "2111", "2112", "2120", "2121", "2130", "2131", "2132") ~ 0,
    TRUE ~ NA_integer_)) %>% 
  mutate(year = 2023)

hoog2024 <- hoog2024 %>% 
  mutate(skill = case_when(
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c("3110", "3111", "3112", "3113", "3210", "3211", "3212", "3213") ~ 1,
    OPLNIVSOI2021AGG4HBmetNIRWO %in% c (
      "1110", "1111", "1112", "1210", "1211", "1212", "1213", "1220", "1221", "1222", "2110", "2111", "2112", "2120", "2121", "2130", "2131", "2132") ~ 0,
    TRUE ~ NA_integer_)) %>% 
  mutate(year = 2024)


## ---------------------------------------------------------
#Export data 
saveRDS(hoog2021, file = "H:/Lenn_Thesis/Code/hoog2021.RDS")
saveRDS(hoog2022, file = "H:/Lenn_Thesis/Code/hoog2022.RDS")
saveRDS(hoog2023, file = "H:/Lenn_Thesis/Code/hoog2023.RDS")
saveRDS(hoog2024, file = "H:/Lenn_Thesis/Code/hoog2024.RDS")


## ---------------------------------------------------------
#Merge the data sets 
data_sets <- list(hoog2021, hoog2022, hoog2023, hoog2024)

panel_long <- bind_rows(data_sets)


## ---------------------------------------------------------
#Turn the data set into a wide format 
panel_wide <- panel_long %>% 
  pivot_wider(
    id_cols = RINPERSOON,
    names_from = year, 
    values_from = -c(RINPERSOON, year),
    names_glue = "{.value}_{year}")


## ---------------------------------------------------------
#Export data set
saveRDS(panel_wide, file = "H:/Lenn_Thesis/Code/Education.RDS")

