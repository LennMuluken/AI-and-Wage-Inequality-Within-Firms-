## ----setup, include=FALSE---------------------------------
#Set seed 
knitr::opts_chunk$set(echo = TRUE)
set.seed(1234)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "did", "haven", "fixest", "ggplot2", "didimputation")


## ---------------------------------------------------------
#Load data
d1 <- readRDS("H:/Lenn_Thesis/Code/Firm_Final.RDS")


## ---------------------------------------------------------
#Convert data into a long format 
d2 <- d1 %>% 
  rename_with(~ .x %>% 
                str_replace("(\\d{4})$", "YEARPLACEHOLDER\\1") %>% 
                str_replace_all("_", "") %>% 
                str_replace("YEARPLACEHOLDER(\\d{4})$", "_\\1"))


d3 <- d2 %>% 
  pivot_longer(
    cols = matches("_(\\d{4})$"),
    names_to = c(".value", "year"),
    names_pattern = "^(.*)_(\\d{4})$")


## ---------------------------------------------------------
#Retain firms that haven't already adopted AI in 2021 and that don't change their adoption status after initial adoption
ai_vars <- c("ainaturallanguagegeneration", "aimachinelearning", "airobotsprocesautomatisering", "aiproductieproces")   


base_vars <- c("beid", "year", "sbidigit1", "nworkers", "fte" ,"skillcomposition", "wageinequality")


ai_datasets <- map(ai_vars, ~ d3 %>% 
                     select(all_of(c(base_vars, .x))) %>% 
                     rename(ai_var = all_of(.x)))

names(ai_datasets) <- ai_vars


filter_adopters_once <- function(df){
  df %>% 
    arrange(beid, year) %>% 
    group_by(beid) %>% 
    filter(
      sum(!is.na(ai_var)) >= 2,
      any(ai_var == 0, na.rm = TRUE)) %>% 
    mutate(
      first1 = match(1, ai_var),
      any0_after1 = { 
        if (is.na(first1[1]) || first1[1] >= n()){
          FALSE
        } else{
          any(ai_var[(first1[1] + 1):n()] == 0, na.rm = TRUE)
        }       
        }
      ) %>% 
    filter(!any0_after1) %>% 
    ungroup() %>% 
    select(-first1, -any0_after1)}


#Create a new variable "g" that indicates the adoption cohort 
add_g <- function(df){
  df %>% 
    mutate(
      beid = as.numeric(beid),
      year = as.numeric(year),
      ai_var = as.numeric(ai_var)
    ) %>% 
    arrange(beid, year) %>% 
    group_by(beid) %>% 
    mutate(
      g = if (any(ai_var == 1, na.rm = TRUE)) {
        min(year[ai_var == 1], na.rm = TRUE)
      } else {
         0
        }
      ) %>%
    ungroup()}


ai_datasets_final <- map(ai_datasets, filter_adopters_once) %>% 
  map(add_g)
names(ai_datasets_final) <- ai_vars

names(ai_datasets_final) <- paste0("d_", names(ai_datasets_final))
list2env(ai_datasets_final, envir = .GlobalEnv)


## ---------------------------------------------------------
#Use the the skill composition in 2024 as the skill composition in 2025
d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  arrange(beid,year) %>% 
  group_by(beid) %>% 
  mutate(
    skillcomposition = if_else(
      year == 2025,
      skillcomposition[year == 2024][1],
      skillcomposition
     )) %>% 
      ungroup()

d_aimachinelearning <- d_aimachinelearning %>% 
  arrange(beid,year) %>% 
  group_by(beid) %>% 
  mutate(
    skillcomposition = if_else(
      year == 2025,
      skillcomposition[year == 2024][1],
      skillcomposition
     )) %>% 
      ungroup()

d_aiproductieproces <- d_aiproductieproces %>% 
  arrange(beid,year) %>% 
  group_by(beid) %>% 
  mutate(
    skillcomposition = if_else(
      year == 2025,
      skillcomposition[year == 2024][1],
      skillcomposition
     )) %>% 
      ungroup()

d_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  arrange(beid,year) %>% 
  group_by(beid) %>% 
  mutate(
    skillcomposition = if_else(
      year == 2025,
      skillcomposition[year == 2024][1],
      skillcomposition
     )) %>% 
      ungroup()


## ---------------------------------------------------------
#Exclude firms with less than 10 workers 
d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  filter(nworkers > 9)

d_aimachinelearning <- d_aimachinelearning %>% 
  filter(nworkers > 9)

d_aiproductieproces <- d_aiproductieproces %>% 
  filter(nworkers > 9)

d_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  filter(nworkers > 9)


## ---------------------------------------------------------
#Remove missing values and create a balanced panel 
d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  drop_na()

d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


d_aimachinelearning <- d_aimachinelearning %>% 
  drop_na()

d_aimachinelearning <- d_aimachinelearning %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


d_aiproductieproces <- d_aiproductieproces %>% 
  drop_na()

d_aiproductieproces <- d_aiproductieproces %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


d_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  drop_na()

d_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


## ---------------------------------------------------------
#Log number of employees
d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  mutate(nworkers = log(nworkers))

d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  mutate(nworkers = log(nworkers))

d_aimachinelearning <- d_aimachinelearning %>% 
  mutate(nworkers = log(nworkers))

d_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD - Naturallanguagegeneration 
ainaturallanguagegeneration <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_ainaturallanguagegeneration,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(ainaturallanguagegeneration)

ainaturallanguagegeneration_dynamic <- aggte(ainaturallanguagegeneration, type = "dynamic")
summary(ainaturallanguagegeneration_dynamic)

ggdid(ainaturallanguagegeneration)


## ---------------------------------------------------------
#Staggered DiD - Machinelearning 
aimachinelearning <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aimachinelearning,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aimachinelearning)

aimachinelearning_dynamic <- aggte(aimachinelearning, type = "dynamic")
summary(aimachinelearning_dynamic)

ggdid(aimachinelearning)


## ---------------------------------------------------------
#Staggered DiD - Productieproces 
aiproductieproces <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aiproductieproces,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aiproductieproces)

aiproductieproces_dynamic <- aggte(aiproductieproces, type = "dynamic")
summary(aiproductieproces_dynamic)

ggdid(aiproductieproces)


## ---------------------------------------------------------
#Staggered DiD - Robotsprocesautomatisering 
airobotsprocesautomatisering <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_airobotsprocesautomatisering,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(airobotsprocesautomatisering)

airobotsprocesautomatisering_dynamic <- aggte(airobotsprocesautomatisering, type = "dynamic")
summary(airobotsprocesautomatisering_dynamic)

ggdid(airobotsprocesautomatisering)


## ---------------------------------------------------------
#Create subsamples - Unionization
#D-E = (17.5 + 19.2) / 2

d1_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  mutate(unionization = case_when( 
   sbidigit1 == "C" ~ 21.0,
   sbidigit1 == "D-E" ~ 18.35,
   sbidigit1 == "F" ~ 21.3,
   sbidigit1 == "G" ~ 8.2,
   sbidigit1 == "H" ~ 28.0,
   sbidigit1 == "I" ~ 9.4,
   sbidigit1 == "J" ~ 6.2,
   sbidigit1 == "K" ~ 9.2,
   sbidigit1 == "L" ~ 14.1,
   sbidigit1 == "M" ~ 6.7,
   sbidigit1 == "N" ~ 20.5,
   TRUE ~ NA_real_)) %>% 
  group_by(beid) %>% 
  mutate(unionization = unionization[year == 2021][1]) %>% 
           ungroup()

d1_ainaturallanguagegeneration_low <- d1_ainaturallanguagegeneration %>% 
  filter(unionization < 15)
d1_ainaturallanguagegeneration_high <- d1_ainaturallanguagegeneration %>% 
  filter(unionization > 15)



d1_aimachinelearning <- d_aimachinelearning %>% 
  mutate(unionization = case_when( 
   sbidigit1 == "C" ~ 21.0,
   sbidigit1 == "D-E" ~ 18.35,
   sbidigit1 == "F" ~ 21.3,
   sbidigit1 == "G" ~ 8.2,
   sbidigit1 == "H" ~ 28.0,
   sbidigit1 == "I" ~ 9.4,
   sbidigit1 == "J" ~ 6.2,
   sbidigit1 == "K" ~ 9.2,
   sbidigit1 == "L" ~ 14.1,
   sbidigit1 == "M" ~ 6.7,
   sbidigit1 == "N" ~ 20.5,
   TRUE ~ NA_real_)) %>% 
  group_by(beid) %>% 
  mutate(unionization = unionization[year == 2021][1]) %>% 
           ungroup()

d1_aimachinelearning_low <- d1_aimachinelearning %>% 
  filter(unionization < 15)
d1_aimachinelearning_high <- d1_aimachinelearning %>% 
  filter(unionization > 15)



d1_aiproductieproces <- d_aiproductieproces %>% 
  mutate(unionization = case_when( 
   sbidigit1 == "C" ~ 21.0,
   sbidigit1 == "D-E" ~ 18.35,
   sbidigit1 == "F" ~ 21.3,
   sbidigit1 == "G" ~ 8.2,
   sbidigit1 == "H" ~ 28.0,
   sbidigit1 == "I" ~ 9.4,
   sbidigit1 == "J" ~ 6.2,
   sbidigit1 == "K" ~ 9.2,
   sbidigit1 == "L" ~ 14.1,
   sbidigit1 == "M" ~ 6.7,
   sbidigit1 == "N" ~ 20.5,
   TRUE ~ NA_real_)) %>% 
  group_by(beid) %>% 
  mutate(unionization = unionization[year == 2021][1]) %>% 
           ungroup()

d1_aiproductieproces_low <- d1_aiproductieproces %>% 
  filter(unionization < 15)
d1_aiproductieproces_high <- d1_aiproductieproces %>% 
  filter(unionization > 15)


d1_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  mutate(unionization = case_when( 
   sbidigit1 == "C" ~ 21.0,
   sbidigit1 == "D-E" ~ 18.35,
   sbidigit1 == "F" ~ 21.3,
   sbidigit1 == "G" ~ 8.2,
   sbidigit1 == "H" ~ 28.0,
   sbidigit1 == "I" ~ 9.4,
   sbidigit1 == "J" ~ 6.2,
   sbidigit1 == "K" ~ 9.2,
   sbidigit1 == "L" ~ 14.1,
   sbidigit1 == "M" ~ 6.7,
   sbidigit1 == "N" ~ 20.5,
   TRUE ~ NA_real_)) %>% 
  group_by(beid) %>% 
  mutate(unionization = unionization[year == 2021][1]) %>% 
           ungroup()

d1_airobotsprocesautomatisering_low <- d1_airobotsprocesautomatisering %>% 
  filter(unionization < 15)
d1_airobotsprocesautomatisering_high <- d1_airobotsprocesautomatisering %>% 
  filter(unionization > 15)


## ---------------------------------------------------------
#Staggered DiD - Unionization 
ainaturallanguagegeneration_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_ainaturallanguagegeneration_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(ainaturallanguagegeneration_low)

ainaturallanguagegeneration_low_dynamic <- aggte(ainaturallanguagegeneration_low, type = "dynamic")
summary(ainaturallanguagegeneration_low_dynamic)

ggdid(ainaturallanguagegeneration_low)



ainaturallanguagegeneration_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_ainaturallanguagegeneration_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(ainaturallanguagegeneration_high)

ainaturallanguagegeneration_high_dynamic <- aggte(ainaturallanguagegeneration_high, type = "dynamic")
summary(ainaturallanguagegeneration_high_dynamic)

ggdid(ainaturallanguagegeneration_high)

z_statistic_ainaturallanguagegeneration <- (ainaturallanguagegeneration_low_dynamic$overall.att - ainaturallanguagegeneration_high_dynamic$overall.att) / sqrt(ainaturallanguagegeneration_low_dynamic$overall.se^2 + ainaturallanguagegeneration_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_ainaturallanguagegeneration))


## ---------------------------------------------------------
#Staggered DiD - Unionization 
aimachinelearning_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_aimachinelearning_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aimachinelearning_low)

aimachinelearning_low_dynamic <- aggte(aimachinelearning_low, type = "dynamic")
summary(aimachinelearning_low_dynamic)

ggdid(aimachinelearning_low)



aimachinelearning_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_aimachinelearning_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aimachinelearning_high)

aimachinelearning_high_dynamic <- aggte(aimachinelearning_high, type = "dynamic")
summary(aimachinelearning_high_dynamic)

ggdid(aimachinelearning_high)


z_statistic_aimachinelearning <- (aimachinelearning_low_dynamic$overall.att - aimachinelearning_high_dynamic$overall.att) / sqrt(aimachinelearning_low_dynamic$overall.se^2 + aimachinelearning_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aimachinelearning))


## ---------------------------------------------------------
#Staggered DiD - Unionization 
aiproductieproces_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_aiproductieproces_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aiproductieproces_low)

aiproductieproces_low_dynamic <- aggte(aiproductieproces_low, type = "dynamic")
summary(aiproductieproces_low_dynamic)

ggdid(aiproductieproces_low)



aiproductieproces_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_aiproductieproces_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aiproductieproces_high)

aiproductieproces_high_dynamic <- aggte(aiproductieproces_high, type = "dynamic")
summary(aiproductieproces_high_dynamic)

ggdid(aiproductieproces_high)


z_statistic_aiproductieproces <- (aiproductieproces_low_dynamic$overall.att - aiproductieproces_high_dynamic$overall.att) / sqrt(aiproductieproces_low_dynamic$overall.se^2 + aiproductieproces_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aiproductieproces))


## ---------------------------------------------------------
#Staggered DiD - Unionization 
airobotsprocesautomatisering_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_airobotsprocesautomatisering_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(airobotsprocesautomatisering_low)

airobotsprocesautomatisering_low_dynamic <- aggte(airobotsprocesautomatisering_low, type = "dynamic")
summary(airobotsprocesautomatisering_low_dynamic)

ggdid(airobotsprocesautomatisering_low)



airobotsprocesautomatisering_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d1_airobotsprocesautomatisering_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(airobotsprocesautomatisering_high)

airobotsprocesautomatisering_high_dynamic <- aggte(airobotsprocesautomatisering_high, type = "dynamic")
summary(airobotsprocesautomatisering_high_dynamic)

ggdid(airobotsprocesautomatisering_high)


z_statistic_airobotsprocesautomatisering <- (airobotsprocesautomatisering_low_dynamic$overall.att - airobotsprocesautomatisering_high_dynamic$overall.att) / sqrt(airobotsprocesautomatisering_low_dynamic$overall.se^2 + airobotsprocesautomatisering_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_airobotsprocesautomatisering))


## ---------------------------------------------------------
#Create subsamples - Inequality Regime 
d2_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_ainaturallanguagegeneration <- d2_ainaturallanguagegeneration %>% 
  mutate(median_reg = median(inequalityregime))

d2_ainaturallanguagegeneration_reg_low <- d2_ainaturallanguagegeneration %>% 
  filter(inequalityregime < median_reg)

d2_ainaturallanguagegeneration_reg_high <- d2_ainaturallanguagegeneration %>% 
  filter(inequalityregime >= median_reg)



d2_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_ainaturallanguagegeneration <- d2_ainaturallanguagegeneration %>% 
  mutate(median_reg = median(inequalityregime))

d2_ainaturallanguagegeneration_reg_low <- d2_ainaturallanguagegeneration %>% 
  filter(inequalityregime < median_reg)

d2_ainaturallanguagegeneration_reg_high <- d2_ainaturallanguagegeneration %>% 
  filter(inequalityregime >= median_reg)



d2_aimachinelearning <- d_aimachinelearning %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_aimachinelearning <- d2_aimachinelearning %>% 
  mutate(median_reg = median(inequalityregime))

d2_aimachinelearning_reg_low <- d2_aimachinelearning %>% 
  filter(inequalityregime < median_reg)

d2_aimachinelearning_reg_high <- d2_aimachinelearning %>% 
  filter(inequalityregime >= median_reg)



d2_aiproductieproces <- d_aiproductieproces %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_aiproductieproces <- d2_aiproductieproces %>% 
  mutate(median_reg = median(inequalityregime))

d2_aiproductieproces_reg_low <- d2_aiproductieproces %>% 
  filter(inequalityregime < median_reg)

d2_aiproductieproces_reg_high <- d2_aiproductieproces %>% 
  filter(inequalityregime >= median_reg)



d2_airobotsprocesautomatisering <- d_airobotsprocesautomatisering %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_airobotsprocesautomatisering <- d2_airobotsprocesautomatisering %>% 
  mutate(median_reg = median(inequalityregime))

d2_airobotsprocesautomatisering_reg_low <- d2_airobotsprocesautomatisering %>% 
  filter(inequalityregime < median_reg)

d2_airobotsprocesautomatisering_reg_high <- d2_airobotsprocesautomatisering %>% 
  filter(inequalityregime >= median_reg)


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#Natural language generation 
ainaturallanguagegeneration_reg_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_ainaturallanguagegeneration_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(ainaturallanguagegeneration_reg_low)

ainaturallanguagegeneration_reg_low_dynamic <- aggte(ainaturallanguagegeneration_reg_low, type = "dynamic")
summary(ainaturallanguagegeneration_reg_low_dynamic)

ggdid(ainaturallanguagegeneration_reg_low)



ainaturallanguagegeneration_reg_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_ainaturallanguagegeneration_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(ainaturallanguagegeneration_reg_high)

ainaturallanguagegeneration_reg_high_dynamic <- aggte(ainaturallanguagegeneration_reg_high, type = "dynamic")
summary(ainaturallanguagegeneration_reg_high_dynamic)

ggdid(ainaturallanguagegeneration_reg_high)



z_statistic_ainaturallanguagegeneration_reg <- (ainaturallanguagegeneration_reg_low_dynamic$overall.att - ainaturallanguagegeneration_reg_high_dynamic$overall.att) / sqrt(ainaturallanguagegeneration_reg_low_dynamic$overall.se^2 + ainaturallanguagegeneration_reg_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_ainaturallanguagegeneration_reg))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#Machine learning 
aimachinelearning_reg_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aimachinelearning_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aimachinelearning_reg_low)

aimachinelearning_reg_low_dynamic <- aggte(aimachinelearning_reg_low, type = "dynamic")
summary(aimachinelearning_reg_low_dynamic)

ggdid(aimachinelearning_reg_low)



aimachinelearning_reg_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aimachinelearning_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aimachinelearning_reg_high)

aimachinelearning_reg_high_dynamic <- aggte(aimachinelearning_reg_high, type = "dynamic")
summary(aimachinelearning_reg_high_dynamic)

ggdid(aimachinelearning_reg_high)



z_statistic_aimachinelearning_reg <- (aimachinelearning_reg_low_dynamic$overall.att - aimachinelearning_reg_high_dynamic$overall.att) / sqrt(aimachinelearning_reg_low_dynamic$overall.se^2 + aimachinelearning_reg_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aimachinelearning_reg))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#Productieproces
aiproductieproces_reg_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aiproductieproces_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aiproductieproces_reg_low)

aiproductieproces_reg_low_dynamic <- aggte(aiproductieproces_reg_low, type = "dynamic")
summary(aiproductieproces_reg_low_dynamic)

ggdid(aiproductieproces_reg_low)



aiproductieproces_reg_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aiproductieproces_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aiproductieproces_reg_high)

aiproductieproces_reg_high_dynamic <- aggte(aiproductieproces_reg_high, type = "dynamic")
summary(aiproductieproces_reg_high_dynamic)

ggdid(aiproductieproces_reg_high)



z_statistic_aiproductieproces_reg <- (aiproductieproces_reg_low_dynamic$overall.att - aiproductieproces_reg_high_dynamic$overall.att) / sqrt(aiproductieproces_reg_low_dynamic$overall.se^2 + aiproductieproces_reg_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aiproductieproces_reg))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#Robots proces automatisering
airobotsprocesautomatisering_reg_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_airobotsprocesautomatisering_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(airobotsprocesautomatisering_reg_low)

airobotsprocesautomatisering_reg_low_dynamic <- aggte(airobotsprocesautomatisering_reg_low, type = "dynamic")
summary(airobotsprocesautomatisering_reg_low_dynamic)

ggdid(airobotsprocesautomatisering_reg_low)



airobotsprocesautomatisering_reg_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_airobotsprocesautomatisering_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(airobotsprocesautomatisering_reg_high)

airobotsprocesautomatisering_reg_high_dynamic <- aggte(airobotsprocesautomatisering_reg_high, type = "dynamic")
summary(airobotsprocesautomatisering_reg_high_dynamic)

ggdid(airobotsprocesautomatisering_reg_high)



z_statistic_airobotsprocesautomatisering_reg <- (airobotsprocesautomatisering_reg_low_dynamic$overall.att) - airobotsprocesautomatisering_reg_high_dynamic$overall.att / sqrt(airobotsprocesautomatisering_reg_low_dynamic$overall.se^2 + airobotsprocesautomatisering_reg_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_airobotsprocesautomatisering_reg))

