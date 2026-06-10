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
ai_vars <- c("aigebruikt", "ainaturallanguagegeneration")   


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
d_aigebruikt <- d_aigebruikt %>% 
  arrange(beid,year) %>% 
  group_by(beid) %>% 
  mutate(
    skillcomposition = if_else(
      year == 2025,
      skillcomposition[year == 2024][1],
      skillcomposition
     )) %>% 
      ungroup()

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


## ---------------------------------------------------------
#Exclude firms with more than 500 workers 
d_aigebruikt_500 <- d_aigebruikt %>% 
  filter(nworkers < 501 & nworkers > 9)

#Exclude firms with more than 100 workers 
d_aigebruikt_100 <- d_aigebruikt %>% 
  filter(nworkers < 101 & nworkers > 9)

#Exclude firms with more than 50 workers 
d_aigebruikt_50 <- d_aigebruikt %>% 
  filter(nworkers < 51 & nworkers > 9)


## ---------------------------------------------------------
#Remove missing values and create a balanced panel 
d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  drop_na()

d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


#Remove missing values and create a balanced panel 
d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  drop_na()

d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


#Remove missing values and create a balanced panel 
d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  drop_na()

d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


## ---------------------------------------------------------
d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  mutate(nworkers = log(nworkers))

d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  mutate(nworkers = log(nworkers))

d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD - maximum 500 
gebruikt_500 <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_500,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(gebruikt_500)

gebruikt_500_dynamic <- aggte(gebruikt_500, type = "dynamic")
summary(gebruikt_500_dynamic)

ggdid(gebruikt_500)


## ---------------------------------------------------------
#Staggered DiD - maximum 100
gebruikt_100 <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_100,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(gebruikt_100)

gebruikt_100_dynamic <- aggte(gebruikt_100, type = "dynamic")
summary(gebruikt_100_dynamic)

ggdid(gebruikt_100)


## ---------------------------------------------------------
#Staggered DiD - maximum 50
gebruikt_50 <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_50,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(gebruikt_50)

gebruikt_50_dynamic <- aggte(gebruikt_50, type = "dynamic")
summary(gebruikt_50_dynamic)

ggdid(gebruikt_50)


## ---------------------------------------------------------
d_aigebruikt_500 <- d_aigebruikt_500 %>% 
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

d_aigebruikt_500_low <- d_aigebruikt_500 %>% 
  filter(unionization < 15)
d_aigebruikt_500_high <- d_aigebruikt_500 %>% 
  filter(unionization > 15)



d_aigebruikt_100 <- d_aigebruikt_100 %>% 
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

d_aigebruikt_100_low <- d_aigebruikt_100 %>% 
  filter(unionization < 15)
d_aigebruikt_100_high <- d_aigebruikt_100 %>% 
  filter(unionization > 15)




d_aigebruikt_50 <- d_aigebruikt_50 %>% 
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

d_aigebruikt_50_low <- d_aigebruikt_50 %>% 
  filter(unionization < 15)
d_aigebruikt_50_high <- d_aigebruikt_50 %>% 
  filter(unionization > 15)



## ---------------------------------------------------------
#Staggered DiD - Unionization 
#500
aigebruikt_500_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_500_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_500_low)

aigebruikt_500_low_dynamic <- aggte(aigebruikt_500_low, type = "dynamic")
summary(aigebruikt_500_low_dynamic)

ggdid(aigebruikt_500_low)



aigebruikt_500_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_500_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_500_high)

aigebruikt_500_high_dynamic <- aggte(aigebruikt_500_high, type = "dynamic")
summary(aigebruikt_500_high_dynamic)

ggdid(aigebruikt_500_high)


z_statistic_500 <- (aigebruikt_500_low_dynamic$overall.att - aigebruikt_500_high_dynamic$overall.att) / sqrt(aigebruikt_500_low_dynamic$overall.se^2 + aigebruikt_500_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_500))


## ---------------------------------------------------------
#Staggered DiD - Unionization 
#100
aigebruikt_100_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_100_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_100_low)

aigebruikt_100_low_dynamic <- aggte(aigebruikt_100_low, type = "dynamic")
summary(aigebruikt_100_low_dynamic)

ggdid(aigebruikt_100_low)



aigebruikt_100_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_100_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_100_high)

aigebruikt_100_high_dynamic <- aggte(aigebruikt_100_high, type = "dynamic")
summary(aigebruikt_100_high_dynamic)

ggdid(aigebruikt_100_high)


z_statistic_100 <- (aigebruikt_100_low_dynamic$overall.att - aigebruikt_100_high_dynamic$overall.att) / sqrt(aigebruikt_100_low_dynamic$overall.se^2 + aigebruikt_100_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_100))


## ---------------------------------------------------------
#Staggered DiD - Unionization 
#50
aigebruikt_50_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_50_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_50_low)

aigebruikt_50_low_dynamic <- aggte(aigebruikt_50_low, type = "dynamic")
summary(aigebruikt_50_low_dynamic)

ggdid(aigebruikt_50_low)



aigebruikt_50_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt_50_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_50_high)

aigebruikt_50_high_dynamic <- aggte(aigebruikt_50_high, type = "dynamic")
summary(aigebruikt_50_high_dynamic)

ggdid(aigebruikt_50_high)


z_statistic_50 <- (aigebruikt_50_low_dynamic$overall.att - aigebruikt_50_high_dynamic$overall.att) / sqrt(aigebruikt_50_low_dynamic$overall.se^2 + aigebruikt_50_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_50))


## ---------------------------------------------------------
#Create subsamples - Inequality Regime 
d2_aigebruikt_500 <- d_aigebruikt_500 %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_aigebruikt_500 <- d2_aigebruikt_500 %>% 
  mutate(median_reg = median(inequalityregime))

d2_aigebruikt_reg_500_low <- d2_aigebruikt_500 %>% 
  filter(inequalityregime < median_reg)

d2_aigebruikt_reg_500_high <- d2_aigebruikt_500 %>% 
  filter(inequalityregime >= median_reg)



d2_aigebruikt_100 <- d_aigebruikt_100 %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_aigebruikt_100 <- d2_aigebruikt_100 %>% 
  mutate(median_reg = median(inequalityregime))

d2_aigebruikt_reg_100_low <- d2_aigebruikt_100 %>% 
  filter(inequalityregime < median_reg)

d2_aigebruikt_reg_100_high <- d2_aigebruikt_100 %>% 
  filter(inequalityregime >= median_reg)




d2_aigebruikt_50 <- d_aigebruikt_50 %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_aigebruikt_50 <- d2_aigebruikt_50 %>% 
  mutate(median_reg = median(inequalityregime))

d2_aigebruikt_reg_50_low <- d2_aigebruikt_50 %>% 
  filter(inequalityregime < median_reg)

d2_aigebruikt_reg_50_high <- d2_aigebruikt_50 %>% 
  filter(inequalityregime >= median_reg)


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#500
aigebruikt_reg_500_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aigebruikt_reg_500_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_reg_500_low)

aigebruikt_reg_500_low_dynamic <- aggte(aigebruikt_reg_500_low, type = "dynamic")
summary(aigebruikt_reg_500_low_dynamic)

ggdid(aigebruikt_reg_500_low)



aigebruikt_reg_500_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aigebruikt_reg_500_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_reg_500_high)

aigebruikt_reg_500_high_dynamic <- aggte(aigebruikt_reg_500_high, type = "dynamic")
summary(aigebruikt_reg_500_high_dynamic)

ggdid(aigebruikt_reg_500_high)



z_statistic_aigebruikt_reg_500 <- (aigebruikt_reg_500_low_dynamic$overall.att - aigebruikt_reg_500_high_dynamic$overall.att) / sqrt(aigebruikt_reg_500_low_dynamic$overall.se^2 + aigebruikt_reg_500_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aigebruikt_reg_500))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#100
aigebruikt_reg_100_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aigebruikt_reg_100_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_reg_100_low)

aigebruikt_reg_100_low_dynamic <- aggte(aigebruikt_reg_100_low, type = "dynamic")
summary(aigebruikt_reg_100_low_dynamic)

ggdid(aigebruikt_reg_100_low)



aigebruikt_reg_100_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aigebruikt_reg_100_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_reg_100_high)

aigebruikt_reg_100_high_dynamic <- aggte(aigebruikt_reg_100_high, type = "dynamic")
summary(aigebruikt_reg_100_high_dynamic)

ggdid(aigebruikt_reg_100_high)



z_statistic_aigebruikt_reg_100 <- (aigebruikt_reg_100_low_dynamic$overall.att - aigebruikt_reg_100_high_dynamic$overall.att) / sqrt(aigebruikt_reg_100_low_dynamic$overall.se^2 + aigebruikt_reg_100_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aigebruikt_reg_100))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
#50
aigebruikt_reg_50_low <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aigebruikt_reg_50_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_reg_50_low)

aigebruikt_reg_50_low_dynamic <- aggte(aigebruikt_reg_50_low, type = "dynamic")
summary(aigebruikt_reg_50_low_dynamic)

ggdid(aigebruikt_reg_50_low)



aigebruikt_reg_50_high <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d2_aigebruikt_reg_50_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(aigebruikt_reg_50_high)

aigebruikt_reg_50_high_dynamic <- aggte(aigebruikt_reg_50_high, type = "dynamic")
summary(aigebruikt_reg_50_high_dynamic)

ggdid(aigebruikt_reg_50_high)



z_statistic_aigebruikt_reg_50 <- (aigebruikt_reg_50_low_dynamic$overall.att - aigebruikt_reg_50_high_dynamic$overall.att) / sqrt(aigebruikt_reg_50_low_dynamic$overall.se^2 + aigebruikt_reg_50_high_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_aigebruikt_reg_50))

