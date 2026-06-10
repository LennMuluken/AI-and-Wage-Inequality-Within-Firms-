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
#Exclude firms with less than 10 workers 
d_aigebruikt <- d_aigebruikt %>% 
  filter(nworkers > 9)

d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  filter(nworkers > 9)


## ---------------------------------------------------------
#Remove missing values and create a balanced panel 
d_aigebruikt <- d_aigebruikt %>% 
  drop_na()

d_aigebruikt <- d_aigebruikt %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  drop_na()

d_ainaturallanguagegeneration <- d_ainaturallanguagegeneration %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


## ---------------------------------------------------------
#Create subsamples - Unionization
#D-E = (17.5 + 19.2) / 2

d1_aigebruikt <- d_aigebruikt %>% 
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


d_uni_CH <- d1_aigebruikt %>% 
  filter(sbidigit1 == "C" | sbidigit1 == "H")
d_uni_MJ <- d1_aigebruikt %>% 
  filter(sbidigit1 == "J" | sbidigit1 == "M")

d_uni_C <- d1_aigebruikt %>% 
  filter(sbidigit1 == "C")
d_uni_J <- d1_aigebruikt %>% 
  filter(sbidigit1 == "J")


## ---------------------------------------------------------
d_uni_CH <- d_uni_CH %>%
  mutate(nworkers = log(nworkers))

d_uni_MJ <- d_uni_MJ %>%
  mutate(nworkers = log(nworkers))

d_uni_C <- d_uni_C %>%
  mutate(nworkers = log(nworkers))

d_uni_J <- d_uni_J %>%
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD - Unionization
#Composite AI Measure - CH vs. MJ 
uni_CH <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_CH,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_CH)

uni_CH_dynamic <- aggte(uni_CH, type = "dynamic")
summary(uni_CH_dynamic)

ggdid(uni_CH)



uni_MJ <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_MJ,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_MJ)

uni_MJ_dynamic <- aggte(uni_MJ, type = "dynamic")
summary(uni_MJ_dynamic)

ggdid(uni_MJ)


z_statistic_uni_CM_MJ <- (uni_CH_dynamic$overall.att - uni_MJ_dynamic$overall.att) / sqrt(uni_CH_dynamic$overall.se^2 + uni_MJ_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_uni_CM_MJ))


## ---------------------------------------------------------
#Staggered DiD - Unionization 
#Composite AI Measure - C vs. M 
uni_C <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_C,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_C)

uni_C_dynamic <- aggte(uni_C, type = "dynamic")
summary(uni_C_dynamic)

ggdid(uni_C)



uni_J <- att_gt(
  yname = "wageinequality",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_J,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_J)

uni_J_dynamic <- aggte(uni_J, type = "dynamic")
summary(uni_J_dynamic)

ggdid(uni_J)


z_statistic_uni_CM <- (uni_C_dynamic$overall.att - uni_J_dynamic$overall.att) / sqrt(uni_C_dynamic$overall.se^2 + uni_J_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_uni_CM))

