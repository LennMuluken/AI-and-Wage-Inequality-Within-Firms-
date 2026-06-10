## ----setup, include=FALSE---------------------------------
#Set seed
knitr::opts_chunk$set(echo = TRUE)
set.seed(1234)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "did", "haven", "fixest", "ggplot2", "didimputation", "knitr", "kableExtra", "xtable")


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
ai_vars <- c("aigebruikt")   


base_vars <- c("beid", "year", "sbidigit1", "nworkers", "fte" ,"skillcomposition", "wageinequality", "ptop", "pmiddle", "pbottom")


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
#Number of firms 
d_aigebruikt %>% 
  count(n_distinct(beid))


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


## ---------------------------------------------------------
#Exclude firms with less than 10 workers 
d_aigebruikt <- d_aigebruikt %>% 
  filter(nworkers > 9)


## ---------------------------------------------------------
#Number of firms 
d_aigebruikt %>% 
  count(n_distinct(beid))


## ---------------------------------------------------------
#Remove missing values and create a balanced panel 
d_aigebruikt <- d_aigebruikt %>% 
  drop_na()

d_aigebruikt <- d_aigebruikt %>% 
  group_by(beid) %>% 
  filter(n() == 5) %>% 
  ungroup()


## ---------------------------------------------------------
d_aigebruikt <- d_aigebruikt %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD  
#Top
gebruikt_top <- att_gt(
  yname = "ptop",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(gebruikt_top)

gebruikt_top_dynamic <- aggte(gebruikt_top, type = "dynamic")
summary(gebruikt_top_dynamic)


#Middle
gebruikt_middle <- att_gt(
  yname = "pmiddle",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(gebruikt_middle)

gebruikt_middle_dynamic <- aggte(gebruikt_middle, type = "dynamic")
summary(gebruikt_middle_dynamic)


#Bottom
gebruikt_bottom <- att_gt(
  yname = "pbottom",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_aigebruikt,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(gebruikt_bottom)

gebruikt_bottom_dynamic <- aggte(gebruikt_bottom, type = "dynamic")
summary(gebruikt_bottom_dynamic)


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

d_uni_low <- d1_aigebruikt %>% 
  filter(unionization < 15)
d_uni_high <- d1_aigebruikt %>% 
  filter(unionization > 15)


## ---------------------------------------------------------
#Staggered DiD - Unionization - Top
uni_low_top <- att_gt(
  yname = "ptop",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_low_top)

uni_low_top_dynamic <- aggte(uni_low_top, type = "dynamic")
summary(uni_low_top_dynamic)



uni_high_top <- att_gt(
  yname = "ptop",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_high_top)

uni_high_top_dynamic <- aggte(uni_high_top, type = "dynamic")
summary(uni_high_top_dynamic)



z_statistic_uni_top <- (uni_low_top_dynamic$overall.att - uni_high_top_dynamic$overall.att) / sqrt(uni_low_top_dynamic$overall.se^2 + uni_high_top_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_uni_top))


## ---------------------------------------------------------
#Staggered DiD - Unionization - Middle
uni_low_middle <- att_gt(
  yname = "pmiddle",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_low_middle)

uni_low_middle_dynamic <- aggte(uni_low_middle, type = "dynamic")
summary(uni_low_middle_dynamic)



uni_high_middle <- att_gt(
  yname = "pmiddle",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_high_middle)

uni_high_middle_dynamic <- aggte(uni_high_middle, type = "dynamic")
summary(uni_high_middle_dynamic)



z_statistic_uni_middle <- (uni_low_middle_dynamic$overall.att - uni_high_middle_dynamic$overall.att) / sqrt(uni_low_middle_dynamic$overall.se^2 + uni_high_middle_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_uni_middle))


## ---------------------------------------------------------
#Staggered DiD - Unionization - Low
uni_low_bottom <- att_gt(
  yname = "pbottom",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_low_bottom)

uni_low_bottom_dynamic <- aggte(uni_low_bottom, type = "dynamic")
summary(uni_low_bottom_dynamic)



uni_high_bottom <- att_gt(
  yname = "pbottom",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_uni_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(uni_high_bottom)

uni_high_bottom_dynamic <- aggte(uni_high_bottom, type = "dynamic")
summary(uni_high_bottom_dynamic)



z_statistic_uni_bottom <- (uni_low_bottom_dynamic$overall.att - uni_high_bottom_dynamic$overall.att) / sqrt(uni_low_bottom_dynamic$overall.se^2 + uni_high_bottom_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_uni_bottom))


## ---------------------------------------------------------
#Create subsamples - Inequality Regime 
d2_aigebruikt <- d_aigebruikt %>% 
  group_by(beid) %>% 
  mutate(inequalityregime = wageinequality[year == 2021]) %>% 
  ungroup()

d2_aigebruikt <- d2_aigebruikt %>% 
  mutate(median_reg = median(inequalityregime))


d_reg_low <- d2_aigebruikt %>% 
  filter(inequalityregime < median_reg)

d_reg_high <- d2_aigebruikt %>% 
  filter(inequalityregime >= median_reg)


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime - Top
reg_low_top <- att_gt(
  yname = "ptop",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(reg_low_top)

reg_low_top_dynamic <- aggte(reg_low_top, type = "dynamic")
summary(reg_low_top_dynamic)



reg_high_top <- att_gt(
  yname = "ptop",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(reg_high_top)

reg_high_top_dynamic <- aggte(reg_high_top, type = "dynamic")
summary(reg_high_top_dynamic)



z_statistic_reg_top <- (reg_low_top_dynamic$overall.att - reg_high_top_dynamic$overall.att) / sqrt(reg_low_top_dynamic$overall.se^2 + reg_high_top_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_reg_top))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime - Middle
reg_low_middle <- att_gt(
  yname = "pmiddle",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(reg_low_middle)

reg_low_middle_dynamic <- aggte(reg_low_middle, type = "dynamic")
summary(reg_low_middle_dynamic)



reg_high_middle <- att_gt(
  yname = "pmiddle",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(reg_high_middle)

reg_high_middle_dynamic <- aggte(reg_high_middle, type = "dynamic")
summary(reg_high_middle_dynamic)



z_statistic_reg_middle <- (reg_low_middle_dynamic$overall.att - reg_high_middle_dynamic$overall.att) / sqrt(reg_low_middle_dynamic$overall.se^2 + reg_high_middle_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_reg_middle))


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime - Bottom
reg_low_bottom <- att_gt(
  yname = "pbottom",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_reg_low,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(reg_low_bottom)

reg_low_bottom_dynamic <- aggte(reg_low_bottom, type = "dynamic")
summary(reg_low_bottom_dynamic)



reg_high_bottom <- att_gt(
  yname = "pbottom",
  tname = "year",
  idname = "beid",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition,
  data = d_reg_high,
  panel = T,
  allow_unbalanced_panel = F,
  control_group = "nevertreated", 
  clustervars = "beid",
  bstrap = T)

summary(reg_high_bottom)

reg_high_bottom_dynamic <- aggte(reg_high_bottom, type = "dynamic")
summary(reg_high_bottom_dynamic)



z_statistic_reg_bottom <- (reg_low_bottom_dynamic$overall.att - reg_high_bottom_dynamic$overall.att) / sqrt(reg_low_bottom_dynamic$overall.se^2 + reg_high_bottom_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_reg_bottom))

