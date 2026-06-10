## ----setup, include=FALSE---------------------------------
#Set seed
knitr::opts_chunk$set(echo = TRUE)
set.seed(1234)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "did", "haven", "fixest", "ggplot2", "didimputation")


## ---------------------------------------------------------
#Load data 
d1 <- readRDS("H:/Lenn_Thesis/Code/Individual_Final.RDS")


## ---------------------------------------------------------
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
#Retain individuals in firms that haven't already adopted AI in 2021 and that don't change their adoption status after initial adoption
ai_vars <- c("aigebruikt")   


base_vars <- c("RINPERSOON", "beid", "year", "nworkers", "skillcomposition", "fte", "skill", "logwage", "GEWICHTHOOGSTEOPL", "GBAGESLACHT", "age")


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


## ---------------------------------------------------------
#Remove missing values, and create a balanced panel 
d_aigebruikt <- d_aigebruikt %>% 
  drop_na()

d_aigebruikt <- d_aigebruikt %>% 
  group_by(RINPERSOON) %>% 
  mutate(n_firms = n_distinct(beid)) %>% 
  filter(n_firms == 1) %>% 
  ungroup()

d_aigebruikt <- d_aigebruikt %>% 
  group_by(RINPERSOON) %>% 
  filter(n() == 5) %>% 
  ungroup()


## ---------------------------------------------------------
#Crate low- and a high-skill data sets 
d_aigebruikt$RINPERSOON <- as.numeric(d_aigebruikt$RINPERSOON)

low_i_d_aigebruikt <- d_aigebruikt %>% 
  filter(skill == 0)

high_i_d_aigebruikt <- d_aigebruikt %>% 
  filter(skill == 1)


## ---------------------------------------------------------
low_i_d_aigebruikt <- low_i_d_aigebruikt %>% 
  mutate(nworkers = log(nworkers))

high_i_d_aigebruikt <- high_i_d_aigebruikt %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
low_i_gebruikt <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = low_i_d_aigebruikt,
  panel = T,
  control_group = "nevertreated", 
  anticipation = 1,
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(low_i_gebruikt)

low_i_gebruikt_dynamic <- aggte(low_i_gebruikt, type = "dynamic")
summary(low_i_gebruikt_dynamic)

ggdid(low_i_gebruikt)



high_i_gebruikt <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = high_i_d_aigebruikt,
  panel = T,
  control_group = "nevertreated",
  anticipation = 1,
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(high_i_gebruikt)

high_i_gebruikt_dynamic <- aggte(high_i_gebruikt, type = "dynamic")
summary(high_i_gebruikt_dynamic)

ggdid(high_i_gebruikt)



z_statistic_skill <- (low_i_gebruikt_dynamic$overall.att - high_i_gebruikt_dynamic$overall.att) / sqrt(low_i_gebruikt_dynamic$overall.se^2 + high_i_gebruikt_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_skill))

