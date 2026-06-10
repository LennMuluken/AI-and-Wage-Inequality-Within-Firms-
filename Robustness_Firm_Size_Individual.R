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
#Exclude firms with more than 500 workers 
d_aigebruikt_500 <- d_aigebruikt %>% 
  filter(nworkers < 501)

#Exclude firms with more than 100 workers 
d_aigebruikt_100 <- d_aigebruikt %>% 
  filter(nworkers < 101)

#Exclude firms with more than 50 workers 
d_aigebruikt_50 <- d_aigebruikt %>% 
  filter(nworkers < 51)

#Exclude firms with less than 100 workers 
d_aigebruikt_min100 <- d_aigebruikt %>% 
  filter(nworkers > 99)


## ---------------------------------------------------------
#Remove missing values, and create a balanced panel 
d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  drop_na()

d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  group_by(RINPERSOON) %>% 
  mutate(n_firms = n_distinct(beid)) %>% 
  filter(n_firms == 1) %>% 
  ungroup()

d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  group_by(RINPERSOON) %>% 
  filter(n() == 5) %>% 
  ungroup()



d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  drop_na()

d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  group_by(RINPERSOON) %>% 
  mutate(n_firms = n_distinct(beid)) %>% 
  filter(n_firms == 1) %>% 
  ungroup()

d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  group_by(RINPERSOON) %>% 
  filter(n() == 5) %>% 
  ungroup()



d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  drop_na()

d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  group_by(RINPERSOON) %>% 
  mutate(n_firms = n_distinct(beid)) %>% 
  filter(n_firms == 1) %>% 
  ungroup()

d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  group_by(RINPERSOON) %>% 
  filter(n() == 5) %>% 
  ungroup()


d_aigebruikt_min100 <- d_aigebruikt_min100 %>% 
  drop_na()

d_aigebruikt_min100 <- d_aigebruikt_min100 %>% 
  group_by(RINPERSOON) %>% 
  mutate(n_firms = n_distinct(beid)) %>% 
  filter(n_firms == 1) %>% 
  ungroup()

d_aigebruikt_min100 <- d_aigebruikt_min100 %>% 
  group_by(RINPERSOON) %>% 
  filter(n() == 5) %>% 
  ungroup()


## ---------------------------------------------------------
#Crate low- and a high-skill data sets 
d_aigebruikt_500$RINPERSOON <- as.numeric(d_aigebruikt_500$RINPERSOON)
d_aigebruikt_100$RINPERSOON <- as.numeric(d_aigebruikt_100$RINPERSOON)
d_aigebruikt_50$RINPERSOON <- as.numeric(d_aigebruikt_50$RINPERSOON)
d_aigebruikt_min100$RINPERSOON <- as.numeric(d_aigebruikt_min100$RINPERSOON)


low_i_d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  filter(skill == 0)

high_i_d_aigebruikt_500 <- d_aigebruikt_500 %>% 
  filter(skill == 1)


low_i_d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  filter(skill == 0)

high_i_d_aigebruikt_100 <- d_aigebruikt_100 %>% 
  filter(skill == 1)


low_i_d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  filter(skill == 0)

high_i_d_aigebruikt_50 <- d_aigebruikt_50 %>% 
  filter(skill == 1)



low_i_d_aigebruikt_min100 <- d_aigebruikt_min100 %>% 
  filter(skill == 0)

high_i_d_aigebruikt_min100 <- d_aigebruikt_min100 %>% 
  filter(skill == 1)


## ---------------------------------------------------------
low_i_d_aigebruikt_500 <- low_i_d_aigebruikt_500 %>% 
  mutate(nworkers = log(nworkers))
high_i_d_aigebruikt_500 <- high_i_d_aigebruikt_500 %>% 
  mutate(nworkers = log(nworkers))


low_i_d_aigebruikt_100 <- low_i_d_aigebruikt_100 %>% 
  mutate(nworkers = log(nworkers))
high_i_d_aigebruikt_100 <- high_i_d_aigebruikt_100 %>% 
  mutate(nworkers = log(nworkers))


low_i_d_aigebruikt_50 <- low_i_d_aigebruikt_50 %>% 
  mutate(nworkers = log(nworkers))
high_i_d_aigebruikt_50 <- high_i_d_aigebruikt_50 %>% 
  mutate(nworkers = log(nworkers))


low_i_d_aigebruikt_min100 <- low_i_d_aigebruikt_min100 %>% 
  mutate(nworkers = log(nworkers))
high_i_d_aigebruikt_min100 <- high_i_d_aigebruikt_min100 %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD
#500
low_i_gebruikt_500 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = low_i_d_aigebruikt_500,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(low_i_gebruikt_500)

low_i_gebruikt_500_dynamic <- aggte(low_i_gebruikt_500, type = "dynamic")
summary(low_i_gebruikt_500_dynamic)

ggdid(low_i_gebruikt_500)




high_i_gebruikt_500 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = high_i_d_aigebruikt_500,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(high_i_gebruikt_500)

high_i_gebruikt_500_dynamic <- aggte(high_i_gebruikt_500, type = "dynamic")
summary(high_i_gebruikt_500_dynamic)

ggdid(high_i_gebruikt_500)



z_statistic_skill_500 <- (low_i_gebruikt_500_dynamic$overall.att - high_i_gebruikt_500_dynamic$overall.att) / sqrt(low_i_gebruikt_500_dynamic$overall.se^2 + high_i_gebruikt_500_dynamic$overall.se^2)
2*pnorm(-abs(z_statistic_skill_500))


## ---------------------------------------------------------
#Staggered DiD
#100
low_i_gebruikt_100 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = low_i_d_aigebruikt_100,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(low_i_gebruikt_100)

low_i_gebruikt_100_dynamic <- aggte(low_i_gebruikt_100, type = "dynamic")
summary(low_i_gebruikt_100_dynamic)

ggdid(low_i_gebruikt_100)




high_i_gebruikt_100 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = high_i_d_aigebruikt_100,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(high_i_gebruikt_100)

high_i_gebruikt_100_dynamic <- aggte(high_i_gebruikt_100, type = "dynamic")
summary(high_i_gebruikt_100_dynamic)

ggdid(high_i_gebruikt_100)



z_statistic_skill_100 <- (low_i_gebruikt_100_dynamic$overall.att - high_i_gebruikt_100_dynamic$overall.att) / sqrt(low_i_gebruikt_100_dynamic$overall.se^2 + high_i_gebruikt_100_dynamic$overall.se^2)
2*pnorm(-abs(z_statistic_skill_100))


## ---------------------------------------------------------
#Staggered DiD
#50
low_i_gebruikt_50 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = low_i_d_aigebruikt_50,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(low_i_gebruikt_50)

low_i_gebruikt_50_dynamic <- aggte(low_i_gebruikt_50, type = "dynamic")
summary(low_i_gebruikt_50_dynamic)

ggdid(low_i_gebruikt_50)




high_i_gebruikt_50 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = high_i_d_aigebruikt_50,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(high_i_gebruikt_50)

high_i_gebruikt_50_dynamic <- aggte(high_i_gebruikt_50, type = "dynamic")
summary(high_i_gebruikt_50_dynamic)

ggdid(high_i_gebruikt_50)



z_statistic_skill_50 <- (low_i_gebruikt_50_dynamic$overall.att - high_i_gebruikt_50_dynamic$overall.att) / sqrt(low_i_gebruikt_50_dynamic$overall.se^2 + high_i_gebruikt_50_dynamic$overall.se^2)
2*pnorm(-abs(z_statistic_skill_50))


## ---------------------------------------------------------
#Staggered DiD
#min100
low_i_gebruikt_min100 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = low_i_d_aigebruikt_min100,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(low_i_gebruikt_min100)

low_i_gebruikt_min100_dynamic <- aggte(low_i_gebruikt_min100, type = "dynamic")
summary(low_i_gebruikt_min100_dynamic)

ggdid(low_i_gebruikt_min100)




high_i_gebruikt_min100 <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = high_i_d_aigebruikt_min100,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(high_i_gebruikt_min100)

high_i_gebruikt_min100_dynamic <- aggte(high_i_gebruikt_min100, type = "dynamic")
summary(high_i_gebruikt_min100_dynamic)

ggdid(high_i_gebruikt_min100)



z_statistic_skill_min100 <- (low_i_gebruikt_min100_dynamic$overall.att - high_i_gebruikt_min100_dynamic$overall.att) / sqrt(low_i_gebruikt_min100_dynamic$overall.se^2 + high_i_gebruikt_min100_dynamic$overall.se^2)
2*pnorm(-abs(z_statistic_skill_min100))

