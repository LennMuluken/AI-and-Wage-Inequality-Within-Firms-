## ----setup, include=FALSE---------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "tidyr", "purrr", "haven")


## ---------------------------------------------------------
#Load data 
bus2021_0 <- readRDS("H:/Lenn_Thesis/Code/bus2021.RDS")
bus2022_0 <- readRDS("H:/Lenn_Thesis/Code/bus2022.RDS")
bus2023_0 <- readRDS("H:/Lenn_Thesis/Code/bus2023.RDS")
bus2024_0 <- readRDS("H:/Lenn_Thesis/Code/bus2024.RDS")
bus2025_0 <- readRDS("H:/Lenn_Thesis/Code/bus2025.RDS")


## ---------------------------------------------------------
#Calculate hourly wages of individual-firm observations   
bus2021_0 <- bus2021_0 %>% 
  group_by(RINPERSOON, SBEID) %>% 
  mutate(tot_hours = sum(SBASISUREN),
         tot_wage = sum(SBASISLOON),
         tot_rem = sum(SBIJZONDEREBELONING)) %>% 
  mutate(hourly_wage = (tot_wage + tot_rem)/tot_hours) %>% 
  ungroup()

bus2022_0 <- bus2022_0 %>% 
  group_by(RINPERSOON, SBEID) %>% 
  mutate(tot_hours = sum(SBASISUREN),
         tot_wage = sum(SBASISLOON),
         tot_rem = sum(SBIJZONDEREBELONING)) %>% 
  mutate(hourly_wage = (tot_wage + tot_rem)/tot_hours) %>% 
  ungroup()

bus2023_0 <- bus2023_0 %>% 
  group_by(RINPERSOON, SBEID) %>% 
  mutate(tot_hours = sum(SBASISUREN),
         tot_wage = sum(SBASISLOON),
         tot_rem = sum(SBIJZONDEREBELONING)) %>% 
  mutate(hourly_wage = (tot_wage + tot_rem)/tot_hours) %>% 
  ungroup()

bus2024_0 <- bus2024_0 %>% 
  group_by(RINPERSOON, SBEID) %>% 
  mutate(tot_hours = sum(SBASISUREN),
         tot_wage = sum(SBASISLOON),
         tot_rem = sum(SBIJZONDEREBELONING)) %>% 
  mutate(hourly_wage = (tot_wage + tot_rem)/tot_hours) %>% 
  ungroup()


bus2025_0$SBASISUREN <- gsub(",", ".", bus2025_0$SBASISUREN)
bus2025_0$SBASISUREN <- as.numeric(bus2025_0$SBASISUREN)

bus2025_0 <- bus2025_0 %>% 
  group_by(RINPERSOON, SBEID) %>% 
  mutate(tot_hours = sum(SBASISUREN),
         tot_wage = sum(SBASISLOON),
         tot_rem = sum(SBIJZONDEREBELONING)) %>% 
  mutate(hourly_wage = (tot_wage + tot_rem)/tot_hours) %>% 
  ungroup()


## ---------------------------------------------------------
#Keep one individual-firm observation per firm 
bus2021_0 <- bus2021_0 %>% 
  distinct(RINPERSOON, SBEID, .keep_all = TRUE)

bus2022_0 <- bus2022_0 %>% 
  distinct(RINPERSOON, SBEID, .keep_all = TRUE)

bus2023_0 <- bus2023_0 %>% 
  distinct(RINPERSOON, SBEID, .keep_all = TRUE)

bus2024_0 <- bus2024_0 %>% 
  distinct(RINPERSOON, SBEID, .keep_all = TRUE)

bus2025_0 <- bus2025_0 %>% 
  distinct(RINPERSOON, SBEID, .keep_all = TRUE)


## ---------------------------------------------------------
#Compute log hourly wages 
bus2021_0 <- bus2021_0 %>% 
  mutate(log_wage = log(hourly_wage))

bus2022_0 <- bus2022_0 %>% 
  mutate(log_wage = log(hourly_wage)) 

bus2023_0 <- bus2023_0 %>% 
 mutate(log_wage = log(hourly_wage)) 

bus2024_0 <- bus2024_0 %>% 
  mutate(log_wage = log(hourly_wage))

bus2025_0 <- bus2025_0 %>% 
  mutate(log_wage = log(hourly_wage))


## ---------------------------------------------------------
#Compute full-time equivalent of individual-firm observation
bus2021_0 <- bus2021_0 %>% 
  group_by(SBEID, RINPERSOON) %>%
  mutate(fte_individual = tot_hours/ (38*52)) %>% 
  ungroup()

bus2022_0 <- bus2022_0 %>% 
  group_by(SBEID, RINPERSOON) %>%
  mutate(fte_individual = tot_hours/ (38*52)) %>% 
  ungroup()

bus2023_0 <- bus2023_0 %>% 
  group_by(SBEID, RINPERSOON) %>%
  mutate(fte_individual = tot_hours/ (38*52)) %>% 
  ungroup()

bus2024_0 <- bus2024_0 %>% 
  group_by(SBEID, RINPERSOON) %>%
  mutate(fte_individual = tot_hours/ (38*52)) %>% 
  ungroup()

bus2025_0 <- bus2025_0 %>% 
  group_by(SBEID, RINPERSOON) %>%
  mutate(fte_individual = tot_hours/ (38*52)) %>% 
  ungroup()


## ---------------------------------------------------------
#Number of individual-firm observations 
bus2021_0 %>% 
  count(n())

bus2022_0 %>% 
  count(n())

bus2023_0 %>% 
  count(n())

bus2024_0 %>% 
  count(n())

bus2025_0 %>% 
  count(n())


## ---------------------------------------------------------
#Exclude individual-firm observations with wages below the 2021 minimum hourly wage 
bus2021_0 <- bus2021_0 %>% 
  filter(hourly_wage > 11.08)

bus2022_0 <- bus2022_0 %>% 
  filter(hourly_wage > 11.08)

bus2023_0 <- bus2023_0 %>% 
  filter(hourly_wage > 11.08)

bus2024_0 <- bus2024_0 %>% 
  filter(hourly_wage > 11.08)

bus2025_0 <- bus2025_0 %>% 
  filter(hourly_wage > 11.08)


## ---------------------------------------------------------
#Number of individual-firm observations 
bus2021_0 %>% 
  count(n())

bus2022_0 %>% 
  count(n())

bus2023_0 %>% 
  count(n())

bus2024_0 %>% 
  count(n())

bus2025_0 %>% 
  count(n())


## ---------------------------------------------------------
#Exclude individual-firm observations with fte below 0.25 
bus2021_0 <- bus2021_0 %>% 
  filter(fte_individual >= 0.25)

bus2022_0 <- bus2022_0 %>% 
  filter(fte_individual >= 0.25)

bus2023_0 <- bus2023_0 %>% 
  filter(fte_individual >= 0.25)

bus2024_0 <- bus2024_0 %>% 
  filter(fte_individual >= 0.25)

bus2025_0 <- bus2025_0 %>% 
  filter(fte_individual >= 0.25)


## ---------------------------------------------------------
#Number of individual-firm observations 
bus2021_0 %>% 
  count(n())

bus2022_0 %>% 
  count(n())

bus2023_0 %>% 
  count(n())

bus2024_0 %>% 
  count(n())

bus2025_0 %>% 
  count(n())


## ---------------------------------------------------------
#Compute within-firm wage inequality 
bus2021_0 <- bus2021_0 %>% 
  group_by(SBEID) %>%
  mutate(wage_inequality = var(log_wage))%>%
  mutate(ptop = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE),
         pmiddle = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.50, na.rm = TRUE),
         pbottom = quantile(log_wage, 0.5, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE)) %>% 
  ungroup()

bus2022_0 <- bus2022_0 %>% 
  group_by(SBEID) %>%
  mutate(wage_inequality = var(log_wage))%>%  
  mutate(ptop = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE),
         pmiddle = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.50, na.rm = TRUE),
         pbottom = quantile(log_wage, 0.5, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE)) %>% 
  ungroup()

bus2023_0 <- bus2023_0 %>% 
  group_by(SBEID) %>%
  mutate(wage_inequality = var(log_wage)) %>% 
  mutate(ptop = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE),
         pmiddle = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.50, na.rm = TRUE),
         pbottom = quantile(log_wage, 0.5, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE)) %>% 
  ungroup()

bus2024_0 <- bus2024_0 %>% 
  group_by(SBEID) %>%
  mutate(wage_inequality = var(log_wage)) %>% 
  mutate(ptop = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE),
         pmiddle = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.50, na.rm = TRUE),
         pbottom = quantile(log_wage, 0.5, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE)) %>% 
  ungroup()

bus2025_0 <- bus2025_0 %>% 
  group_by(SBEID) %>%
  mutate(wage_inequality = var(log_wage)) %>% 
  mutate(ptop = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE),
         pmiddle = quantile(log_wage, 0.9, na.rm = TRUE) - quantile(log_wage, 0.50, na.rm = TRUE),
         pbottom = quantile(log_wage, 0.5, na.rm = TRUE) - quantile(log_wage, 0.10, na.rm = TRUE)) %>% 
  ungroup()


## ---------------------------------------------------------
#Compute number of workers by firm 
bus2021_0 <- bus2021_0 %>% 
  group_by(SBEID) %>% 
  mutate(nworkers = n_distinct(RINPERSOON)) %>% 
  ungroup() 

bus2022_0 <- bus2022_0 %>% 
  group_by(SBEID) %>% 
  mutate(nworkers = n_distinct(RINPERSOON)) %>% 
  ungroup() 

bus2023_0 <- bus2023_0 %>% 
  group_by(SBEID) %>% 
  mutate(nworkers = n_distinct(RINPERSOON)) %>% 
  ungroup() 

bus2024_0 <- bus2024_0 %>% 
  group_by(SBEID) %>% 
  mutate(nworkers = n_distinct(RINPERSOON)) %>% 
  ungroup() 

bus2025_0 <- bus2025_0 %>% 
  group_by(SBEID) %>% 
  mutate(nworkers = n_distinct(RINPERSOON)) %>% 
  ungroup() 


## ---------------------------------------------------------
#Compute number of full-time equivalent workers by firm 
bus2021_0 <- bus2021_0 %>% 
  group_by(SBEID) %>%
  mutate(firm_tot_hours = sum(tot_hours),
         fte = firm_tot_hours / (38*52)) %>% 
  ungroup()


bus2022_0 <- bus2022_0 %>% 
  group_by(SBEID) %>%
  mutate(firm_tot_hours = sum(tot_hours),
         fte = firm_tot_hours / (38*52)) %>% 
  ungroup()

bus2023_0 <- bus2023_0 %>% 
  group_by(SBEID) %>%
  mutate(firm_tot_hours = sum(tot_hours),
         fte = firm_tot_hours / (38*52)) %>% 
  ungroup()

bus2024_0 <- bus2024_0 %>% 
  group_by(SBEID) %>%
  mutate(firm_tot_hours = sum(tot_hours),
         fte = firm_tot_hours / (38*52)) %>% 
  ungroup()

bus2025_0 <- bus2025_0 %>% 
  group_by(SBEID) %>%
  mutate(firm_tot_hours = sum(tot_hours),
         fte = firm_tot_hours / (38*52)) %>% 
  ungroup()


## ---------------------------------------------------------
#Export data 
saveRDS(bus2025_0, file = "H:/Lenn_Thesis/Code/bus2025_0.RDS")
saveRDS(bus2024_0, file = "H:/Lenn_Thesis/Code/bus2024_0.RDS")
saveRDS(bus2023_0, file = "H:/Lenn_Thesis/Code/bus2023_0.RDS")
saveRDS(bus2022_0, file = "H:/Lenn_Thesis/Code/bus2022_0.RDS")
saveRDS(bus2021_0, file = "H:/Lenn_Thesis/Code/bus2021_0.RDS")


## ---------------------------------------------------------
#Import data 
bus2021_0 <- readRDS("H:/Lenn_Thesis/Code/bus2021_0.RDS")
bus2022_0 <- readRDS("H:/Lenn_Thesis/Code/bus2022_0.RDS")
bus2023_0 <- readRDS("H:/Lenn_Thesis/Code/bus2023_0.RDS")
bus2024_0 <- readRDS("H:/Lenn_Thesis/Code/bus2024_0.RDS")
bus2025_0 <- readRDS("H:/Lenn_Thesis/Code/bus2025_0.RDS")


## ---------------------------------------------------------
#Select variables of interest and create year variable 
bus2021_1 <- bus2021_0 %>% 
  rename(be_id = SBEID) %>% 
  select(RINPERSOON, wage_inequality, be_id, nworkers, log_wage, fte, tot_hours, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2021) 

bus2021_1$be_id <- as.numeric(bus2021_1$be_id)

bus2022_1 <- bus2022_0 %>% 
  rename(be_id = SBEID) %>% 
  select(RINPERSOON, wage_inequality, be_id, nworkers, log_wage, fte, tot_hours, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2022) 

bus2022_1$be_id <- as.numeric(bus2022_1$be_id)


bus2023_1 <- bus2023_0 %>% 
  rename(be_id = SBEID) %>% 
  select(RINPERSOON, wage_inequality, be_id, nworkers, log_wage, fte, tot_hours, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2023) 

bus2023_1$be_id <- as.numeric(bus2023_1$be_id)


bus2024_1 <- bus2024_0 %>% 
  rename(be_id = SBEID) %>% 
  select(RINPERSOON, wage_inequality, be_id, nworkers, log_wage, fte, tot_hours, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2024) 

bus2024_1$be_id <- as.numeric(bus2024_1$be_id)


bus2025_1 <- bus2025_0 %>% 
  rename(be_id = SBEID) %>% 
  select(RINPERSOON, wage_inequality, be_id, nworkers, log_wage, fte, tot_hours, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2025) 

bus2025_1$be_id <- as.numeric(bus2025_1$be_id)


## ---------------------------------------------------------
#Load data
hoog2021 <- readRDS("H:/Lenn_Thesis/Code/hoog2021.RDS")
hoog2022 <- readRDS("H:/Lenn_Thesis/Code/hoog2022.RDS")
hoog2023 <- readRDS("H:/Lenn_Thesis/Code/hoog2023.RDS")
hoog2024 <- readRDS("H:/Lenn_Thesis/Code/hoog2024.RDS")


## ---------------------------------------------------------
#Exclude variables that are not needed
hoog2021_1 <- hoog2021 %>% 
  select(-year, -OPLNIVSOI2021AGG4HBmetNIRWO, -GEWICHTHOOGSTEOPL)

hoog2022_1 <- hoog2022 %>% 
  select(-year, -OPLNIVSOI2021AGG4HBmetNIRWO, -GEWICHTHOOGSTEOPL)

hoog2023_1 <- hoog2023 %>% 
  select(-year, -OPLNIVSOI2021AGG4HBmetNIRWO, -GEWICHTHOOGSTEOPL)

hoog2024_1 <- hoog2024 %>% 
  select(-year, -OPLNIVSOI2021AGG4HBmetNIRWO, -GEWICHTHOOGSTEOPL)


## ---------------------------------------------------------
#Merge data sets 
hoog2021_1$RINPERSOON <- as.character(hoog2021_1$RINPERSOON)
hoog2022_1$RINPERSOON <- as.character(hoog2022_1$RINPERSOON)
hoog2023_1$RINPERSOON <- as.character(hoog2023_1$RINPERSOON)
hoog2024_1$RINPERSOON <- as.character(hoog2024_1$RINPERSOON)


bus2021_2 <- bus2021_1 %>% 
  left_join(hoog2021_1, by = "RINPERSOON")

bus2022_2 <- bus2022_1 %>% 
  left_join(hoog2022_1, by = "RINPERSOON")

bus2023_2 <- bus2023_1 %>% 
  left_join(hoog2023_1, by = "RINPERSOON")

bus2024_2 <- bus2024_1 %>% 
  left_join(hoog2024_1, by = "RINPERSOON")


## ---------------------------------------------------------
#Compute the skill composition of firms  
bus2021_2 <- bus2021_2 %>% 
  group_by(be_id) %>% 
  mutate(skill_composition = mean(skill == 1, na.rm = TRUE))

bus2022_2 <- bus2022_2 %>% 
  group_by(be_id) %>% 
  mutate(skill_composition = mean(skill == 1, na.rm = TRUE))

bus2023_2 <- bus2023_2 %>% 
  group_by(be_id) %>% 
  mutate(skill_composition = mean(skill == 1, na.rm = TRUE))

bus2024_2 <- bus2024_2 %>% 
  group_by(be_id) %>% 
  mutate(skill_composition = mean(skill == 1, na.rm = TRUE))

bus2024_2 <- bus2024_2 %>% 
  group_by(be_id) %>% 
  mutate(skill_composition = mean(skill == 1, na.rm = TRUE))


## ---------------------------------------------------------
#Select firm-level variables of interest, create a year variable, and retain one observation per firm 
bus2021_3 <- bus2021_2 %>% 
  select(wage_inequality, be_id, nworkers, skill_composition, fte, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2021)  %>% 
  distinct(be_id, .keep_all = TRUE)

bus2021_3$be_id <- as.numeric(bus2021_3$be_id)

bus2022_3 <- bus2022_2 %>% 
  select(wage_inequality, be_id, nworkers, skill_composition, fte, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2022)  %>% 
  distinct(be_id, .keep_all = TRUE)

bus2022_3$be_id <- as.numeric(bus2022_3$be_id)


bus2023_3 <- bus2023_2 %>% 
  select(wage_inequality, be_id, nworkers, skill_composition, fte, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2023) %>% 
  distinct(be_id, .keep_all = TRUE)

bus2023_3$be_id <- as.numeric(bus2023_3$be_id)


bus2024_3 <- bus2024_2 %>% 
  select(wage_inequality, be_id, nworkers, skill_composition, fte, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2024) %>% 
  distinct(be_id, .keep_all = TRUE)

bus2024_3$be_id <- as.numeric(bus2024_3$be_id)


bus2025_3 <- bus2025_1 %>% 
  select(wage_inequality, be_id, nworkers, fte, ptop, pmiddle, pbottom)%>% 
  mutate(year = 2025) %>% 
  distinct(be_id, .keep_all = TRUE)

bus2025_3$be_id <- as.numeric(bus2025_3$be_id)


## ---------------------------------------------------------
#Convert the data set into a wide format 
d_wide1 <- bind_rows(bus2021_3, bus2022_3, bus2023_3, bus2024_3, bus2025_3) %>% 
  pivot_wider(
    names_from = year,
    values_from = c(wage_inequality, nworkers, skill_composition, fte, ptop, pmiddle, pbottom),
    names_glue = "{.value}_{year}")


## ---------------------------------------------------------
#Load, merge, and export the data 
ICT_Final  <- readRDS("H:/Lenn_Thesis/Code/ICT_Final.RDS")

ICT_Final$be_id <- as.numeric(ICT_Final $be_id)

Firm_Final <- ICT_Final  %>% 
  left_join(d_wide1, by = "be_id")

saveRDS(Firm_Final, file = "H:/Lenn_Thesis/Code/Firm_Final.RDS")


## ---------------------------------------------------------
#Exclude variables that are not needed
hoog2021_2 <- hoog2021 %>% 
  select(-year, -OPLNIVSOI2021AGG4HBmetNIRWO)


## ---------------------------------------------------------
#Exclude variables that are not needed 
bus2021_4 <- bus2021_2 %>% 
  select(-skill)

bus2022_4 <- bus2022_2 %>% 
  select(-skill)

bus2023_4 <- bus2023_2 %>% 
  select(-skill)

bus2024_4 <- bus2024_2 %>% 
  select(-skill)


## ---------------------------------------------------------
#Merge hoog data
hoog2021_2$RINPERSOON <- as.character(hoog2021_2$RINPERSOON)


bus2021_5 <- bus2021_4 %>% 
  left_join(hoog2021_2, by = "RINPERSOON")

bus2022_5 <- bus2022_4 %>% 
  left_join(hoog2021_2, by = "RINPERSOON")

bus2023_5 <- bus2023_4 %>% 
  left_join(hoog2021_2, by = "RINPERSOON")

bus2024_5 <- bus2024_4 %>% 
  left_join(hoog2021_2, by = "RINPERSOON")

bus2025_5 <- bus2025_1 %>% 
  left_join(hoog2021_2, by = "RINPERSOON")


## ---------------------------------------------------------
#Load data
gba2021 <- readRDS("H:/Lenn_Thesis/Code/gba2021.RDS")
gba2022 <- readRDS("H:/Lenn_Thesis/Code/gba2022.RDS")
gba2023 <- readRDS("H:/Lenn_Thesis/Code/gba2023.RDS")
gba2024 <- readRDS("H:/Lenn_Thesis/Code/gba2024.RDS")
gba2025 <- readRDS("H:/Lenn_Thesis/Code/gba2025.RDS")


## ---------------------------------------------------------
#Merge GBA data 
gba2021$RINPERSOON <- as.character(gba2021$RINPERSOON)
gba2022$RINPERSOON <- as.character(gba2022$RINPERSOON)
gba2023$RINPERSOON <- as.character(gba2023$RINPERSOON)
gba2024$RINPERSOON <- as.character(gba2024$RINPERSOON)
gba2025$RINPERSOON <- as.character(gba2025$RINPERSOON)

bus2021_5 <- bus2021_5 %>% 
  left_join(gba2021, by = "RINPERSOON")

bus2022_5 <- bus2022_5 %>% 
  left_join(gba2022, by = "RINPERSOON")

bus2023_5 <- bus2023_5 %>% 
  left_join(gba2023, by = "RINPERSOON")

bus2024_5 <- bus2024_5 %>% 
  left_join(gba2024, by = "RINPERSOON")

bus2025_5 <- bus2025_5 %>% 
  left_join(gba2025, by = "RINPERSOON")


## ---------------------------------------------------------
#Select firm-level variables of interest 
bus2021_5 <- bus2021_5 %>% 
  select(-wage_inequality)

bus2022_5 <- bus2022_5 %>% 
  select(-wage_inequality)

bus2023_5 <- bus2023_5 %>% 
  select(-wage_inequality)

bus2024_5 <- bus2024_5 %>% 
  select(-wage_inequality)

bus2025_5 <- bus2025_5 %>% 
  select(-wage_inequality)


## ---------------------------------------------------------
#Only retain one observation per individual - retained is the main job defined as the job with the most hours 
bus2021_6 <- bus2021_5 %>% 
  group_by(RINPERSOON) %>% 
  slice_max(order_by = tot_hours, n = 1, with_ties = FALSE) %>% 
  ungroup()

bus2022_6 <- bus2022_5 %>% 
  group_by(RINPERSOON) %>% 
  slice_max(order_by = tot_hours, n = 1, with_ties = FALSE) %>% 
  ungroup()

bus2023_6 <- bus2023_5 %>% 
  group_by(RINPERSOON) %>% 
  slice_max(order_by = tot_hours, n = 1, with_ties = FALSE) %>% 
  ungroup()

bus2024_6 <- bus2024_5 %>% 
  group_by(RINPERSOON) %>% 
  slice_max(order_by = tot_hours, n = 1, with_ties = FALSE) %>% 
  ungroup()

bus2025_6 <- bus2025_5 %>% 
  group_by(RINPERSOON) %>% 
  slice_max(order_by = tot_hours, n = 1, with_ties = FALSE) %>% 
  ungroup()


## ---------------------------------------------------------
#Number of individual-firm observations 
bus2021_6 %>% 
  count(n())

bus2022_6 %>% 
  count(n())

bus2023_6 %>% 
  count(n())

bus2024_6 %>% 
  count(n())

bus2025_6 %>% 
  count(n())


## ---------------------------------------------------------
#Convert the data set into a wide format 
individual_1 <- bind_rows(bus2021_6, bus2022_6, bus2023_6, bus2024_6, bus2025_6) %>% 
  pivot_wider(
    id_cols = c(RINPERSOON, be_id, skill, GEWICHTHOOGSTEOPL, GBAGESLACHT), 
    names_from = year,
    values_from = c(log_wage, nworkers, fte, age),
    names_glue = "{.value}_{year}")


## ---------------------------------------------------------
#Load data set and select relevant variables
Firm_Final <- readRDS("H:/Lenn_Thesis/Code/Firm_Final.RDS")

Firm_Final1 <- Firm_Final %>% 
  select(be_id, skill_composition_2021, skill_composition_2022, skill_composition_2023, skill_composition_2024, skill_composition_2025, ai_gebruikt_2021, ai_gebruikt_2022, ai_gebruikt_2023, ai_gebruikt_2024, ai_gebruikt_2025, ai_natural_language_generation_2021, ai_natural_language_generation_2022, ai_natural_language_generation_2023, ai_natural_language_generation_2024, ai_natural_language_generation_2025, ai_machine_learning_2021, ai_machine_learning_2022, ai_machine_learning_2023, ai_machine_learning_2024, ai_machine_learning_2025, ai_productieproces_2021, ai_productieproces_2022, ai_productieproces_2023, ai_productieproces_2024, ai_productieproces_2025, ai_robots_procesautomatisering_2021, ai_robots_procesautomatisering_2022, ai_robots_procesautomatisering_2023, ai_robots_procesautomatisering_2024, ai_robots_procesautomatisering_2025)


## ---------------------------------------------------------
#Merge data sets and export final data set 
Individual_Final <- individual_1 %>% 
  left_join(Firm_Final1, by = "be_id")


## ---------------------------------------------------------
n_distinct(Individual_Final$RINPERSOON)


## ---------------------------------------------------------
#Export data
saveRDS(Individual_Final, file = "H:/Lenn_Thesis/Code/Individual_Final.RDS")

