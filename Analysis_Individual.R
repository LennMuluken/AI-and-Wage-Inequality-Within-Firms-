## ----setup, include=FALSE---------------------------------
#Set a seed
knitr::opts_chunk$set(echo = TRUE)
set.seed(1234)


## ---------------------------------------------------------
#Load packages 
pacman::p_load("tidyverse", "did", "haven", "fixest", "ggplot2", "didimputation")


## ---------------------------------------------------------
#Load data 
d1 <- readRDS("H:/Lenn_Thesis/Code/Individual_Final.RDS")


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
d_aigebruikt %>% 
  group_by(year) %>% 
  summarise(n_rinpersoon = n_distinct(RINPERSOON))

n_distinct(d_aigebruikt$RINPERSOON)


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

d_aigebruikt %>% 
  group_by(year) %>% 
  summarise(n_rinpersoon = n_distinct(RINPERSOON))

d_aigebruikt <- d_aigebruikt %>% 
  group_by(RINPERSOON) %>% 
  mutate(n_firms = n_distinct(beid)) %>% 
  filter(n_firms == 1) %>% 
  ungroup()

d_aigebruikt %>% 
  group_by(year) %>% 
  summarise(n_rinpersoon = n_distinct(RINPERSOON))

d_aigebruikt <- d_aigebruikt %>% 
  group_by(RINPERSOON) %>% 
  filter(n() == 5) %>% 
  ungroup()

d_aigebruikt %>% 
  group_by(year) %>% 
  summarise(n_rinpersoon = n_distinct(RINPERSOON))


## ---------------------------------------------------------
#Create low- and a high-skill data sets 
d_aigebruikt$RINPERSOON <- as.numeric(d_aigebruikt$RINPERSOON)

low_i_d_aigebruikt <- d_aigebruikt %>% 
  filter(skill == 0)

high_i_d_aigebruikt <- d_aigebruikt %>% 
  filter(skill == 1)

n_distinct(low_i_d_aigebruikt$RINPERSOON)


## ---------------------------------------------------------
#Table 1: Number of individuals in adopting firms by adoption cohort 
table1a <- low_i_d_aigebruikt %>% 
  distinct(RINPERSOON, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))

table1b <- high_i_d_aigebruikt %>% 
  distinct(RINPERSOON, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))


## ---------------------------------------------------------
#Figure 1: Share of individuals in adopting firms by year
table2a <- low_i_d_aigebruikt %>% 
  distinct(RINPERSOON, g) %>% 
  crossing(year = 2021:2025) %>% 
  mutate(adopted = ifelse(g != 0 & g <= year, "Adopters", "Non-Adopters")) %>% 
  group_by(year, adopted) %>% 
  summarise(n = n(), .groups = "drop") %>% 
  group_by(year) %>% 
  mutate(share = n / sum(n),
         label = ifelse(adopted == "Adopters", sprintf("%.2f", share), "")) %>% 
  ungroup()

f1 <- ggplot(table2a, aes(x = factor(year), y = share, fill = adopted))+
  geom_col(position = position_stack(reverse = TRUE))+
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    size = 4) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(x = "Year", 
       y = "Share of Low-Skill Workers in AI Adopting Firms",
       fill = "Adoption Status")

ggsave(filename = "low_skill_adoption_share.png",
       plot = f1, 
       width = 8,
       height = 6)


table2b <- high_i_d_aigebruikt %>% 
  distinct(RINPERSOON, g) %>% 
  crossing(year = 2021:2025) %>% 
  mutate(adopted = ifelse(g != 0 & g <= year,  "Adopters", "Non-Adopters")) %>% 
  group_by(year, adopted) %>% 
  summarise(n = n(), .groups = "drop") %>% 
  group_by(year) %>% 
  mutate(share = n / sum(n),
         label = ifelse(adopted == "Adopters", sprintf("%.2f", share), "")) %>% 
  ungroup()

f2 <- ggplot(table2b, aes(x = factor(year), y = share, fill = adopted))+
  geom_col(position = position_stack(reverse = TRUE))+
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    size = 4) +
  guides(fill = guide_legend(reverse = TRUE)) +
  labs(x = "Year", 
       y = "Share of High-Skill Workers in AI Adopting Firms",
       fill = "Adoption Status")

ggsave(filename = "high_skill_adoption_share.png",
       plot = f2, 
       width = 8,
       height = 6)


## ---------------------------------------------------------
#Table 2: Characteristics by adoption status  
table3a <- low_i_d_aigebruikt %>% 
  filter(year == 2021) %>% 
  mutate(adopter_status = if_else(g != 0, "Adopter", "Never-adopter")) %>% 
  group_by(adopter_status) %>% 
  summarise(
    mean_size = mean(nworkers, na.rm = TRUE),
    median_size = median(nworkers, na.rm = TRUE),
    mean_fte = mean(fte, na.rm = TRUE),
    median_fte = median(fte, na.rm = TRUE),
    mean_skill = mean(skillcomposition, na.rm = TRUE),
    median_skill = median(skillcomposition, na.rm = TRUE),
    mean_logwage = mean(logwage, na.rm = TRUE),
    median_logwage = median(logwage, na.rm = TRUE),
    .groups = "drop") 


table3b <- high_i_d_aigebruikt %>% 
  filter(year == 2021) %>% 
  mutate(adopter_status = if_else(g != 0, "Adopter", "Never-adopter")) %>% 
  group_by(adopter_status) %>% 
  summarise(
    mean_size = mean(nworkers, na.rm = TRUE),
    median_size = median(nworkers, na.rm = TRUE),
    mean_fte = mean(fte, na.rm = TRUE),
    median_fte = median(fte, na.rm = TRUE),
    mean_skill = mean(skillcomposition, na.rm = TRUE),
    median_skill = median(skillcomposition, na.rm = TRUE),
    mean_logwage = mean(logwage, na.rm = TRUE),
    median_logwage = median(logwage, na.rm = TRUE),
    .groups = "drop") 


## ---------------------------------------------------------
#Table 3: Pre-treatment characteristics by adoption cohort 
table4a <- low_i_d_aigebruikt %>% 
  mutate(
    pre_adoption = case_when(
      g == 0 ~ 2021,
      TRUE ~ g - 1)) %>% 
  filter(year == pre_adoption) %>% 
  group_by(g) %>% 
  summarise(
    mean_size = mean(nworkers, na.rm = TRUE),
    median_size = median(nworkers, na.rm = TRUE),
    mean_fte = mean(fte, na.rm = TRUE),
    median_fte = median(fte, na.rm = TRUE),
    mean_skill = mean(skillcomposition, na.rm = TRUE),
    median_skill = median(skillcomposition, na.rm = TRUE),
    mean_logwage = mean(logwage, na.rm = TRUE),
    median_logwage = median(logwage, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 


table4b <- high_i_d_aigebruikt %>% 
  mutate(
    pre_adoption = case_when(
      g == 0 ~ 2021,
      TRUE ~ g - 1)) %>% 
  filter(year == pre_adoption) %>% 
  group_by(g) %>% 
  summarise(
    mean_size = mean(nworkers, na.rm = TRUE),
    median_size = median(nworkers, na.rm = TRUE),
    mean_fte = mean(fte, na.rm = TRUE),
    median_fte = median(fte, na.rm = TRUE),
    mean_skill = mean(skillcomposition, na.rm = TRUE),
    median_skill = median(skillcomposition, na.rm = TRUE),
    mean_logwage = mean(logwage, na.rm = TRUE),
    median_logwage = median(logwage, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 


## ---------------------------------------------------------
#Figure 2: Plot average yearly log wage for low- and high-skill workers 

table5a <- low_i_d_aigebruikt %>% 
  group_by(year) %>% 
  summarise(mean_logwage = mean(logwage, na.rm = TRUE))

table5b <- high_i_d_aigebruikt %>% 
  group_by(year) %>% 
  summarise(mean_logwage = mean(logwage, na.rm = TRUE))

table5c <- bind_rows(table5a %>%  mutate(skill_group = "Low-Skill Workers"),
                     table5b %>%  mutate(skill_group = "High-Skill Workers"))


f3 <- ggplot(table5c, aes(x = year, y = mean_logwage, colour = as.factor(skill_group), group = skill_group))+
  geom_line()+
  geom_point()+ 
  labs(
    x = "Year",
    y = "Average Log Wage",
    color = "Skill Group")

ggsave(filename = "average_wage.png",
       plot = f3, 
       width = 8,
       height = 6)


## ---------------------------------------------------------
#Figure 3: Plot average yearly log wage by adoption cohort 
table6a <- low_i_d_aigebruikt %>% 
  group_by(year, g) %>% 
  summarise(
    mean_logwage = mean(logwage, na.rm = TRUE),
    n_individuals = n_distinct(RINPERSOON),
    .groups = "drop")

f4 <- ggplot(table6a, aes(x = year, y = mean_logwage, colour = as.factor(g), group = g))+
  geom_line()+
  geom_point()+ 
  labs(
     x = "Year",
    y = "Average Log Wage of Low-Skill Workers",
    color = "Adoption Cohort")

ggsave(filename = "low_skill_wage_adiption_cohort.png",
       plot = f4, 
       width = 8,
       height = 6)


table6b <- high_i_d_aigebruikt %>% 
  group_by(year, g) %>% 
  summarise(
    mean_logwage = mean(logwage, na.rm = TRUE),
    n_individuals = n_distinct(RINPERSOON),
    .groups = "drop")

f5 <- ggplot(table6b, aes(x = year, y = mean_logwage, colour = as.factor(g), group = g))+
  geom_line()+
  geom_point()+ 
  labs(
    x = "Year",
    y = "Average Log Wage of High-Skill Workers",
    color = "Adoption Cohort")

ggsave(filename = "high_skill_wage_adiption_cohort.png",
       plot = f5, 
       width = 8,
       height = 6)


## ---------------------------------------------------------
d_aigebruikt <- d_aigebruikt %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD
low_i_gebruikt <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = low_i_d_aigebruikt,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(low_i_gebruikt)

low_i_gebruikt_dynamic <- aggte(low_i_gebruikt, type = "dynamic")
summary(low_i_gebruikt_dynamic)

f6 <- ggdid(low_i_gebruikt)

ggsave(filename = "did_low_skill.png",
       plot = f6, 
       width = 8,
       height = 6)


base_wage_low <- low_i_d_aigebruikt %>% 
  filter(g > 0, year < g) %>% 
  summarise(mean_wage = mean(logwage, na.rm = T)) 

(low_i_gebruikt_dynamic$overall.att/base_wage_low$mean_wage)*100


high_i_gebruikt <- att_gt(
  yname = "logwage",
  tname = "year",
  idname = "RINPERSOON",
  gname = "g",
  xformla = ~ nworkers + fte + skillcomposition + GBAGESLACHT + age + age^2,
  data = high_i_d_aigebruikt,
  panel = T,
  control_group = "nevertreated", 
  clustervars = "RINPERSOON",
  weightsname = "GEWICHTHOOGSTEOPL",
  bstrap = T)

summary(high_i_gebruikt)

high_i_gebruikt_dynamic <- aggte(high_i_gebruikt, type = "dynamic")
summary(high_i_gebruikt_dynamic)

f7 <- ggdid(high_i_gebruikt)

ggsave(filename = "did_high_skill.png",
       plot = f7, 
       width = 8,
       height = 6)


base_wage_high <- high_i_d_aigebruikt %>% 
  filter(g > 0, year < g) %>% 
  summarise(mean_wage = mean(logwage, na.rm = T)) 

(high_i_gebruikt_dynamic$overall.att/base_wage_high$mean_wage)*100


z_statistic_skill <- (low_i_gebruikt_dynamic$overall.att - high_i_gebruikt_dynamic$overall.att) / sqrt(low_i_gebruikt_dynamic$overall.se^2 + high_i_gebruikt_dynamic$overall.se^2)

2*pnorm(-abs(z_statistic_skill))



low_i_d_aigebruikt %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(RINPERSOON))

high_i_d_aigebruikt %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(RINPERSOON))


## ---------------------------------------------------------
#Plot subsample estimates and the difference between estimates 
low_i_gebruikt_dynamic$overall.att
high_i_gebruikt_dynamic$overall.att
low_i_gebruikt_dynamic$overall.se
high_i_gebruikt_dynamic$overall.se

plot_skill_subsample <- data.frame(
  group = c("Low Skill", "High Skill"),
  estimate = c(-0.006149524, -0.01445972),
  se = c(0.001962537, 0.00655847))

plot_skill_subsample$ci_low <- plot_skill_subsample$estimate - 1.96 * plot_skill_subsample$se
plot_skill_subsample$ci_high <- plot_skill_subsample$estimate + 1.96 * plot_skill_subsample$se

z_r <- (plot_skill_subsample$estimate[1] - plot_skill_subsample$estimate[2]) / sqrt(plot_skill_subsample$se[1]^2 + plot_skill_subsample$se[2]^2)
p_r <- 2 * (1 - pnorm(abs(z_r)))


plot_skill_est <- plot_skill_subsample$estimate[1] - plot_skill_subsample$estimate[2]
plot_skill_se <- sqrt(plot_skill_subsample$se[1]^2 + plot_skill_subsample$se[2]^2)

ci_plot_skill_low <- plot_skill_est - 1.96 * plot_skill_se
ci_plot_skill_high <- plot_skill_est + 1.96 * plot_skill_se

plot_skill_diff <- data.frame(group = "Difference",
                        estimate = plot_skill_est,
                        ci_low = ci_plot_skill_low,
                        ci_high = ci_plot_skill_high)

plot_skill_all <- rbind(
  plot_skill_subsample[, c("group", "estimate", "ci_low", "ci_high")],
  plot_skill_diff)



f8 <- ggplot(plot_skill_all, aes(x = group, y = estimate))+
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.7)+
  geom_pointrange(
    aes(ymin = ci_low, ymax = ci_high),
    size = 0.9,
    linewidth = 0.8)+
  labs(
    x = NULL,
    y = "Estimate")+
  theme_minimal(base_size = 13) + 
  theme(
  panel.grid.minor = element_blank(),
  axis.text.x = element_text(size = 12))


ggsave(filename = "difference_individual.png",
       plot = f8, 
       width = 8,
       height = 6)

