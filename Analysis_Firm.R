## ----setup, include=FALSE---------------------------------
#Set a seed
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
#Number of firms 
d_aigebruikt %>% 
  count(n_distinct(beid))


## ---------------------------------------------------------
#Table 1: Number of firms by adoption cohort 
table1a <- d_aigebruikt %>% 
  distinct(beid, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))


## ---------------------------------------------------------
#Figure 1: Share of adopting firms by year
table2a <- d_aigebruikt %>% 
  distinct(beid, g) %>% 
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
       y = "Share of AI Adopting Firms",
       fill = "Adoption Status")


ggsave(filename = "adoption_share.png",
       plot = f1, 
       width = 8,
       height = 6)


## ---------------------------------------------------------
#Table 2: Firm characteristics by adoption status  
table3a <- d_aigebruikt %>% 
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
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    median_wageineq = median(wageinequality, na.rm = TRUE),
    .groups = "drop") 

sector_shares_a <- d_aigebruikt %>% 
  filter(year == 2021) %>% 
  mutate(adopter_status = if_else(g != 0, "Adopter", "Never-adopter")) %>% 
  group_by(sbidigit1, adopter_status) %>% 
  summarise(n = n(), .groups = "drop") %>% 
  group_by(sbidigit1) %>% 
  mutate(share = n / sum(n)) %>% 
  ungroup() %>% 
  select(sbidigit1, adopter_status, share) %>% 
  pivot_wider(
    names_from = sbidigit1,
    values_from = share,
    names_prefix = "share_",
    values_fill = 0)%>% 
  select(-share_)

table3a <- table3a %>% 
  left_join(sector_shares_a, by = "adopter_status") %>% 
  mutate(across(where(is.numeric), ~ round(.x, 2)))

table3a <- table3a %>% 
  rename(Industry = share_C,
         Energy_Water_Waste = "share_D-E",
         Construction = share_F,
         Wholesale = share_G,
         Transport_Storage = share_H,
         Accomodation_Food = share_I,
         ICT = share_J,
         Finance = share_K,
         Real_Estate = share_L,
         Consulting_Research = share_M,
         Rental = share_N,
         Health_Welfare = share_Q)


## ---------------------------------------------------------
#Table 3: Pre-treatment firm characteristics by adoption cohort 
table4a <- d_aigebruikt %>% 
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
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    median_wageineq = median(wageinequality, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 


## ---------------------------------------------------------
#Figure 2: Sector share of adopters in each year 
table5a <- d_aigebruikt %>% 
  filter(!is.na(sbidigit1), sbidigit1 != "") %>% 
  group_by(sbidigit1, year) %>% 
  summarise(
    share_ai = round(mean(ai_var == 1, na.rm = TRUE), 2),
    n = n(),
    .groups = "drop") %>% 
  pivot_wider(
    id_cols = year,
    names_from = sbidigit1,
    values_from = share_ai) %>% 
  arrange(year) 
  

table5b <- d_aigebruikt %>% 
  filter(!is.na(sbidigit1), sbidigit1 != "") %>% 
  group_by(sbidigit1, year) %>% 
  summarise(share_ai = mean(ai_var == 1, na.rm = TRUE),
            .groups = "drop")



table5b <- table5b %>% 
  mutate(
    sbidigit1 = recode(
      sbidigit1,
      "C" = "Industry", 
      "D-E" = "Energy, Water & Waste",
      "F" = "Construction",
      "G" = "Wholesale",
      "H" = "Transportation & Storage",
      "I" = "Accomodation & Food",
      "J" = "ICT",
      "K" = "Finance",
      "L" = "Real Estate",
      "M" = "Consulting & Research",
      "N" = "Rental",
      "Q" = "Health & Welfare"))

f2 <- ggplot(table5b, aes(x = year, y = share_ai, color = sbidigit1, group = sbidigit1)) +
  geom_line(size = 1.2) + 
  geom_point(size = 2) + 
  labs(
    x = "Year",
    y = "Share of AI Adopting Firms",
    color = "Sector") + 
  theme_minimal()

ggsave(filename = "sector_adoption_share.png",
       plot = f2, 
       width = 8,
       height = 6)



## ---------------------------------------------------------
#Figure 3: Plot average yearly within-firm wage inequality by adoption cohort 
table6a <- d_aigebruikt %>% 
  group_by(year, g) %>% 
  summarise(
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    n_firms = n_distinct(beid),
    .groups = "drop")

f3 <- ggplot(table6a, aes(x = year, y = mean_wageineq, colour = as.factor(g), group = g))+
  geom_line()+
  geom_point()+ 
  labs(
    x = "Year",
    y = "Average Within-Firm Wage Inequality",
    color = "Adoption Cohort")

ggsave(filename = "inequality_adoption_cohort.png",
       plot = f3, 
       width = 8,
       height = 6)

d_aigebruikt %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(beid))


## ---------------------------------------------------------
d_aigebruikt <- d_aigebruikt %>% 
  mutate(nworkers = log(nworkers))


## ---------------------------------------------------------
#Staggered DiD  
gebruikt <- att_gt(
  yname = "wageinequality",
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

summary(gebruikt)

gebruikt_dynamic <- aggte(gebruikt, type = "dynamic")
summary(gebruikt_dynamic)

f4 <- ggdid(gebruikt)

ggsave(filename = "did_main.png",
       plot = f4, 
       width = 8,
       height = 6)


base_var <- d_aigebruikt %>% 
  filter(g > 0, year < g) %>% 
  summarise(mean_var = mean(wageinequality, na.rm = T)) 


(gebruikt_dynamic$overall.att/base_var$mean_var)*100	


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
#Descriptives - Unionization 
#Table 1: Number of firms by adoption cohort 
table_u1l <- d_uni_low %>% 
  distinct(beid, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))

table_u1h <- d_uni_high %>% 
  distinct(beid, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))


## ---------------------------------------------------------
#Table 2: Pre-treatment firm characteristics by adoption cohort 
table_u2l <- d_uni_low %>% 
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
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    median_wageineq = median(wageinequality, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 

table_u2h <- d_uni_high %>% 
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
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    median_wageineq = median(wageinequality, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 


## ---------------------------------------------------------
#Staggered DiD - Unionization 
uni_low <- att_gt(
  yname = "wageinequality",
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

summary(uni_low)

uni_low_dynamic <- aggte(uni_low, type = "dynamic")
summary(uni_low_dynamic)

ggdid(uni_low)



uni_high <- att_gt(
  yname = "wageinequality",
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

summary(uni_high)

uni_high_dynamic <- aggte(uni_high, type = "dynamic")
summary(uni_high_dynamic)

ggdid(uni_high)

d_uni_low %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(beid))

d_uni_high %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(beid))


## ---------------------------------------------------------
#Plot subsample estimates and the difference between estimates 
uni_low_dynamic$overall.att
uni_high_dynamic$overall.att
uni_low_dynamic$overall.se
uni_high_dynamic$overall.se

plot_unionization_subsample <- data.frame(
  group = c("Low Unionization", "High Unionization"),
  estimate = c(-0.002820834, 0.00122895),
  se = c(0.004678446, 0.002766511))

plot_unionization_subsample$ci_low <- plot_unionization_subsample$estimate - 1.96 * plot_unionization_subsample$se
plot_unionization_subsample$ci_high <- plot_unionization_subsample$estimate + 1.96 * plot_unionization_subsample$se

u <- (plot_unionization_subsample$estimate[1] - plot_unionization_subsample$estimate[2]) / sqrt(plot_unionization_subsample$se[1]^2 + plot_unionization_subsample$se[2]^2)
p_u <- 2 * (1 - pnorm(abs(u)))


plot_unionization_est <- plot_unionization_subsample$estimate[1] - plot_unionization_subsample$estimate[2]
plot_unionization_se <- sqrt(plot_unionization_subsample$se[1]^2 + plot_unionization_subsample$se[2]^2)

ci_plot_unionization_low <- plot_unionization_est - 1.96 * plot_unionization_se
ci_plot_unionization_high <- plot_unionization_est + 1.96 * plot_unionization_se

plot_unionization_diff <- data.frame(group = "Difference",
                        estimate = plot_unionization_est,
                        ci_low = ci_plot_unionization_low,
                        ci_high = ci_plot_unionization_high)

plot_unionization_all <- rbind(
  plot_unionization_subsample[, c("group", "estimate", "ci_low", "ci_high")],
  plot_unionization_diff)



f5 <- ggplot(plot_unionization_all, aes(x = group, y = estimate))+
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


ggsave(filename = "unionization.png",
       plot = f5, 
       width = 8,
       height = 6)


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
#Descriptives - Inequality Regime 
#Table 1: Number of firms by adoption cohort 
table_r1l <- d_reg_low %>% 
  distinct(beid, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))

table_r1h <- d_reg_high %>% 
  distinct(beid, g) %>% 
  count(g, name = "number") %>% 
  mutate(g = factor(g, levels = c(2022, 2023, 2024, 2025, 0))) %>% 
  arrange(g) %>% 
  mutate(
    cum_number = cumsum(ifelse(g == 0, 0, number)),
    cum_number = ifelse(g == 0, number, cum_number))


## ---------------------------------------------------------
#Table 2: Pre-treatment firm characteristics by adoption cohort 
table_r2l <- d_reg_high %>% 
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
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    median_wageineq = median(wageinequality, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 

table_r2h <- d_reg_high %>% 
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
    mean_wageineq = mean(wageinequality, na.rm = TRUE),
    median_wageineq = median(wageinequality, na.rm = TRUE),
    .groups = "drop") %>% 
  arrange(factor(g, levels = c(2021, 2022, 2023, 2024, 2025, 0))) 


## ---------------------------------------------------------
#Staggered DiD - Inequality Regime 
reg_low <- att_gt(
  yname = "wageinequality",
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

summary(reg_low)

reg_low_dynamic <- aggte(reg_low, type = "dynamic")
summary(reg_low_dynamic)

ggdid(reg_low)



reg_high <- att_gt(
  yname = "wageinequality",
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

summary(reg_high)

reg_high_dynamic <- aggte(reg_high, type = "dynamic")
summary(reg_high_dynamic)

ggdid(reg_high)

d_reg_low %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(beid))

d_reg_high %>% 
  group_by(g) %>% 
  summarise(
    n_beid = n_distinct(beid))


## ---------------------------------------------------------
#Plot subsample estimates and the difference between estimates
reg_low_dynamic$overall.att
reg_high_dynamic$overall.att
reg_low_dynamic$overall.se
reg_high_dynamic$overall.se

plot_regime_subsample <- data.frame(
  group = c("Low Inequality", "High Inequality"),
  estimate = c(-0.002166307, 0.003492268),
  se = c(0.001377057, 0.005258741))

plot_regime_subsample$ci_low <- plot_regime_subsample$estimate - 1.96 * plot_regime_subsample$se
plot_regime_subsample$ci_high <- plot_regime_subsample$estimate + 1.96 * plot_regime_subsample$se

r <- (plot_regime_subsample$estimate[1] - plot_regime_subsample$estimate[2]) / sqrt(plot_regime_subsample$se[1]^2 + plot_regime_subsample$se[2]^2)
p_r <- 2 * (1 - pnorm(abs(r)))


plot_regime_est <- plot_regime_subsample$estimate[1] - plot_regime_subsample$estimate[2]
plot_regime_se <- sqrt(plot_regime_subsample$se[1]^2 + plot_regime_subsample$se[2]^2)

ci_plot_regime_low <- plot_regime_est - 1.96 * plot_regime_se
ci_plot_regime_high <- plot_regime_est + 1.96 * plot_regime_se

plot_regime_diff <- data.frame(group = "Difference",
                        estimate = plot_regime_est,
                        ci_low = ci_plot_regime_low,
                        ci_high = ci_plot_regime_high)

plot_regime_all <- rbind(
  plot_regime_subsample[, c("group", "estimate", "ci_low", "ci_high")],
  plot_regime_diff)



f6 <- ggplot(plot_regime_all, aes(x = group, y = estimate))+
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


ggsave(filename = "baseline_inequality.png",
       plot = f6, 
       width = 8,
       height = 6)

