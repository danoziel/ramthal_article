# PAPER CODE ----

library(dplyr)
library(tidyr)
library(tidyverse)
library(readxl)


#===============================================================================
#  SUMMARY STATISTICS  ----
#===============================================================================
# 
# Summary statistics appear several times in the paper:
#  (o)  Section - Regional Agricultural Practices
#  (o)  Figure - Drip irrigation and water source 2016–2022
#  (o)  Appendix Table - Crop Cultivation Area and Adoption Rates
# ______________________________________________________________________________
#
# (o) Section: Regional Agricultural Practices                            ----
#     ........................................
# Input Data Frames: df_summaries

# # Objects in "df_summaries":
# acres_per_hh_season  | Ave. acre land cultivated per hh in Rabi and Kharif
# CROP_season_land_pct_AND_hh_grow_pct | % of season cultivated area and % of households growing per crop
# GCA_share_by_crop    | % of gross cultivated area by crop category
# pct_hh_target_crops  | % of households growing "target crops"
# drip_OR_flood_irrigation_hh_share    | % Households using flood or drip irrigation
# water_source_hh_share | Water source for irrigation (% Households)
# asset_own_hh_share    | Households owning assets (% Households)
# farming_incom         | Average annual household agricultural income: per HH and per acre (Rs.)
# income_source_type    | Farms relying exclusively on agricultural revenue OR depending on off-farm income
# HH_total_incom        | Average total annual household income (Rs.)

# # Combine the results
library(tibble)

df_summaries <- lst(
  df_summary1_acres_per_hh_season,
  df_summary4_CROP_season_land_pct_AND_hh_grow_pct,
  df_summary2_GCA_share_by_crop,
  df_summary3_pct_hh_target_crops,
  df_summary5_drip_OR_flood_irrigation_hh_share,
  df_summary6_water_source_hh_share,
  df_summary7_asset_own_hh_share,
  df_summary8_farming_incom,
  df_summary9_income_source_type,
  df_summary10_HH_total_incom
)

names(df_summaries) <- sub("^df_summary[0-9]+_", "", names(df_summaries))


# --- Print results table ----
print(df_summaries)


#===============================================================================
# (o) Figure: Drip irrigation and water source [2016–2022]                ----
#     ....................................................
# Input Data Frames: drip_water_source_DFs

# # # Objects in "drip_water_source_DFs":
# # Percentage of households in which infrastructure has been installed
# # Percentage of farmers who stated that they are part of the Ramatel project
# # % of drip users 2021-22
# # % of floode users 2021-22
# # Percentage of area irrigated via drip irrigation and size of the area (in acres)
# # Water source
# # Use Drip at Least Once
# # Percentage Of Drip Adopters
# # Cumulative percent of adopters by year
# # Percentage of NEW adopters by year
# # Average years of use for drip irrigation

# --- Print results table ----
print(drip_water_source_DFs)


#===============================================================================
# (o) Appendix Table: Crop Cultivation Area and Adoption Rates            ----
#     ........................................................
# Input Data Frames: crop_summary_Paper

# Table:  Crop acre land table by groups
crop_acre_summary <- crop_summary_Paper %>% select(Crop, starts_with("mean_acre_"))

# Table: Crop Percentage of growers by groups
crop_pct_summary <- crop_summary_Paper %>% select(Crop, starts_with("pct_growers_"))

# --- Print results table ----

print(crop_acre_summary)
print(crop_pct_summary)
print(crop_summary_Paper)


#===============================================================================
#  CHAPTER: BALANCE TESTS                                                          ----
# ..............................................................................

##  Analysis: t-tests by treatment group
# Input Data Frames: df_for_ttest

library(rstatix)

tbl_t1 <- df_for_ttest  %>%
  group_by(vars) %>%
  do(tidy(t.test(val_bl ~ in_project, data = .))) %>% ungroup() %>% 
  mutate(across(c(estimate2, estimate1, p.value), ~ round(., 3))) %>% 
  select(vars,estimate2,estimate1, p.value) %>% 
  rename(In = estimate2 ,Out = estimate1) 

tbl_t2 <- 
  df_for_ttest  %>%  filter(cardinal_direction == "south" ) %>% 
  group_by(vars) %>%
  do(tidy(t.test(val_bl ~ in_project, data = .))) %>% ungroup() %>% 
  mutate(across(c(estimate2, estimate1, p.value), ~ round(., 3))) %>% 
  select(vars, estimate2,estimate1, p.value) %>% 
  rename(In_south = estimate2 ,Out_south = estimate1, p_south=p.value ) 

t_test_table <-  tbl_t1 %>% full_join(tbl_t2)

# --- Print results table ----
print(t_test_table)


#===============================================================================
#  CHAPTER: IMPACT ESTIMATION                                                     ####
#===============================================================================
library(dplyr)
library(purrr)

library(tidyr)
##  Environment Setup:
##  Data preparation, regression estimation and table export
##..............................................................................
# (1) Building Dataframe for Regression Analysis [df_reg_22] ----
#
# Merging outcome variables and control variables 
# into a dataset for analysis at the household level
# Input Data Frames: Impact_Agriculture | Impact_Economic | df_assets | 
#                    Impact_Social | df_drip_17_22 | 
#                    df_drip_land_and_water_source | rmtl_cntrl_vars

df_reg_22 <- 
  bind_rows(
    Impact_Agriculture,
    Impact_Economic, df_assets,
    Impact_Social,
    df_drip_17_22, df_drip_land_and_water_source
  ) %>%
  left_join(rmtl_cntrl_vars)

##..............................................................................

# (2) Econometric Specifications                             ----
#
# fml_bl: Regress baseline outcome on treatment indicator.
# fml_a:  Regress endline outcome on treatment indicator without controls.
# fml_b:  ANCOVA model: regress endline outcome on treatment, controlling for baseline outcome and household covariates.
# fml_c:  Spatial RDD model: regress endline outcome on treatment, boundary distance, interaction, baseline outcome, and household covariates.

fml_bl <- val_bl ~ in_project
fml_a <- val_22 ~ in_project
fml_b <- val_22 ~ in_project + val_bl + hh_head_age + hh_head_gender + hh_head_edu_level + total_acre16 + housing_str321 + job_income_sourceS + govPnsin_scheme + rent_property+ livestock_dairy + Bullock + Tractor + Plough +Thresher + Seed_drill + Motorcycle + Fridge
fml_c <- val_22 ~ in_project + dist_Km_boundary + in_project * dist_Km_boundary + val_bl + hh_head_age + hh_head_gender + hh_head_edu_level + total_acre16 + housing_str321 + job_income_sourceS + govPnsin_scheme + rent_property+ livestock_dairy + Bullock + Tractor + Plough +Thresher + Seed_drill + Motorcycle + Fridge

# Model grouping lists for mapping functions
formula_BL <- list(model_BL = fml_bl)
formulas_all <- list(model_a1 = fml_a, model_b1 = fml_b)
formulas_south <- list(model_b2 = fml_b, model_c2 = fml_c)

##..............................................................................

# (3) Functions for regression formulas                      ---- 
library(broom)

# A. Baseline Model Estimation (Full Sample)
#  Compute control group baseline means by outcome variable in wide format.
Intercept_bl <- 
  df_reg_22 %>% filter(in_project==0) %>% group_by(vars) %>% summarise(Mean = mean(val_bl,na.rm=T)) %>% pivot_wider (names_from = "vars", values_from = "Mean") %>% mutate(metric="(Intercept)", model_name="Model_BL") %>% select(model_name, metric,everything() ) 

# Fit baseline models across outcomes, extract treatment coefficients and fit statistics.
final_table_bl <-
  map_dfr(formula_BL, function(fml) {
    df_reg_22 %>% 
      group_by(vars) %>% 
      summarise(
        m = list(lm(fml, data = pick(everything()))),
        c = list(tidy(m[[1]]) %>% filter(term == "in_project") %>% select(estimate, std.error, p.value)),
        s = list(glance(m[[1]]) %>% select(nobs, r.squared)),
        .groups = "drop"
      ) %>% 
      unnest(c(c, s))
  }, .id = "model_name") %>% 
  select(-m) %>% 
  pivot_longer(c(estimate, std.error, p.value, nobs, r.squared), names_to = "metric") %>% 
  pivot_wider(names_from = vars, values_from = value) 

# B. Endline Model Estimation | Full Sample (Model A and B)
# Compute control group endline means by outcome variable for full sample.
control_mean <- 
  df_reg_22 %>% filter(in_project==0) %>% group_by(vars) %>% summarise(Mean = mean(val_22,na.rm=T)) %>% pivot_wider (names_from = "vars", values_from = "Mean") %>% mutate(model_name="Model_A1",metric="control_mean") %>% select(model_name, metric,everything() ) 

# Fit unadjusted and ANCOVA models across outcomes and reshape extracted metrics to wide format.
final_table <- 
  map_dfr(formulas_all, function(fml) {
    df_reg_22 %>% 
      group_by(vars) %>% 
      summarise(
        m = list(lm(fml, data = pick(everything()))),
        c = list(tidy(m[[1]]) %>% filter(term == "in_project") %>% select(estimate, std.error, p.value)),
        s = list(glance(m[[1]]) %>% select(nobs, r.squared)),
        .groups = "drop"
      ) %>% 
      unnest(c(c, s))
  }, .id = "model_name") %>% 
  select(-m) %>% 
  pivot_longer(c(estimate, std.error, p.value, nobs, r.squared), names_to = "metric") %>% 
  pivot_wider(names_from = vars, values_from = value) 

# C. Endline Model Estimation | Southern Boundary Sample
#  Restricted to within 1.5 Km of the boundar (Model B and C)
df_reg_22_south <- 
  df_reg_22 %>% 
  mutate(dist_Km_boundary=ifelse(dist_to_boundary_m > 1600, NA,dist_Km_boundary)
  ) %>% filter(cardinal_direction =="south")

# Compute control group endline means across outcomes for the restricted southern sample.
control_mean_south <- 
  df_reg_22_south %>% filter(in_project==0) %>% group_by(vars) %>% summarise(Mean = mean(val_22,na.rm=T)) %>% pivot_wider (names_from = "vars", values_from = "Mean") %>% mutate(model_name="Model_A2",metric="control_mean") %>% select(model_name, metric,everything() )

# Fit ANCOVA and spatial discontinuity models on the southern sample and reshape extracted metrics to wide format.
final_table_south <- 
  map_dfr(formulas_south, function(fml) {
    df_reg_22_south %>% 
      group_by(vars) %>% 
      summarise(
        m = list(lm(fml, data = pick(everything()))),
        c = list(tidy(m[[1]]) %>% filter(term == "in_project") %>% select(estimate, std.error, p.value)),
        s = list(glance(m[[1]]) %>% select(nobs, r.squared)),
        .groups = "drop"
      ) %>% 
      unnest(c(c, s))
  }, .id = "model_name") %>% 
  select(-m) %>% 
  pivot_longer(c(estimate, std.error, p.value, nobs, r.squared), names_to = "metric") %>% 
  pivot_wider(names_from = vars, values_from = value) 

# D. Output Table Compilation
#    Combine all results into a single output table
table_results <- Intercept_bl |> rbind(final_table_bl) |> 
  rbind(control_mean) |> rbind(final_table) |> 
  rbind(control_mean_south) |> rbind(final_table_south)

# Split final results by module

#### Agricultural Outcomes
####
table_agri   <- table_results %>% select(model_name, metric, any_of(unique(Impact_Agriculture$vars)))

# --- Print results table: Agricultural Outcomes   ----
print(table_agri)


####  Income Effects
####
table_economic <- table_results %>% 
  select(model_name, metric, any_of(unique(Impact_Economic$vars))) %>% 
  rename(
    Farming_income_HH    = Farming_income ,
    Input_irrigation     = input_irrigation,
    Input_labor          = input_labor,
    Input_mechanization  = input_mechanization,
    External_support     = k_income_assistance,
    Off_Farm_earnings    = k_income_independent,
    Total_days           = labor_days_total,
    Farming_income_acre  = revenue_per_acre)

# --- Print results table: Income Effects          ----
print(table_economic)


#### Ownership of Assets 
####
table_assets <- table_results %>% select(model_name, metric, any_of(unique(df_assets$vars)))

# --- Print results table: Ownership of Assets     ----
print(table_assets)


####  Education and Migration
####
table_social <- table_results %>% 
  select(model_name, metric, any_of(unique(Impact_Social$vars))) %>% 
  rename(
    `Household literacy`        = literacy_rates,
    `2nd generation education`  = edu_gen2,
    `Private school enrollment` = private_school,
    `Seasonal migration`        = migrants_work_seasonal,
    `Permanent migration`       = migrants_work_permanent,
    `Off-farm work`             = offFarm_work_pct,
    `Female off-farm work`      = woman_offFarmwork_pct)

# --- Print results table: Education and Migration ----
print(table_social)


####  Socio-political point of view Questions

df_socioeconomic_stance_22  <- list(
  setNames(H1,c(attr(df_social_views_22$h1, "label"), "Freq")),
  setNames(H2,c(attr(df_social_views_22$h2, "label"), "Freq")),
  setNames(H3,c(attr(df_social_views_22$h3, "label"), "Freq")),
  setNames(H4,c(attr(df_social_views_22$h4, "label"), "Freq")),
  H18_H23)


# --- Print results table: Socio-political point of view Questions ----
print(df_socioeconomic_stance_22)


#  Drip Irrigation Utilization 
# .............................

####  Drip Adoption  
####
table_drip_17_22 <- table_results %>% select(model_name, metric, any_of(unique(df_drip_17_22$vars)))


####  Drip Irrigated Land and Water Source  .....................................
####
table_drip_land_and_water_source <- table_results %>% 
  select(model_name, metric, any_of(unique(df_drip_land_and_water_source$vars))) %>% 
  rename(
    `Water source: Other than Ramthal`                   = any_source,
    `Land under drip-irrigation: Acre`                   = drip_acre,
    `Land under drip-irrigation: % of the cultivated land` = drip_pct,
    `Water source: Gov. System (Ramthal)`                = source_ramthal)

# --- Print results table: Drip Irrigation Utilization ----
print(table_drip_17_22)
print(table_drip_land_and_water_source)


#===============================================================================
# CHAPTER: COST-BENEFIT ANALYSIS                                                      ----
#============================================================================
# Input Data Frames: df_land_holding | hh_2022 | Impact_Economic | 
#                    rmtl_cntrl_vars | irrigation_BL_to_22 |table_drip_17_22

library(dplyr)
library(broom)
library(purrr)
library(tibble)

# (1) Core Parameters              ----

discount_rate <- 0.05
time_horizon  <- 20
years         <- 1:time_horizon

# Project capital expenditure per acre
capex_total       <- 7861100000
total_project_hh  <- 15000

mean_land_holding <- df_land_holding |> left_join(hh_2022) |> filter(in_project == 1) |> 
  summarise(mean(val_22, na.rm = TRUE)) |> pull()|> round(7)

capex_per_acre    <- capex_total / (total_project_hh * mean_land_holding)

# Discount factors across time horizon (t = 1 to 20)
discount_factors <- 1 / ((1 + discount_rate)^years)


# (2) Extract Empirical Inputs from Survey Data & Regression Models ----

# 2a. Regression estimation of overall project effect (INR/acre)
df_profit_acre <- Impact_Economic |> filter(vars == "revenue_per_acre") |> 
  left_join(rmtl_cntrl_vars |> select(hh_id, in_project))
m1 <- lm(val_22 ~ in_project, data = df_profit_acre )
m1_tidy <- tidy(m1, conf.int = TRUE, conf.level = 0.95)

# Reference farming profit outside project area (control group mean)
profit_out <- m1_tidy$estimate[m1_tidy$term == "(Intercept)"] * 1000

# 2b. Regression estimation of Project's drip effect
farm_project_activities <- Impact_Economic |>
  left_join(rmtl_cntrl_vars |> select(hh_id, in_project)) |>
  left_join(irrigation_BL_to_22 |> select(hh_id, drip_use_2022)) |> 
  filter(vars == "revenue_per_acre", in_project == 1)
m2 <- lm(val_22 ~ drip_use_2022, data = farm_project_activities )
m2_tidy <- tidy(m2, conf.int = TRUE, conf.level = 0.95)

# In-project mean profits (INR/acre)
profit_drip_coef <- m2_tidy$estimate[m2_tidy$term == "drip_use_2022"] * 1000
profit_in_no_drip <- m2_tidy$estimate[m2_tidy$term == "(Intercept)"] * 1000
profit_in_drip <- profit_in_no_drip + profit_drip_coef

# (3) CBA Helper Functions         ----

# Annual incremental profit calculated from adoption rate
calc_inc_profit <- function(adoption_rate) {
  (adoption_rate * profit_in_drip + (1 - adoption_rate) * profit_in_no_drip) - profit_out
}

# Net Present Value across a cash flow vector (t = 0 to t = n)
calc_npv <- function(cf, r) {
  t <- 0:(length(cf) - 1)
  sum(cf / ((1 + r)^t))
}

# Internal Rate of Return calculation
calc_irr <- function(cf) {
  if (all(cf <= 0)) return(NA_real_)
  irr_obj <- function(r) calc_npv(cf, r)
  res <- tryCatch(
    uniroot(irr_obj, interval = c(-0.9999, 10), extendInt = "yes")$root,
    error = function(e) NA_real_
  )
  return(res)
}


# (4) Metric Computations by Block ----

# Block A: Actual net farming profit.
# Empirical Regression Scenarios (Constant Annual Streams) ---
block_a_scenarios <- list(
  "Point Estimate"  = m1_tidy$estimate[m1_tidy$term == "in_project"] * 1000,
  "Lower Bound 95%" = m1_tidy$conf.low[m1_tidy$term == "in_project"] * 1000,
  "Upper Bound 95%" = m1_tidy$conf.high[m1_tidy$term == "in_project"] * 1000
)

# Computes 20-year CBA metrics (PVB, NPV, BCR, IRR) for each scenario:
results_block_a <- map_dfr(names(block_a_scenarios), function(scen_name) {
  annual_gain <- block_a_scenarios[[scen_name]]
  pvb         <- sum(annual_gain * discount_factors)
  npv         <- pvb - capex_per_acre
  bcr         <- pvb / capex_per_acre
  net_cf      <- c(-capex_per_acre, rep(annual_gain, time_horizon))
  irr         <- calc_irr(net_cf)
  
  tibble(
    Block    = "Block A: Regression Estimates",
    Scenario = scen_name,
    PVC      = round(capex_per_acre, 2),
    PVB      = round(pvb, 2),
    NPV      = round(npv, 2),
    BCR      = round(bcr, 3),
    IRR      = round(irr, 4))
})

Actual_net_farming_profit_metrics <- results_block_a
print(Actual_net_farming_profit_metrics)

# Block B: Dynamic Adoption Rate Simulations

# 1. Extract observed adoption rates from the impact results table, Model_A1: Mean Comparison
obs_years_cols <- c("drip_use_2017", "drip_use_2018", "drip_use_2019", "drip_use_2020", "drip_use_2021", "drip_use_2022")

# Pull control mean
ctrl_means <- table_drip_17_22 |>
  filter(tolower(model_name) == "model_a1", metric == "control_mean") |>
  select(all_of(obs_years_cols)) |> as.numeric()

# Total adoption in treatment group (control_mean + estimate) across 2017-2022
treat_effects <- table_drip_17_22 |>
  filter(tolower(model_name) == "model_a1", metric == "estimate") |>
  select(all_of(obs_years_cols)) |> as.numeric()

observed_6y <- ctrl_means + treat_effects

# Adoption rate trajectories across the 20-year horizon for Block B scenarios:
# 1. Constant 100% adoption for all 20 years
# 2. Years 1-6 pulled from regression table, years 7-20 fixed at 5%
# 3. Linear growth of 7% per year, capped at 85%
block_b_rates <- list(
  "Full Adoption"           = rep(1.0, time_horizon),
  "Observed Adoption Rates" = c(observed_6y, rep(0.05, time_horizon - length(observed_6y))),
  "Sustained Growth"        = pmin(0.07 * years, 0.85)
)

# Computes 20-year CBA metrics (PVB, NPV, BCR, IRR) for each Block B adoption scenario
results_block_b <- map_dfr(names(block_b_rates), function(scen_name) {
  rates_seq   <- block_b_rates[[scen_name]]
  annual_gain <- calc_inc_profit(rates_seq)
  pvb         <- sum(annual_gain * discount_factors)
  npv         <- pvb - capex_per_acre
  bcr         <- pvb / capex_per_acre
  net_cf      <- c(-capex_per_acre, annual_gain)
  irr         <- calc_irr(net_cf)
  
  tibble(
    Block    = "Block B: Adoption Simulations",
    Scenario = scen_name,
    PVC      = round(capex_per_acre, 2),
    PVB      = round(pvb, 2),
    NPV      = round(npv, 2),
    BCR      = round(bcr, 3),
    IRR      = round(irr, 4)
  )
})  

# Unified CBA Results Table

cba_unified_summary <- bind_rows(results_block_a, results_block_b)

# Add `Profit` values
cba_unified_summary$Profit <- c(
  round(m1_tidy$estimate[m1_tidy$term == "in_project"] * 1000, 2),
  round(m1_tidy$conf.low[m1_tidy$term == "in_project"] * 1000, 2),
  round(m1_tidy$conf.high[m1_tidy$term == "in_project"] * 1000, 2),
  round(profit_in_drip - profit_out, 2), "","")

#  columns to rows
cba_transposed_summary <- as.data.frame(t(cba_unified_summary[, c("Profit", "PVC", "PVB", "NPV", "IRR", "BCR")]))
colnames(cba_transposed_summary) <- cba_unified_summary$Scenario


# --- Print results table: CBA     ----
print(cba_transposed_summary)


#===============================================================================
# CHAPTER: Predictors of Drip Adoption                                                -----
#============================================================================
# Input Data Frames: df_project

### --- 1: Summary statistics
# Summary statistics for irrigated and non-irrigated plots: Drip and flood irrigation
baseline_chars_by_irrigation_adoption <- df_project %>% 
  select(-flood_use_6y) %>% mutate(irrigation_method="Drip") %>% rename( use_6y=drip_use_6y) %>% 
  rbind(
    df_project %>% select(-drip_use_6y) %>% mutate(irrigation_method="Flood") %>% rename( use_6y=flood_use_6y)
  ) %>%   
  filter(!is.na(use_6y)) |> 
  mutate(use_6y= ifelse(use_6y == 1, "yes","no") 
  ) %>%
  summarise(
    hh_head_age = mean(hh_head_age,na.rm=T)*10,
    hh_head_gender= mean(hh_head_gender,na.rm=T),
    literate_hh_pct= mean(literate_hh_pct,na.rm=T),
    attended_to_trainings =mean(attended_to_trainings,na.rm=T),
    own_livestock_01 =mean(own_livestock_01,na.rm=T),
    income_NonCrop =mean(income_NonCrop,na.rm=T),
    ir_use_BL =mean(ir_use_BL,na.rm=T),
    total_acre16=mean(total_acre16,na.rm=T)*10,.by = c(irrigation_method, use_6y)
  ) %>%
  pivot_longer(cols = -c(irrigation_method, use_6y), names_to = "name", values_to = "val") %>%
  mutate(val= ifelse(!name %in% c("hh_head_age", "total_acre16"),val*100, val) ) %>%
  pivot_wider(names_from = c(irrigation_method, use_6y), values_from = val, names_sep = "_") %>% 
  select(name, Drip_yes, Drip_no, Flood_yes, Flood_no)


# --- Print results table: Summary statistics Adoption predictors  ----
print(baseline_chars_by_irrigation_adoption)


### --- 2: Linear Probability Model

# LPM: Drip Adoption (Ever used 2016-2022)
model_DI_6y <-
  lm(drip_use_6y ~ hh_head_age + hh_head_gender + literate_hh_pct + attended_to_trainings + own_livestock_01+income_NonCrop + ir_use_BL + total_acre16,
     data = df_project )

# LPM: Flood Adoption (Ever used 2016-2022)
model_F_6y <-
  lm(flood_use_6y ~ hh_head_age + hh_head_gender + literate_hh_pct + attended_to_trainings + own_livestock_01+income_NonCrop + ir_use_BL + total_acre16,
     data = df_project )


# --- Print results table: Linear Probability Model                ----
summary(model_DI_6y)
summary(model_F_6y)
sjPlot::tab_model(model_DI_6y, model_F_6y ,show.se = T,digits = 4,show.stat  = F)

#==============================================================================
# CHAPTER: Barriers to implementation          ----
#============================================================================== ----

# Input Data Frames: int_2024 | rmtl_In_srvy2022 |df_why_low_drip_utilization

#  Households in this sample are:
#  Farmer use the drip at least once since installation
#  (Only farmers who are connected to the Ramthal infrastructure)

#  Openning                             ----

#  Drip adoption rates

why_01a <- int_2024 %>% select(hh_id ,drip_1use_2useOwmDrip) %>% summarise(Mean = mean(drip_1use_2useOwmDrip,na.rm=T) ) |> mutate(var="Adopt Drip [2024 interviews]")
why_01b <-rmtl_In_srvy2022 |> left_join(irrigation_BL_to_22  %>% select(hh_id,drip_use_6y) ) %>% summarise(Mean = mean(drip_use_6y,na.rm=T) ) |> mutate(var="Adopt Drip [2022 survey]")


#  Reasons low drip utilization
#   Farmers cited personal reasons regarding the low utilization of the drip irrigation system.
why_q1_ans <- df_why_low_drip_utilization %>% select(-category)%>% 
  arrange(desc(pct))

why_q1_category <- 
  df_why_low_drip_utilization %>%
  filter(!is.na(category)) %>%
  summarise(pct = sum(pct), .by = category)  %>% arrange(desc(pct))




#...... Merging result outputs .....
Chapter_Barriers_openning <- 
  lst(Q1 = rbind(why_01a, why_01b), 
      "Why did you use drip irrigation so little, or not at all?" =why_q1_category, why_q1_ans)


# ..............................................................................

#  1 Insufficiency of water supply      ----


library(dplyr)
library(stringr)
library(tidyr)

### Source of information
#   % of farmers reported not knowing their scheduled irrigation turn timing.
prop.table(table(int_2024$water_supply_info))
why_02_Source_of_info <- as.data.frame(round(prop.table(table(int_2024$water_supply_info)), 2)) |> 
  mutate(Know_water_supply_schedule = if_else(Var1=="waterman_call_to_farmer","Yes","No")) |> summarise(pct=sum(Freq),.by = Know_water_supply_schedule)

# The proportion of farmers using drip irrigation by season/year,
# out of the total number of farmers who have use at least once (2022 Survey)
why_02_jain_and_usage <- df_jain_report2 %>%  
  left_join(df_ir_year_season %>% select(year,season, pct_users_the_water_for_irrigation)
  ) %>% select(-year)


### % Water users for irrigation
why_02_ir_season <- 
  df_ir_year_season %>%
  summarise(pct_users_the_water_for_irrigation = sum(n) / sum(N),.by = season) %>%
  mutate(season = str_to_title(season))

### Water delivery delay rates
why_02_Water_Delivery_Delay <- 
  df_month_water_provided %>%
  count(season, Water_delivery_timing) %>%
  mutate(pct = n / sum(n),.by = season, .keep = "unused"
  )

#...... Merging result outputs ......
Chapter_Barriers_A <- 
  list( why_02_Source_of_info, why_02_jain_and_usage,
       why_02_ir_season, why_02_Water_Delivery_Delay)


# ..............................................................................

#  2 Infrastructure Damage              ----
# Input Data Frames: int_2024 | rmtl_In_srvy2022

why_03a_pipe_damage <- as.data.frame(round(prop.table(table(
  pipe_status_Survey_2022 = factor(rmtl_In_srvy2022$m35, 1:2, c("Works", "Damaged")))), 2))

why_03b_pipe_damage <- as.data.frame(round(prop.table(table(
  pipe_status_Interviews_2024 = factor(int_2024$tap_status_1damged_0not, 0:1, c("Works", "Damaged")))), 2))

# How long has the main pipes been damaged?[months/years]
why_03_Time_to_fix <- rmtl_In_srvy2022 %>% filter(m35b_month>=0, m35b_year>=0)  %>%  summarise(Mean = mean(m35b_month/12+ m35b_year ,na.rm=T)) |> mutate(var="Time_to_fix_pipe_InYears")


#...... Merging result outputs ......
Chapter_Barriers_B <- 
  list(why_03a_pipe_damage,why_03b_pipe_damage, why_03_Time_to_fix)


# ..............................................................................

#  3 On-field pipe reconfiguration      ----
#Input Data Frames: int_2024 | rmtl_In_srvy2022 | endline_source_irri |df_mm10


# Deliberate damage or accident / What caused the damage 
why_04_damage_cause <- as.data.frame(round(prop.table(table(
  Damage_cause_Deliberate_or_Accident_Interviews_2024 =int_2024$tap_cut_by_)), 2))

# Survey 2022 data about `Farmers near water-outlet`  
df_mm10 %>% count(mm10 = as_factor(mm10, levels = "both")) %>% 
  mutate(pct = n / sum(n), .keep = "unused")|> 
  rename(`Has it ever happened that a farmer before you used up all the water?` = mm10)

why_04_mm10_B <- df_mm10 %>% count(category) %>% 
  mutate(pct_of_respondents_Survey2022 = n / sum(n), .keep = "unused")

why_04_mm10_C <- df_mm10 %>% filter(location_on_pipe >= 1, mm10 != 5) %>% 
  summarise(`Mean "location_on_pipe" of the respondents (Survey2022)` = mean(location_on_pipe),.by = category)

# Interviews 2024 : reports about `Farmers near water-outlet` 
why_04_reports <- as.data.frame(round(prop.table(table(
  int_2024$reports_on_close_to_water_outlet)), 2))


# What triggered early pipe reconfigurations
why_05a <- as.data.frame(round(prop.table(table(
  What_triggered_farmers_to_cut_in_the_first_place = int_2024$trend_cut_why)), 2))

# When it started
why_05b <- as.data.frame(round(prop.table(table(
  When_did_it_start = int_2024$trend_cut)), 2))


#...... Merging result outputs ......
Chapter_Barriers_C<- 
  list(why_04_damage_cause,
    why_04_mm10_B, why_04_mm10_C, why_04_reports,
    why_05a, why_05b)


#...............................................................................
#
#  Analyses of Proximity to water outlets                ----
#...............................................................................

# --- A. % of users by location and related variables    ----
# Input Data Frames: rmtl_In_srvy2022 | irrigation_BL_to_22 | endline_source_irri

library(dplyr)

# Dataframe for location_on_pipe and related estimated water variables
why_04_proximity_to_filter <- # proximity_to_filter
  rmtl_In_srvy2022  %>% transmute(hh_id, proximity_location=mm9+1) %>% 
  left_join(
    irrigation_BL_to_22 %>% select(-ir_use_2021_22) %>% 
      mutate(ir_total_years = rowSums(across(starts_with("ir_use_2")), na.rm = TRUE)) %>% 
      select(hh_id, ir_use_6y, ir_total_years)
  ) %>%
  left_join(endline_source_irri %>% select(hh_id,source_ramthal)) %>%  
  mutate(source_ramthal=ifelse(source_ramthal=="ramthal",1,0))

# Farmers irrigating AND Location on the pipeline
summary_data_ir <- why_04_proximity_to_filter %>% 
  filter(proximity_location < 20 ) %>% 
  mutate(location_on_pipe = factor(proximity_location)) %>%
  group_by(location_on_pipe) %>%
  summarise(N = n(),
            Mean = mean(ir_use_6y ), 
            se = sqrt((Mean * (1 - Mean)) / N),
            t_val = qt(0.975, df = max(0, N - 1)),
            ci_lower = Mean - (t_val * se),
            ci_upper = Mean + (t_val * se), .groups = 'drop'
  ) %>%
  mutate(ci_lower = if_else(ci_lower < 0, 0, ci_lower),
         ci_upper = if_else(ci_upper > 1, 1, ci_upper)
  )

# Farmers use Ramthal as source AND Location on the pipeline
summary_data_source_ramthal <- why_04_proximity_to_filter %>% 
  filter(proximity_location < 20 ) %>% 
  mutate(location_on_pipe = factor(proximity_location)) %>%
  group_by(location_on_pipe) %>%
  summarise(N = n(),
            Mean = mean(source_ramthal ), 
            se = sqrt((Mean * (1 - Mean)) / N),
            t_val = qt(0.975, df = max(0, N - 1)),
            ci_lower = Mean - (t_val * se),
            ci_upper = Mean + (t_val * se), .groups = 'drop'
  ) %>% mutate(
    ci_lower = if_else(ci_lower < 0, 0, ci_lower),
    ci_upper = if_else(ci_upper > 1, 1, ci_upper)
  )

# Total years of irrigation (2017-2022) AND Location on the pipeline
summary_data_years <- why_04_proximity_to_filter %>% 
  filter(proximity_location < 20) %>% 
  mutate(location_on_pipe = factor(proximity_location)) %>%
  group_by(location_on_pipe) %>%
  summarise(N = n(),
            Mean = mean(ir_total_years, na.rm = TRUE),
            se = sd(ir_total_years, na.rm = TRUE) / sqrt(N),
            t_val = qt(0.975, df = max(0, N - 1)),
            ci_lower = Mean - (t_val * se),
            ci_upper = Mean + (t_val * se), .groups = 'drop'
  ) %>% mutate(
    ci_lower = if_else(ci_lower < 0, 0, ci_lower)
  )


#...... Merging result outputs ......
Chapter_Barriers_Proximity1 <- 
  list(
    "Table: Irrigation/location_on_pipe Summary" = summary_data_ir,
    "Table: Ramthal Source/location_on_pipe" = summary_data_source_ramthal,
    "Table: Years of Irrigation/location_on_pipe Summary" = summary_data_years
  )


#...............................................................................
#
# --- B. NDVI Regression Models for Vegetation Metrics   ----
# 
# Input Data Frames : ramthal_landsat_8_pixel_database [From repository]

ramthal_landsat_8_pixel_database[1:10,]
setDT(ramthal_landsat_8_pixel_database)

library(data.table)
library(fixest)

# Define the regression specifications.
ramthal_regression_formulas <- list(
  OLS = ~ distance_100m,
  Season_FE = ~ distance_100m | season,
  Season_Outlet_FE = ~ distance_100m | season + outlet_id,
  Quadratic_FE = ~ distance_100m + I(distance_100m^2) | season + outlet_id
)

# Express distance in units of 100 meters.
ramthal_landsat_8_pixel_database[, distance_100m := distance_m / 100]

# function |  Estimate four models for each vegetation indicator.
landsat8_estimate_ramthal_regressions <- function(project_period) {
  
  # Select pixel observations for the requested period.
  ramthal_period_data <- ramthal_landsat_8_pixel_database[
    period == project_period
  ]
  
  ramthal_period_models <- list()
  
  for (vegetation_indicator in c("NDVI_max", "NDVI_mean", "GVF")) {
    
    ramthal_period_models[[vegetation_indicator]] <- lapply(
      ramthal_regression_formulas,
      function(model_specification) {
        
        # Build a complete fixest formula.
        regression_formula <- as.formula(
          paste(
            vegetation_indicator,
            paste(deparse(model_specification), collapse = "")
          )
        )
        
        feols(
          regression_formula,
          data = ramthal_period_data,
          vcov = ~outlet_id,
          lean = TRUE
        )
      }
    )
  }
  
  return(ramthal_period_models)
}


## Generating Regressions Results ...........................................

ramthal_before_regression_models <- 
  landsat8_estimate_ramthal_regressions("BEFORE")

ramthal_during_regression_models <- 
  landsat8_estimate_ramthal_regressions("AFTER")


## Displaying the Results ..................................................

# function | Format a regression coefficient with its SE and p-value.
landsat8_format_coefficient <- function(model, squared = FALSE) {
  
  coefficients <- coeftable(model)
  coefficient_names <- rownames(coefficients)
  
  selected_row <- if (squared) {
    which(grepl("distance_100m^2", coefficient_names, fixed = TRUE))
  } else {
    which(coefficient_names == "distance_100m")
  }
  
  if (length(selected_row) == 0) return(rep("", 3))
  
  c(
    sprintf("%.6f", coefficients[selected_row, 1]),
    sprintf("(%.6f)", coefficients[selected_row, 2]),
    sprintf("[%.6g]", coefficients[selected_row, 4])
  )
}

# function | Create complete regression tables.
landsat8_regression_table <- function(regression_models, period_title) {
  
  results <- list()
  
  for (vegetation_indicator in names(regression_models)) {
    
    regression_table <- data.frame(
      Statistic = c(
        "Constant",
        "Distance (100 m)", "Standard Error", "p-value",
        "Distance squared", "Standard Error ", "p-value ",
        "Season Fixed Effects",
        "Outlet Fixed Effects",
        "Clustered SE",
        "Observations",
        "R2",
        "Within R2"
      ),
      check.names = FALSE
    )
    
    for (model_name in names(regression_models[[vegetation_indicator]])) {
      
      model <- regression_models[[vegetation_indicator]][[model_name]]
      coefficients <- coeftable(model)
      
      regression_table[[model_name]] <- c(
        if ("(Intercept)" %in% rownames(coefficients))
          sprintf("%.6f", coefficients["(Intercept)", 1]) else "",
        landsat8_format_coefficient(model),
        landsat8_format_coefficient(model, squared = TRUE),
        if ("season" %in% model$fixef_vars) "Yes" else "No",
        if ("outlet_id" %in% model$fixef_vars) "Yes" else "No",
        "outlet_id",
        format(nobs(model), big.mark = ",", scientific = FALSE),
        sprintf("%.5f", as.numeric(fitstat(model, "r2")$r2)),
        if (length(model$fixef_vars) > 0)
          sprintf("%.5f", as.numeric(fitstat(model, "wr2")$wr2))
        else ""
      )
    }
    
    results[[paste(period_title, "—", vegetation_indicator)]] <- regression_table
  }
  
  results
}

# Regression tables: 
# Before Project Operation.
NDVI_BEFORE <- landsat8_regression_table(
  ramthal_before_regression_models, "Before Project Operation (2013–2017)"
)
# During Project Operation.
NDVI_DURING <- landsat8_regression_table(
  ramthal_during_regression_models, "During Project Operation (2017–2025)"
)


##  ##  Test whether the distance coefficient changed between periods ----

# function:
ramthal_period_interaction_models <- lapply(
  c("NDVI_max", "NDVI_mean", "GVF"),
  function(indicator) {
    feols(
      as.formula(paste0(
        indicator,
        ' ~ distance_100m + i(period, distance_100m, ref = "BEFORE")',
        ' | season + outlet_id'
      )),
      data = ramthal_landsat_8_pixel_database,
      vcov = ~outlet_id,
      lean = TRUE
    )
  })

names(ramthal_period_interaction_models) <- c("NDVI_max", "NDVI_mean", "GVF")

# Display coefficients and exact p-values.
period_interaction_models <- 
  etable( ramthal_period_interaction_models,
          coefstat = "pvalue", signif.code = NA,  digits = 6)


#...... Merging result outputs ......
Chapter_Barriers_Proximity2 <- 
  list(BEFORE, DURING, 
       "Changes in Distance–Vegetation Relationships Between Periods"=
         period_interaction_models)



#...............................................................................
#
# --- C. Regression Models: Distance from an Farmer Plot to a Water Outlet   ------
# Input Data Frames: df_proximity_outlets_analysis

library(fixest) 

# Dependent variables.
ramthal_outcomes <- c("drip_use_6y", "ramthal_source")

# Control variables.
ramthal_control_vars <- c(
  "hh_head_age", "hh_head_gender", "hh_head_edu_level","total_acre16", 
  "housing_str321", "job_income_sourceS","govPnsin_scheme", "rent_property",
  "livestock_dairy","Bullock", "Tractor", "Plough", "Thresher","Seed_drill", 
  "Motorcycle", "Fridge")

controls <- paste(ramthal_control_vars, collapse = " + ")

# Estimate three models for each outcome.
df_proximity_regression_models <- list()
for (outcome in ramthal_outcomes) {
  
  df_proximity_regression_models[[outcome]] <- list(
    SLR = feols(
      as.formula(paste(outcome, "~ distance_100m")),
      data = df_proximity_outlets_analysis, vcov = ~plot_location_id
    ),
    MLR = feols(
      as.formula(paste(outcome, "~ distance_100m +", controls)),
      data = df_proximity_outlets_analysis, vcov = ~plot_location_id
    ),
    Quadratic = feols(
      as.formula(paste(outcome,
                       "~ distance_100m + I(distance_100m^2) +", controls
      )),
      data = df_proximity_outlets_analysis, vcov = ~plot_location_id
    )
  )
}

# Display regression tables.
proximity_regression_results <- list()
for (outcome in ramthal_outcomes) {
  
  tab <- sapply(df_proximity_regression_models[[outcome]], function(m) {
    x <- coeftable(m)
    d <- x["distance_100m", ]
    q <- grep("distance_100m\\^2", rownames(x), value = TRUE)
    r2 <- as.numeric(fitstat(m, "r2")$r2)
    
    c(
      Constant = round(x["(Intercept)", 1], 6),
      Distance_100m = round(d[1], 6),
      SE = round(d[2], 6),
      P = signif(d[4], 6),
      Distance_squared = if (length(q)) round(x[q, 1], 6) else NA,
      SE_squared = if (length(q)) round(x[q, 2], 6) else NA,
      P_squared = if (length(q)) signif(x[q, 4], 6) else NA,
      N = nobs(m),
      R = round(sqrt(r2), 5),
      R2 = round(r2, 5)
    )
  })
  
  proximity_regression_results[[outcome]] <- tab
}

names(proximity_regression_results) <- c(
  "Drip use at least once (2017-2022)",
  "Use Ramthal as irrigation source (2017-2022)")


#...... Merging result outputs ......
Chapter_Barriers_Proximity3 <- proximity_regression_results




# --- Print results table: Chapter Barriers  ----

# Merging result outputs
Chapter_Barriers1 <- c(
    Chapter_Barriers_openning,
    "Insufficiency of water supply" = Chapter_Barriers_A,
    "Infrastructure Damage" = Chapter_Barriers_B,
    "On-field pipe reconfiguration" = Chapter_Barriers_C)

print(Chapter_Barriers_Proximity1)
print(Chapter_Barriers_Proximity2)
print(Chapter_Barriers_Proximity3)





#============================================================================== ----
#  CHAPTER: Evaluating information, extension, and perception ----
#============================================================================== ----
# Input Data Frames: int_2024 | rmtl_In_srvy2022
library(haven)
#
### Trust in technology:
ch_06_trust <- as.data.frame(round(prop.table( table(
  Trust_in_technology=int_2024$drip_trust)), 2))

### water_pressure_drip_compare_flood
ch_06_pressure <- as.data.frame(round(prop.table(table(
  Water_pressure_drip_compare_flood=int_2024$water_pressure_drip_compare_flood)), 2))

### water_volume_drip_compare_flood
ch_06_volume <- as.data.frame(round(prop.table(table(
  Water_volume_drip_compare_flood=int_2024$water_volume_drip_compare_flood)), 2))

### Drip advantages
#Are you aware of any advantages of drip irrigation over other irrigation methods?	
ch_06_drip_advantages <- df_drip_advantages %>% 
  group_by(drip_advantages) %>% 
  summarise(pct = mean(yn)) %>% rename(`Advantages of drip irrigation over other irrigation methods`=drip_advantages)

### Demo plot vititing
ch_06_demo_plot1 <- setNames(
  as.data.frame(round(prop.table(table(as_factor(rmtl_In_srvy2022$m42))), 2)),
  c("Have you ever gone to visit the demo plot?", "Freq"))

### Follow the irrigation company's recommendation
ch_06_recommendations <- setNames(
  as.data.frame(round(prop.table(table(as_factor(rmtl_In_srvy2022$m34))), 2)),
  c(attr(rmtl_In_srvy2022$m34, "label"), "Freq"))

### Training
ch_06_demo_training1 <- setNames(
  as.data.frame(round(prop.table(table(as_factor(rmtl_In_srvy2022$m51))), 2)),
  c(attr(rmtl_In_srvy2022$m51, "label"), "Freq"))

ch_06_demo_training2 <- setNames(
  as.data.frame(round(prop.table(table(as_factor(rmtl_In_srvy2022$m52))), 2)),
  c(attr(rmtl_In_srvy2022$m52, "label"), "Freq"))

ch_06_demo_training3 <- setNames(
  as.data.frame(round(prop.table(table(as_factor(rmtl_In_srvy2022$m56))), 2)),
  c(attr(rmtl_In_srvy2022$m56, "label"), "Freq"))

#...............................................................................
#  Displaying chapter results

chapter_results_4.2.1 <- list(
  ch_06_trust, ch_06_volume, ch_06_drip_advantages,
  ch_06_demo_plot1, ch_06_recommendations,
  ch_06_demo_training1, ch_06_demo_training2, ch_06_demo_training3
)

# --- Print results table: Chapter 4.2.1  ----
print(chapter_results_4.2.1)

#...............................................................................



# END ----

