## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.0 Model checks

## Purpose: This script completes model diagnostics for the model fits in 2.0, including probability of direction for posterior parameter estimates, model fit statistics, and description of priors.

## Author: K. Dodson 
## Date: Updated 11/30/2026

library(tidyverse)
library(here)
library(performance)
library(brms)
library(modelbased)
library(bayestestR)

#data
# source(here("2.0.Models.RRR.R"))
# source(here("3.2.Figure3A.R"))

## Extract Priors for supplementary information #####
get_prior(inv_resistmodr)
get_prior(inv_resilience24_modr)
get_prior(inv_resilience24_modr_B)
get_prior(inv_recovermodr)
get_prior(inv_recovermodr_B)

get_prior(nat_resistmodr)
get_prior(nat_resilience24_modr)
get_prior(nat_resilience24_modr_B)
get_prior(nat_recovermodr)
get_prior(nat_recovermodr_B)

get_prior(resist_modr)
get_prior(resil_modr)
get_prior(resil_modr_B)
get_prior(recov_modr)
get_prior(recov_modr_B)


## Evaluate Model Fit #####
#type_metric_adjustment_fit
# Mean absolute error:
inv_resist_A_mae <- round(performance::mae(inv_resistmodr), digits = 3)
inv_resil_A_mae <- round(performance::mae(inv_resilience24_modr), digits = 3)
inv_recov_A_mae <- round(performance::mae(inv_recovermodr), digits = 3)
inv_resil_B_mae <- round(performance::mae(inv_resilience24_modr_B), digits = 3)
inv_recov_B_mae <- round(performance::mae(inv_recovermodr_B), digits = 3)

nat_resist_A_mae <- round(performance::mae(nat_resistmodr), digits = 3)
nat_resil_A_mae <- round(performance::mae(nat_resilience24_modr), digits = 3)
nat_recov_A_mae <- round(performance::mae(nat_recovermodr), digits = 3)
nat_resil_B_mae <- round(performance::mae(nat_resilience24_modr_B), digits = 3)
nat_recov_B_mae <- round(performance::mae(nat_recovermodr_B), digits = 3)

com_resist_A_mae <- round(performance::mae(resist_modr), digits = 3)
com_resil_A_mae <- round(performance::mae(resil_modr), digits = 3)
com_recov_A_mae <- round(performance::mae(recov_modr), digits = 3)
com_resil_B_mae <- round(performance::mae(resil_modr_B), digits = 3)
com_recov_B_mae <- round(performance::mae(recov_modr_B), digits = 3)

mae <- data.frame(
  type = c(rep("Invasive",5), rep("Native",5), rep("Composition",5)),
  metric = rep(c("Resistance", "Resilience", "Recovery","Resilience","Recovery"), 3),
  adjustment = rep(c("A","A","A", "B","B"), 3),
  MAE = c(inv_resist_A_mae, inv_resil_A_mae, inv_recov_A_mae, inv_resil_B_mae, inv_recov_B_mae,
          nat_resist_A_mae, nat_resil_A_mae, nat_recov_A_mae, nat_resil_B_mae, nat_recov_B_mae,
          com_resist_A_mae, com_resil_A_mae, com_recov_A_mae, com_resil_B_mae, com_recov_B_mae))

# Bayesian r2
inv_resist_A_R2 <- bayes_R2(inv_resistmodr)[1,1]
inv_resil_A_R2 <- bayes_R2(inv_resilience24_modr)[1,1]
inv_recov_A_R2 <- bayes_R2(inv_recovermodr)[1,1]
inv_resil_B_R2 <- bayes_R2(inv_resilience24_modr_B)[1,1]
inv_recov_B_R2 <- bayes_R2(inv_recovermodr_B)[1,1]

nat_resist_A_R2 <- bayes_R2(nat_resistmodr)[1,1]
nat_resil_A_R2 <- bayes_R2(nat_resilience24_modr)[1,1]
nat_recov_A_R2 <- bayes_R2(nat_recovermodr)[1,1]
nat_resil_B_R2 <- bayes_R2(nat_resilience24_modr_B)[1,1]
nat_recov_B_R2 <- bayes_R2(nat_recovermodr_B)[1,1]

com_resist_A_R2 <- bayes_R2(resist_modr)[1,1]
com_resil_A_R2 <- bayes_R2(resil_modr)[1,1]
com_recov_A_R2 <- bayes_R2(recov_modr)[1,1]
com_resil_B_R2 <- bayes_R2(resil_modr_B)[1,1]
com_recov_B_R2 <- bayes_R2(recov_modr_B)[1,1]

R2 <- data.frame(
  type = c(rep("Invasive",5), rep("Native",5), rep("Composition",5)),
  metric = rep(c("Resistance", "Resilience", "Recovery","Resilience", "Recovery"), 3),
  adjustment = rep(c("A","A","A", "B","B"), 3),
  R2 = c(inv_resist_A_R2, inv_resil_A_R2, inv_recov_A_R2, inv_resil_B_R2, inv_recov_B_R2,
         nat_resist_A_R2, nat_resil_A_R2, nat_recov_A_R2, nat_resil_B_R2, nat_recov_B_R2,
         com_resist_A_R2, com_resil_A_R2, com_recov_A_R2, com_resil_B_R2, com_recov_B_R2)
  ) 

modelfit_df <- full_join(mae, R2, join_by(type, metric, adjustment)) %>% 
  rename(Type = type,
         `Stability Metric` = metric,
         `Adjustment Set` = adjustment) %>%
  as.data.frame() %>%
  mutate(R2 = round(R2, 3)) 
  
inv_fit_table <- modelfit_df %>%
  filter(Type == "Invasive") %>%
  gt() %>% cols_hide(Type) %>%
  tab_header(title = "Invasive")

nat_fit_table <- modelfit_df %>%
  filter(Type == "Native") %>%
  gt() %>% cols_hide(Type) %>%
  tab_header(title = "Native")

com_fit_table <- modelfit_df %>%
  filter(Type == "Composition") %>%
  gt() %>% cols_hide(Type) %>%
  tab_header(title = "Composition")

inv_fit_table 
nat_fit_table
com_fit_table


## Probability of direction and predicted effects on scale of response (marginal effects) #####

p_direction(inv_recovermodr)
p_direction(inv_resilience24_modr)
p_direction(inv_resistmodr)
p_direction(inv_resilience24_modr_B)
p_direction(inv_recovermodr_B)

p_direction(nat_recovermodr)
p_direction(nat_resilience24_modr)
p_direction(nat_resistmodr)
p_direction(nat_resilience24_modr_B)
p_direction(nat_recovermodr_B)


p_direction(recov_modr)
p_direction(resil_modr)
p_direction(resist_modr)
p_direction(resil_modr_B)
p_direction(recov_modr_B)


# Calculate exact percent change for each coefficient using the medians from Figure 3
# They are all on log response ratios, so this will calculate % change:

## YOU HAVE TO RUN FIG 3A FIRST THOUGH, since I pull that df, "posteriors":
posteriors$percentchange <- (exp(posteriors$.value) - 1) * 100



# ## previous pd calculations: ####
# #invasive cover resilience and recovery x invasive richness
# estimate_prediction(inv_resilience24_modr, by = "pre_invrichness") #marginal effect
# estimate_prediction(inv_recovermodr, by = "pre_invrichness")
# 
# posterior <- data.frame(inv_recovermodr)
# pd.invrich <- length(posterior$b_scalepre_invrichness[posterior$b_scalepre_invrichness>0])/length(posterior$b_scalepre_invrichness)
# pd.invrich
# 
# #invasive cover resistance, resilience, and recovery x CHJU
# estimate_prediction(inv_resistmodr, by = "CHJU")
# estimate_prediction(inv_resilience24_modr, by = "CHJU")
# estimate_prediction(inv_recovermodr, by = "CHJU")
# 
# #native cover resilience x invasive richness
# estimate_prediction(nat_resilience24_modr, by = "pre_invrichness")
# posterior <- data.frame(nat_resilience24_modr)
# pd.invrich <- length(posterior$b_scalepre_invrichness[posterior$b_scalepre_invrichness<0])/length(posterior$b_scalepre_invrichness)
# pd.invrich
# 
# #compositional resilience and recovery x CHJU 
# estimate_prediction(resil_modr, by = "CHJU")
# estimate_prediction(recov_modr, by = "CHJU")
# 
# #native cover resistance, resilience, and recovery x CHJU 
# estimate_prediction(nat_resistmodr, by = "CHJU")
# posterior <- data.frame(nat_resistmodr)
# pd.chju <- length(posterior$b_scaleCHJU[posterior$b_scaleCHJU<0])/length(posterior$b_scaleCHJU)
# pd.chju
# 
# estimate_prediction(nat_resilience24_modr, by = "CHJU")
# estimate_prediction(nat_recovermodr, by = "CHJU")
# 
# 
# #invasive cover resilience and recovery x native richness
# estimate_prediction(inv_resilience24_modr, by = "pre_natrichness")
# posterior <- data.frame(inv_resilience24_modr)
# pd.natrich <- length(posterior$b_scalepre_natrichness[posterior$b_scalepre_natrichness<0])/length(posterior$b_scalepre_natrichness)
# pd.natrich
# 
# estimate_prediction(inv_recovermodr, by = "pre_natrichness")
# posterior <- data.frame(inv_recovermodr)
# pd.natrich <- length(posterior$b_scalepre_natrichness[posterior$b_scalepre_natrichness<0])/length(posterior$b_scalepre_natrichness)
# pd.natrich
# 
# #native cover resistance x native richness
# estimate_prediction(nat_resistmodr, by = "pre_natrichness")
# 
# #compositional resilience and recovery x native richness
# estimate_prediction(resil_modr, by = "pre_natrichness")
# estimate_prediction(recov_modr, by = "pre_natrichness")
# 
# #invasive cover resilience x PAN (sp22)
# estimate_prediction(inv_resilience24_modr, by = "N_ug.g.instant_2022Spring")
# 
# #compositional resilience x PAN (sp22)
# estimate_prediction(resil_modr, by = "N_ug.g.instant_2022Spring")
# estimate_prediction(recov_modr, by = "N_ug.g.instant_2022Spring")
# posterior <- data.frame(recov_modr)
# pd.Nsp22 <- length(posterior$b_scaleN_ug.g.instant_2022Spring[posterior$b_scaleN_ug.g.instant_2022Spring>0])/length(posterior$b_scaleN_ug.g.instant_2022Spring)
# pd.Nsp22
# 
# 
# #native cover resistance, resilience, and recovery x BRTE 
# estimate_prediction(inv_resistmodr, by = "BRTE")
# posterior <- data.frame(inv_resistmodr)
# pd.BRTE <- length(posterior$b_scaleBRTE[posterior$b_scaleBRTE>0])/length(posterior$b_scaleBRTE)
# pd.BRTE
# 
# estimate_prediction(inv_resilience24_modr, by = "BRTE")
# estimate_prediction(inv_recovermodr, by = "BRTE")
# 
# 
# #native cover resistance, resilience, and recovery x BRTE 
# estimate_prediction(nat_resistmodr, by = "BRTE")
# posterior <- data.frame(nat_resistmodr)
# pd.BRTE <- length(posterior$b_scaleBRTE[posterior$b_scaleBRTE<0])/length(posterior$b_scaleBRTE)
# pd.BRTE
# 
# estimate_prediction(nat_resilience24_modr, by = "BRTE")
# estimate_prediction(nat_recovermodr, by = "BRTE")