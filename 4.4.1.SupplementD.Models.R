## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.4.1 Supplement D Models:

## Purpose:  This script completes plots the effect sizes for statistical control variables (not for causal interpretation) from the deviance analysis and plots additional correlations between RRR metrics:

## Author: K. Dodson 
## Date: Updated 12/1/2025


library(tidyverse)
library(here)
library(brms)

#data
# source(here("1.0.Data.Set-up.R"))
# source(here("1.1.RRR.Cover.R"))
# source(here("1.2.RRR.Composition.R"))
# source(here("2.1.Models.Correlation.R"))

#models
ic_recov_model <- readRDS("data/outputs/ic_recov_model.RDS")
in_recov_model <- readRDS("data/outputs/in_recov_model.RDS")
recovdiff_mod <- readRDS("data/outputs/recovdiff_mod.RDS")
recovdiff_mod_B <- readRDS("data/outputs/recovdiff_mod_b.RDS")

## MODELS: Resistance x Resilience ####
#invasive cover  
i_resistxresil_model <- brm(ifunc_resilience ~ ifunc_resistance 
                            + (1 | Site), 
                            data = cor_df_yes, 
                            warmup = 1000, iter = 2000, chains = 4, seed = 123,
                            control = list(adapt_delta = 0.999))

i_resistxresil_coef <- as.data.frame(fixef(i_resistxresil_model))
i_resistxresil_r2 <- as.data.frame(bayes_R2(i_resistxresil_model))

#native cover
n_resistxresil_model <- brm(nfunc_resilience ~ nfunc_resistance
                            + (1 | Site), 
                            data = cor_df_yes, 
                            warmup = 1000, iter = 2000, chains = 4, seed = 123,
                            control = list(adapt_delta = 0.999))

n_resistxresil_coef <- as.data.frame(fixef(n_resistxresil_model))
n_resistxresil_r2 <- as.data.frame(bayes_R2(n_resistxresil_model))

#composition
c_resistxresil_model <- brm(comp_resilience ~ comp_resistance
                            + (1 | Site), 
                            data = cor_df_yes, 
                            warmup = 1000, iter = 2000, chains = 4, seed = 123,
                            control = list(adapt_delta = 0.999))

c_resistxresil_coef <- as.data.frame(fixef(c_resistxresil_model))
c_resistxresil_r2 <- as.data.frame(bayes_R2(c_resistxresil_model))

## MODELS: Invasive vs Compositional vs Native Resistance and Resilience #####
## Invasive vs Compositional
#resistance 
ic_resist_model <- brm(ifunc_resistance ~ comp_resistance 
                       + (1 | Site), 
                       data = cor_df_yes, 
                       warmup = 1000, iter = 2000, chains = 4, seed = 123,
                       control = list(adapt_delta = 0.999))

ic_resist_coef <- as.data.frame(fixef(ic_resist_model))
ic_resist_r2 <- as.data.frame(bayes_R2(ic_resist_model))

#resilience
ic_resil_model <- brm(ifunc_resilience ~ comp_resilience 
                      + (1 | Site), 
                      data = cor_df_yes, 
                      warmup = 1000, iter = 2000, chains = 4, seed = 123,
                      control = list(adapt_delta = 0.999))

ic_resil_coef <- as.data.frame(fixef(ic_resil_model))
ic_resil_r2 <- as.data.frame(bayes_R2(ic_resil_model))

#Invasive vs Native
#resistance 
in_resist_model <- brm(ifunc_resistance ~ nfunc_resistance 
                       + (1 | Site), 
                       data = cor_df_yes, 
                       warmup = 1000, iter = 2000, chains = 4, seed = 123,
                       control = list(adapt_delta = 0.999))

in_resist_coef <- as.data.frame(fixef(in_resist_model))
in_resist_r2 <- as.data.frame(bayes_R2(in_resist_model))

#resilience
in_resil_model <- brm(ifunc_resilience ~ nfunc_resilience 
                      + (1 | Site), 
                      data = cor_df_yes, 
                      warmup = 1000, iter = 2000, chains = 4, seed = 123,
                      control = list(adapt_delta = 0.999))

in_resil_coef <- as.data.frame(fixef(in_resil_model))
in_resil_r2 <- as.data.frame(bayes_R2(in_resil_model))

## MODELS: Deviance Analysis - Invasive x Native  #####
#create df with recovery residuals 
in_recov_resids <- residuals(in_recov_model, summary = T)

in_resids_df <- cor_df_yes %>% 
  filter(!is.na(nfunc_recovery)) %>%
  mutate(Site = as.factor(Site), Plot = as.factor(Plot)) %>%
  cbind(as.data.frame(in_recov_resids)) %>%
  left_join(natabsdf_soil, join_by(Site, Plot, Sprayed)) %>%
  rename(residual = Estimate)

in_resids_df <- in_resids_df %>% 
  group_by(Site) %>%
  mutate(slm.brte = mean(BRTE),
         slm.chju = mean(CHJU),
         slm.N.s22 = mean(N_ug.g.instant_2022Spring)) %>%
  ungroup()

#model for adjustment set A
in_recovdiff_mod <-brm(residual ~
                      scale(pre_invrichness) +
                      scale(pre_natrichness) +
                      scale(CHJU) +
                      scale(BRTE) +
                      scale(slm.brte) +
                      scale(slm.chju) +
                      scale(slmr.inv) +
                      scale(slmr.nat) +
                      scale(Heatload) +
                      (1 | Site),
                    data = in_resids_df,
                    warmup = 1000, iter = 2000, chains = 4, seed = 123,
                    control = list(adapt_delta = 0.999, 
                                   max_treedepth = 12))

#deviance model for adjustment set B
in_recovdiff_mod_B <-brm(residual ~ 
                        scale(pre_invrichness) +
                        scale(pre_natrichness) +
                        scale(CHJU) +
                        scale(BRTE) +
                        scale(N_ug.g.instant_2022Spring) +
                        scale(N_ug.g.instant_2021Fall) +
                        scale(Heatload) +
                        scale(slm.N.s22) +
                        (1 | Site), 
                      data = in_resids_df,
                      warmup = 1000, iter = 2000, chains = 4, seed = 123,
                      control = list(adapt_delta = 0.999, 
                                     max_treedepth = 12))

## saave
model_folder <- "data/outputs"
resistxresilmodels <- ls(pattern = "_model$")
for(nm in resistxresilmodels) {
  saveRDS(get(nm), file = file.path(model_folder, paste0(nm, ".RDS"))
  )
}

saveRDS(in_recovdiff_mod, file = "in_recovdiff_mod.RDS")
saveRDS(in_recovdiff_mod_B, file = "in_recovdiff_mod_B.RDS")