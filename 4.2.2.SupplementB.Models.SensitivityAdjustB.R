## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.2.2.Supplement B.Models.Sensitivity Adjust B:

## Purpose: This script presents robustness checks for estimates of post-treatment PAN (Adjustment Set B), while controlling for additional possible confounders:
## Pre-treatment soil water content, and other dominant species #####


## Author: KED
## Date: Created 12/2026

library(tidyverse)
library(here)
library(brms)
library(bayesplot)

#data
source(here("1.0.Data.Set-up.R"))
source(here("1.1.RRR.Cover.R"))
source(here("1.2.RRR.Composition.R"))

## MODELS - Invasive Cover #####
#RESILIENCE (2024)  based on invasive cover
inv_resilience24_modr_wat_B <- brm(LRR.resilience24 ~ 
                                     scale(pre_invrichness) +
                                     scale(pre_natrichness) +
                                     scale(CHJU) +
                                     scale(BRTE) +
                                     scale(N_ug.g.instant_2022Spring) +
                                     scale(N_ug.g.instant_2021Fall) +
                                     scale(Heatload) +
                                     scale(LRR.resistance) +
                                     scale(slm.N.22sp) +
                                     
                                   scale(watercontent_g.g.instant_2022Spring) + 
                                   scale(slm.wc.s22) +
                                   scale(EPBR3) + 
                                   scale(BRAR5)+
                                   (1 | Site), 
                                 data = subset(invabsdf_soil,
                                               Sprayed=="Yes"),
                                 warmup = 1000, iter = 2000, chains = 4, seed = 123,
                                 control = list(adapt_delta = 0.999))



#RECOVERY based on invasive cover
inv_recovermodr_wat_B <- brm(LRR.recovery ~ 
                               scale(pre_invrichness) +
                               scale(pre_natrichness) +
                               scale(CHJU) +
                               scale(BRTE) +
                               scale(N_ug.g.instant_2022Spring) +
                               scale(N_ug.g.instant_2021Fall) +
                               scale(Heatload) +
                               scale(slm.N.22sp) +
                               
                               scale(watercontent_g.g.instant_2022Spring) + 
                               scale(slm.wc.s22) +
                             scale(EPBR3) + 
                             scale(BRAR5)+
                             (1 | Site), 
                           data = subset(invabsdf_soil,
                                         Sprayed=="Yes"),
                           warmup = 1000, iter = 2000, chains = 4, seed = 123,
                           control = list(adapt_delta = 0.999))

## MODELS - Native Cover #####
#RESILIENCE (2024)  based on native cover
nat_resilience24_modr_wat_B <- brm(LRR.resilience24 ~ 
                                     scale(pre_invrichness) +
                                     scale(pre_natrichness) +
                                     scale(CHJU) +
                                     scale(BRTE) +
                                     scale(N_ug.g.instant_2022Spring) +
                                     scale(N_ug.g.instant_2021Fall) +
                                     scale(Heatload) +
                                     scale(LRR.resistance) +
                                     scale(slm.N.22sp) +
                                     
                                     scale(watercontent_g.g.instant_2022Spring) + 
                                     scale(slm.wc.s22) +
                                   scale(EPBR3) + 
                                   scale(BRAR5)+
                                   (1 | Site), 
                                 data = subset(natabsdf_soil2,
                                               Sprayed=="Yes"),
                                 warmup = 1000, iter = 2000, chains = 4, seed = 123, 
                                 control = list(adapt_delta = 0.999, 
                                                max_treedepth = 12))

#RECOVERY based on native cover
nat_recovermodr_wat_B <- brm(LRR.recovery ~ 
                               scale(pre_invrichness) +
                               scale(pre_natrichness) +
                               scale(CHJU) +
                               scale(BRTE) +
                               scale(N_ug.g.instant_2022Spring) +
                               scale(N_ug.g.instant_2021Fall) +
                               scale(Heatload) +
                               scale(slm.N.22sp) +
                               
                               scale(watercontent_g.g.instant_2022Spring) + 
                               scale(slm.wc.s22) +
                             scale(EPBR3) + 
                             scale(BRAR5)+
                             (1 | Site), 
                           data = subset(natabsdf_soil2,
                                         Sprayed=="Yes"),
                           warmup = 1000, iter = 2000, chains = 4, seed = 123,
                           control = list(adapt_delta = 0.999, 
                                          max_treedepth = 13))


#
## MODELS - Composition #####
#RESILIENCE based on composition
resil_modr_wat_B <- brm(LRR.resilience ~
                          scale(pre_invrichness) +
                          scale(pre_natrichness) +
                          scale(CHJU) +
                          scale(BRTE) +
                          scale(N_ug.g.instant_2022Spring) +
                          scale(N_ug.g.instant_2021Fall) +
                          scale(Heatload) +
                          scale(LRR.resistance)+
                          scale(slm.N.s22) +
                          
                          scale(watercontent_g.g.instant_2022Spring) + 
                          scale(slm.wc.s22) +
                        scale(EPBR3) + 
                        scale(BRAR5)+
                        (1 | Site),
                      data = subset(RRR_df,
                                    Sprayed=="Yes"),
                      warmup = 1000, iter = 2000, chains = 4, seed = 123,
                      control = list(adapt_delta = 0.999, max_treedepth = 12))


#RECOVERY based on composition
recov_modr_wat_B <- brm(LRR.recovery ~ 
                          scale(pre_invrichness) +
                          scale(pre_natrichness) +
                          scale(CHJU) +
                          scale(BRTE) +
                          scale(N_ug.g.instant_2022Spring) +
                          scale(N_ug.g.instant_2021Fall) +
                          scale(Heatload) +
                          scale(slm.N.s22) +
                          
                          scale(watercontent_g.g.instant_2022Spring) + 
                          scale(slm.wc.s22) +
                        scale(EPBR3) + 
                        scale(BRAR5)+
                        (1 | Site), 
                      data = subset(RRR_df,
                                    Sprayed=="Yes"),
                      warmup = 1000, iter = 2000, chains = 4, seed = 123,
                      control = list(adapt_delta = 0.999, max_treedepth = 15))


## Save ####

model_folder <- "data/outputs"
models <- ls(pattern = "modr_wat_B$")
for(nm in models) {
  saveRDS(get(nm), file = file.path(model_folder, paste0(nm, ".RDS"))
  )
}


