## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.6.2 Supplement F Models:

## Purpose: This script fits an alternate model specification: Estimated effect of diversity, dominance, and soil nitrogen on system stability when restoration-associated native plantings are included in measured of post-treatment native cover and composition

## Author: KED
## Updated: 11/11/2026
######

library(tidyverse)
library(here)
library(brms)
library(tidybayes)
#

source(here("4.6.1.SupplementF.Data.R"))

### MODELS - Native Cover #####
## Adjustment A
# RESISTANCE based on native cover
nat_resistmodr_extracover <- brm(LRR.resistance ~ 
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
                               data = subset(extranatabsdf_soil2,
                                             Sprayed=="Yes"), 
                               warmup = 1000, iter = 2000, chains = 4, seed = 123,
                               control = list(adapt_delta = 0.999, max_treedepth = 12))

#RESILIENCE (2024)  based on native cover
nat_resilience24_modr_extracover <- brm(LRR.resilience24 ~ 
                                          scale(pre_invrichness) +
                                          scale(pre_natrichness) +
                                          scale(CHJU) +
                                          scale(BRTE) +
                                          scale(slm.brte) +
                                          scale(slm.chju) +
                                          scale(slmr.inv) +
                                          scale(slmr.nat) +
                                          scale(Heatload) +
                                          scale(LRR.resistance) +
                                          (1 | Site), 
                                      data = subset(extranatabsdf_soil2,
                                                    Sprayed=="Yes"),
                                      warmup = 1000, iter = 2000, chains = 4, seed = 123, 
                                      control = list(adapt_delta = 0.999, 
                                                     max_treedepth = 12))

#RECOVERY based on native cover
nat_recovermodr_extracover <- brm(LRR.recovery ~ 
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
                                data = subset(extranatabsdf_soil2,
                                              Sprayed=="Yes"),
                                warmup = 1000, iter = 2000, chains = 4, seed = 123,
                                control = list(adapt_delta = 0.999, 
                                               max_treedepth = 12))
##Adjustment B
## #RESILIENCE (2024)  based on native cover
nat_resilience24_modr_extracover_B <- brm(LRR.resilience24 ~ 
                                            scale(pre_invrichness) +
                                            scale(pre_natrichness) +
                                            scale(CHJU) +
                                            scale(BRTE) +
                                            scale(N_ug.g.instant_2022Spring) +
                                            scale(N_ug.g.instant_2021Fall) +
                                            scale(Heatload) +
                                            scale(LRR.resistance) +
                                            scale(slm.N.22sp) +
                                            (1 | Site), 
                                        data = subset(extranatabsdf_soil2,
                                                      Sprayed=="Yes"),
                                        warmup = 1000, iter = 2000, chains = 4, seed = 123, 
                                        control = list(adapt_delta = 0.999, 
                                                       max_treedepth = 12))

#RECOVERY based on native cover
nat_recovermodr_extracover_B <- brm(LRR.recovery ~ 
                                      scale(pre_invrichness) +
                                      scale(pre_natrichness) +
                                      scale(CHJU) +
                                      scale(BRTE) +
                                      scale(N_ug.g.instant_2022Spring) +
                                      scale(N_ug.g.instant_2021Fall) +
                                      scale(Heatload) +
                                      scale(slm.N.22sp) +
                                      (1 | Site), 
                                  data = subset(extranatabsdf_soil2,
                                                Sprayed=="Yes"),
                                  warmup = 1000, iter = 2000, chains = 4, seed = 123,
                                  control = list(adapt_delta = 0.999, 
                                                 max_treedepth = 12))

### MODELS - Composition #####
##Adjustment A
#RESISTANCE based on composition
resist_modr_extracover <- brm(LRR.resistance ~ 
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
                   data = subset(RRRo_df,
                                 Sprayed=="Yes"),
                   warmup = 1000, iter = 2000, chains = 4, seed = 123,
                   control = list(adapt_delta = 0.999))


#RESILIENCE based on composition
resil_modr_extracover <- brm(LRR.resilience ~
                               scale(pre_invrichness) +
                               scale(pre_natrichness) +
                               scale(CHJU) +
                               scale(BRTE) +
                               scale(slm.brte) +
                               scale(slm.chju) +
                               scale(slmr.inv) +
                               scale(slmr.nat) +
                               scale(Heatload) +
                               scale(LRR.resistance) +
                               (1 | Site),
                  data = subset(RRRo_df,
                                Sprayed=="Yes"),
                  warmup = 1000, iter = 2000, chains = 4, seed = 123,
                  control = list(adapt_delta = 0.999, max_treedepth = 12))


#RECOVERY based on composition
recov_modr_extracover <- brm(LRR.recovery ~  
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
                  data = subset(RRRo_df,
                                Sprayed=="Yes"),
                  warmup = 1000, iter = 2000, chains = 4, seed = 123,
                  control = list(adapt_delta = 0.999, max_treedepth = 12))


##Adjustment B
#RESILIENCE based on composition
resil_modr_extracover_B <- brm(LRR.resilience ~
                                 scale(pre_invrichness) +
                                 scale(pre_natrichness) +
                                 scale(CHJU) +
                                 scale(BRTE) +
                                 scale(N_ug.g.instant_2022Spring) +
                                 scale(N_ug.g.instant_2021Fall) +
                                 scale(Heatload) +
                                 scale(LRR.resistance)+
                                 scale(slm.N.s22) +
                                 (1 | Site),
                             data = subset(RRRo_df,
                                           Sprayed=="Yes"),
                             warmup = 1000, iter = 2000, chains = 4, seed = 123,
                             control = list(adapt_delta = 0.999, max_treedepth = 12))


#RECOVERY based on composition
recov_modr_extracover_B <- brm(LRR.recovery ~ 
                                 scale(pre_invrichness) +
                                 scale(pre_natrichness) +
                                 scale(CHJU) +
                                 scale(BRTE) +
                                 scale(N_ug.g.instant_2022Spring) +
                                 scale(N_ug.g.instant_2021Fall) +
                                 scale(Heatload) +
                                 scale(slm.N.s22) +
                                 (1 | Site), 
                             data = subset(RRRo_df,
                                           Sprayed=="Yes"),
                             warmup = 1000, iter = 2000, chains = 4, seed = 123,
                             control = list(adapt_delta = 0.999, max_treedepth = 12))


#####
model_folder <- "data/outputs"
#save adjustA
models <- ls(pattern = "modr_extracover$")
for(nm in models) {
  saveRDS(get(nm), file = file.path(model_folder, paste0(nm, ".RDS"))
  )
}
#save adjustB
models <- ls(pattern = "modr_extracover_B$")
for(nm in models) {
  saveRDS(get(nm), file = file.path(model_folder, paste0(nm, ".RDS"))
  )
}
