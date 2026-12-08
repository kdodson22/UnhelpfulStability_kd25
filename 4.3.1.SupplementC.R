## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.3.1 Supplement C

## Purpose:  This script completes posterior predictive checks for Bayesian glmms and plots the effect sizes for statistical control variables (not for causal interpretation) from models examining drivers of RRR:

## Author: K. Dodson 
## Date: Updated 8/7/2026

library(tidyverse)
library(here)
library(ggeffects)
library(cowplot)
library(bayesplot)
library(ggtext)
library(ggdist)

#data
# source(here("2.0.Models.RRR.R"))

## SupFig 8. Posterior parameter estimtates for site-level mean control variables and heat load #####
## posterior draws 
#invasive
invresist.intercept <- as.data.frame(inv_resistmodr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
        "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resistance",
         adjustment = "Plant Composition Hypotheses")

invresil.intercept <- as.data.frame(inv_resilience24_modr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resilience",
         adjustment = "Plant Composition Hypotheses")

invrecov.intercept <- as.data.frame(inv_recovermodr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Recovery",
         adjustment = "Plant Composition Hypotheses")

invresil.intercept.B <- as.data.frame(inv_resilience24_modr_B) %>%
  dplyr::select(Intercept,
                sigma,
                b_scalepre_invrichness,
                b_scalepre_natrichness,
                b_scaleCHJU,
                b_scaleBRTE,
                b_scaleN_ug.g.instant_2021Fall,
                b_scaleLRR.resistance,
                b_scaleslm.N.22sp,
                b_scaleHeatload
                ) %>%
  rename("Pre-treatment Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment Native Richness" = b_scalepre_natrichness,
         "Pre-treatment C. juncea cover" = b_scaleCHJU,
         "Pre-treatment B. tectorum cover" = b_scaleBRTE,
         "Pre-treatment PAN" = b_scaleN_ug.g.instant_2021Fall,
         "Resistance (LRR)" =  b_scaleLRR.resistance,
         "Site-Mean Post-treatment PAN" = b_scaleslm.N.22sp,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resilience",
         adjustment = "Resource\nHypothesis")

invrecov.intercept.B <- as.data.frame(inv_recovermodr_B) %>%
  dplyr::select(Intercept,
                sigma,
                b_scalepre_invrichness,
                b_scalepre_natrichness,
                b_scaleCHJU,
                b_scaleBRTE,
                b_scaleN_ug.g.instant_2021Fall,
                b_scaleslm.N.22sp,
                b_scaleHeatload ) %>%
  rename("Pre-treatment Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment Native Richness" = b_scalepre_natrichness,
         "Pre-treatment C. juncea cover" = b_scaleCHJU,
         "Pre-treatment B. tectorum cover" = b_scaleBRTE,
         "Pre-treatment PAN" = b_scaleN_ug.g.instant_2021Fall, 
         "Site-Mean Post-treatment PAN" = b_scaleslm.N.22sp,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate")%>%
  mutate(Response = "Recovery",
         adjustment = "Resource\nHypothesis")


#native
natresist.intercept <- as.data.frame(nat_resistmodr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resistance",
         adjustment = "Plant Composition Hypotheses")

natresil.intercept <- as.data.frame(nat_resilience24_modr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resilience",
         adjustment = "Plant Composition Hypotheses")

natrecov.intercept <- as.data.frame(nat_recovermodr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Recovery",
         adjustment = "Plant Composition Hypotheses")

natresil.intercept.B <- as.data.frame(nat_resilience24_modr_B) %>%
  dplyr::select(Intercept,
                sigma,
                b_scalepre_invrichness,
                b_scalepre_natrichness,
                b_scaleCHJU,
                b_scaleBRTE,
                b_scaleN_ug.g.instant_2021Fall,
                b_scaleLRR.resistance,
                b_scaleslm.N.22sp,
                b_scaleHeatload
  ) %>%
  rename("Pre-treatment Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment Native Richness" = b_scalepre_natrichness,
         "Pre-treatment C. juncea cover" = b_scaleCHJU,
         "Pre-treatment B. tectorum cover" = b_scaleBRTE,
         "Pre-treatment PAN" = b_scaleN_ug.g.instant_2021Fall,
         "Resistance (LRR)" =  b_scaleLRR.resistance,
         "Site-Mean Post-treatment PAN" = b_scaleslm.N.22sp,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resilience",
         adjustment = "Resource\nHypothesis")

natrecov.intercept.B <- as.data.frame(nat_recovermodr_B) %>%
  dplyr::select(Intercept,
                sigma,
                b_scalepre_invrichness,
                b_scalepre_natrichness,
                b_scaleCHJU,
                b_scaleBRTE,
                b_scaleN_ug.g.instant_2021Fall,
                b_scaleslm.N.22sp,
                b_scaleHeatload ) %>%
  rename("Pre-treatment Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment Native Richness" = b_scalepre_natrichness,
         "Pre-treatment C. juncea cover" = b_scaleCHJU,
         "Pre-treatment B. tectorum cover" = b_scaleBRTE,
         "Pre-treatment PAN" = b_scaleN_ug.g.instant_2021Fall, 
         "Site-Mean Post-treatment PAN" = b_scaleslm.N.22sp,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate")%>%
  mutate(Response = "Recovery",
         adjustment = "Resource\nHypothesis")

#compositon
resist.intercept <- as.data.frame(resist_modr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resistance",
         adjustment = "Plant Composition Hypotheses")

resil.intercept <- as.data.frame(resil_modr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resilience",
         adjustment = "Plant Composition Hypotheses")

recov.intercept <- as.data.frame(recov_modr) %>%
  dplyr::select(Intercept,
                sigma,
                b_scaleslmr.inv,
                b_scaleslmr.nat,
                b_scaleHeatload,
                b_scaleslm.brte,
                b_scaleslm.chju,
                b_scaleHeatload) %>%
  rename("Site-Mean C. juncea cover" = b_scaleslm.chju,
         "Site-Mean B. tectorum cover" = b_scaleslm.brte,
         "Site-Mean Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean Native Richness" = b_scaleslmr.nat,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean C. juncea cover`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Recovery",
         adjustment = "Plant Composition Hypotheses")

resil.intercept.B <- as.data.frame(resil_modr_B) %>%
  dplyr::select(Intercept,
                sigma,
                b_scalepre_invrichness,
                b_scalepre_natrichness,
                b_scaleCHJU,
                b_scaleBRTE,
                b_scaleN_ug.g.instant_2021Fall,
                b_scaleLRR.resistance,
                b_scaleslm.N.s22,
                b_scaleHeatload
  ) %>%
  rename("Pre-treatment Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment Native Richness" = b_scalepre_natrichness,
         "Pre-treatment C. juncea cover" = b_scaleCHJU,
         "Pre-treatment B. tectorum cover" = b_scaleBRTE,
         "Pre-treatment PAN" = b_scaleN_ug.g.instant_2021Fall,
         "Resistance (LRR)" =  b_scaleLRR.resistance,
         "Site-Mean Post-treatment PAN" = b_scaleslm.N.s22,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "Resilience",
         adjustment = "Resource\nHypothesis")

recov.intercept.B <- as.data.frame(recov_modr_B) %>%
  dplyr::select(Intercept,
                sigma,
                b_scalepre_invrichness,
                b_scalepre_natrichness,
                b_scaleCHJU,
                b_scaleBRTE,
                b_scaleN_ug.g.instant_2021Fall,
                b_scaleslm.N.s22,
                b_scaleHeatload ) %>%
  rename("Pre-treatment Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment Native Richness" = b_scalepre_natrichness,
         "Pre-treatment C. juncea cover" = b_scaleCHJU,
         "Pre-treatment B. tectorum cover" = b_scaleBRTE,
         "Pre-treatment PAN" = b_scaleN_ug.g.instant_2021Fall, 
         "Site-Mean Post-treatment PAN" = b_scaleslm.N.s22,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate")%>%
  mutate(Response = "Recovery",
         adjustment = "Resource\nHypothesis")

## combine 
inv.intercepts <- rbind(invresist.intercept, invresil.intercept, invrecov.intercept,
                        invresil.intercept.B, invrecov.intercept.B)
nat.intercepts <- rbind(natresist.intercept, natresil.intercept, natrecov.intercept,
                        natresil.intercept.B, natrecov.intercept.B)
com.intercepts <- rbind(resist.intercept, resil.intercept, recov.intercept,
                        resil.intercept.B, recov.intercept.B)

inv.intercepts$Type <- "Invasive Cover"
nat.intercepts$Type <- "Native Cover"
com.intercepts$Type <- "Composition"

intercepts.df <- inv.intercepts %>% full_join(nat.intercepts) %>% full_join(com.intercepts)

intercepts.df$Response <- factor(intercepts.df$Response,
                                 levels = c( "Resistance", "Resilience", "Recovery"))
intercepts.df$parameter <- factor(intercepts.df$parameter,
                                  levels = c("Heat load",
                                             "Resistance (LRR)",
                                             "Pre-treatment C. juncea cover",
                                             "Pre-treatment B. tectorum cover",
                                             "Pre-treatment Native Richness",
                                             "Pre-treatment Invasive Richness",
                                             "Site-Mean Post-treatment PAN",
                                             "Pre-treatment PAN",

                                             "Site-Mean C. juncea cover",
                                             "Site-Mean B. tectorum cover",
                                             "Site-Mean Native Richness",
                                             "Site-Mean Invasive Richness",
                                             "sigma",
                                             "Intercept"))

## plot 
supfig8 <- ggplot(intercepts.df,
       aes(x=estimate, y=parameter, color=Type)) +
  geom_vline(xintercept=0, color="grey60", linetype=2)+
  stat_pointinterval(.width = c(0.50, 0.90), position=position_dodge(width=0.6)) + 
  ylab("") + xlab("Estimated effect on Response") + 
  scale_color_manual(breaks = c("Invasive Cover", "Native Cover", "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228833","#4477AA")) +
  
  facet_grid(adjustment~Response, scales=c("free"), space="free_y") + 
  theme_bw() + 
  theme(legend.title = element_blank(),
        axis.title.x = element_text(size = 14),
        axis.text.y = element_text(size = 12),
        legend.text = element_text(size = 12),
        strip.text.x = element_text(size = 12), 
        strip.text.y = element_blank(),
        legend.position = "inside",
        legend.justification.inside = c(0.025,0.025) ) 

supfig8

ggsave(plot = supfig8,
       file = "figures/supfig8.png",
       width = 8, height = 8, unit = c("in"), dpi = 450)


## SupFig 9. Posterior predictive checks. #####
pp_theme <-  theme(legend.position = "none",
                   aspect.ratio = 1/1,
                   axis.text = element_text(size = 12))

pp1 <- pp_check(inv_resistmodr) + theme_light() + pp_theme
pp2 <- pp_check(inv_resilience24_modr)  + theme_light() + pp_theme
pp3 <- pp_check(inv_resilience24_modr_B)  + theme_light() + pp_theme
pp4 <- pp_check(inv_recovermodr)  + theme_light() + pp_theme
pp5 <- pp_check(inv_recovermodr_B)  + theme_light() + pp_theme

pp6 <- pp_check(nat_resistmodr) + theme_light() + pp_theme
pp7 <- pp_check(nat_resilience24_modr) + theme_light() + pp_theme
pp8 <- pp_check(nat_resilience24_modr_B)  + theme_light() + pp_theme
pp9 <- pp_check(nat_recovermodr) + theme_light() + pp_theme
pp10 <- pp_check(nat_recovermodr_B)  + theme_light() + pp_theme

pp11 <- pp_check(resist_modr) + xlim(-8, 5) + theme_light() + pp_theme
pp12 <- pp_check(resil_modr) + theme_light() + pp_theme
pp13 <- pp_check(resil_modr_B)  + theme_light() + pp_theme
pp14 <- pp_check(recov_modr) + theme_light() + pp_theme
pp15 <- pp_check(recov_modr_B)  + theme_light() + 
        theme(aspect.ratio = 1/1, axis.text = element_text(size = 12))

supfig9 <- plot_grid(pp1, pp2, pp3, pp4, pp5,
                     pp6, pp7, pp8, pp9, pp10,
                     pp11, pp12, pp13, pp14, pp15,
          align = "hv",
          labels = c("a", "b", " c", "d","e",
                     " f", "g","h"," i", " j",
                     "k", " l", "m", "n", "o"),
          nrow=3,
          hjust=-2)
supfig9

ggsave(plot = supfig9,
       file = "figures/supfig9.png",
       width = 12, height = 6, unit = c("in"), dpi = 450)

