## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.6.3 Supplement F Figures:

## Purpose: This script creates:
# Supplemental figure 16: Estimated effect of diversity, dominance, and soil nitrogen on system stability when restoration-associated native plantings are included in measured of post-treatment native cover and composition;
# Supplemental figure 17:  Absolute cover of invasive and native species and restoration plantings in years pre- and post-treatment; and
# Supplemental figure 18: Interannual compositional change of sprayed and control plots. 

## Author: KED
## Updated: 11/11/2026
######

library(tidyverse)
library(marginaleffects)
library(here)
library(corrplot)
library(bayesplot)
library(ggeffects)
library(modelr)
library(tidybayes)
library(ggtext)

source(here("4.6.1.SupplementF.Data.R"))

## SupFig 16.  Estimated effect of diversity, dominance, and soil nitrogen on native cover and compositional stability when native plantings are included. ####
## Bring in Models
model_folder <- "data/outputs"
# Original models:
mlist <- list.files(model_folder, pattern = "\\modr.RDS", full.names = T)
models <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models)) {
  assign(name, models[[name]], envir = .GlobalEnv)
}
mlist <- list.files(model_folder, pattern = "\\modr_B.RDS", full.names = T)
models_B <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models_B)) {
  assign(name, models_B[[name]], envir = .GlobalEnv)
}

# Extra Cover models:
mlist <- list.files(model_folder, pattern = "\\modr_extracover.RDS", full.names = T)
models_extra <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models_extra)) {
  assign(name, models_extra[[name]], envir = .GlobalEnv)
}
mlist <- list.files(model_folder, pattern = "\\modr_extracover_B.RDS", full.names = T)
models_extra_B <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models_extra_B)) {
  assign(name, models_extra_B[[name]], envir = .GlobalEnv)
}

## Estimates 
#Resistance  
#Plantings 
ints.nat.resist <- nat_resistmodr %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Plant Composition Hypotheses",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resist <- resist_modr %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment = "Plant Composition Hypotheses",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


## Plantings Included
ints.nat.resist.extra <- nat_resistmodr_extracover %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Plant Composition Hypotheses",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resist.extra <- resist_modr_extracover %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment = "Plant Composition Hypotheses",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

# 
#Resilience 
#Plantings excluded
ints.nat.resil <- nat_resilience24_modr %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Plant Composition Hypotheses",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.resil.B <- nat_resilience24_modr_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Resource\nHypothesis",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resil <- resil_modr %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Plant Composition Hypotheses",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resil.B <- resil_modr_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Resource\nHypothesis",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

#Plantings included
ints.nat.resil.extra <- nat_resilience24_modr_extracover %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Plant Composition Hypotheses",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.resil.extra.B <- nat_resilience24_modr_extracover_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Resource\nHypothesis",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resil.extra <- resil_modr_extracover %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Plant Composition Hypotheses",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resil.extra.B <- resil_modr_extracover_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Resource\nHypothesis",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


#Recovery 
#Plantings excluded
ints.nat.reco <- nat_recovermodr %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment="Plant Composition Hypotheses",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.reco.B <- nat_recovermodr_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment="Resource\nHypothesis",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.reco <- recov_modr %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Plant Composition Hypotheses",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.reco.B <- recov_modr_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Resource\nHypothesis",
         plantings = "Plantings excluded",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

#Plantings included
ints.nat.reco.extra <- nat_recovermodr_extracover %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment="Plant Composition Hypotheses",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.reco.extra.B <- nat_recovermodr_extracover_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment="Resource\nHypothesis",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.reco.extra <- recov_modr_extracover %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE,
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Plant Composition Hypotheses",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.reco.extra.B <- recov_modr_extracover_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Resource\nHypothesis",
         plantings = "Plantings included",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))




#

n.resist.posteriors <- rbind(ints.nat.resist, ints.nat.resist.extra)
c.resist.posteriors <- rbind(ints.comp.resist,ints.comp.resist.extra)

n.resil.posteriors <- rbind(ints.nat.resil, ints.nat.resil.B, 
                          ints.nat.resil.extra, ints.nat.resil.extra.B)

c.resil.posteriors <- rbind(ints.comp.resil, ints.comp.resil.B,
                          ints.comp.resil.extra, ints.comp.resil.extra.B)
#
n.reco.posteriors <- rbind(ints.nat.reco, ints.nat.reco.B,
                         ints.nat.reco.extra, ints.nat.reco.extra.B) 
c.reco.posteriors <- rbind(ints.comp.reco, ints.comp.reco.B,
                           ints.comp.reco.extra, ints.comp.reco.extra.B) 


## Plotting 
#add metric, 
n.resist.posteriors$Metric <- "Resistance"
n.resil.posteriors$Metric <- "Resilience"
n.reco.posteriors$Metric <- "Recovery"
#then combine 
n.posteriors <- rbind(n.resist.posteriors, n.resil.posteriors, n.reco.posteriors)
#rename variables
n.posteriors <- n.posteriors %>%
  mutate(.variable = recode(.variable, 
                            b_scalepre_invrichness = "Pre-treatment<br>Invasive Richness",
                            b_scalepre_natrichness = "Pre-treatment<br>Native Richness",
                            b_scaleCHJU = "Pre-treatment<br>*C. juncea* Cover",
                            b_scaleBRTE = "Pre-treatment<br>*B. tectorum* Cover",
                            b_scaleN_ug.g.instant_2022Spring = "Post-treatment<br>PAN"
  ))

#make fix ordering of factors
n.posteriors$plantings <- factor(n.posteriors$plantings, 
                              levels = c("Plantings included",
                                         "Plantings excluded"))
n.posteriors$Metric <- factor(n.posteriors$Metric, 
                            levels = c("Resistance", 
                                       "Resilience",
                                       "Recovery"))
n.posteriors$.variable <- factor(n.posteriors$.variable,
                               levels = c("Post-treatment<br>PAN",
                                          "Pre-treatment<br>*C. juncea* Cover", "Pre-treatment<br>*B. tectorum* Cover",
                                          "Pre-treatment<br>Native Richness", "Pre-treatment<br>Invasive Richness"))

supfig16a <- ggplot(n.posteriors, aes(y =.variable,
                                   color=plantings,
                                   alpha = nonzero,
                                   shape=plantings)) +
  geom_vline(xintercept=0, linetype="dashed", color="grey60") +
  geom_linerange(aes(xmin = .lower, xmax = .upper), linewidth = 0.7,
                 position=position_dodge(width = 0.5)) +
  geom_point(aes(x=.value, fill = plantings), size=2.25,
             position=position_dodge(width = 0.5)) +
  
  scale_shape_manual(breaks = c("Plantings excluded",
                                "Plantings included"),
                     name=c("Response variable"),
                     values=c(22,23)) +
  scale_alpha_manual(values=c(0.5, 1), guide="none") +
  scale_fill_manual(breaks = c("Plantings excluded",
                               "Plantings included"),
                    name=c("Response variable"),
                    values=c("#228833","#85d872ff")) +
  scale_color_manual(breaks = c("Plantings excluded",
                                "Plantings included"),
                     name=c("Response variable"),
                     values=c("#228833","#85d872ff")) +
  
  ylab("") +
  xlab("Estimated effect on response") + 
  theme_bw() + 
  facet_grid(adjustment~Metric, scales=c("free"), space="free_y") + 
  theme(legend.title = element_blank(),
        axis.title.x = element_text(size = 14),
        axis.text.y = element_markdown(size = 14),
        axis.text.x = element_text(size = 10.5),
        legend.text = element_text(size = 14),
        strip.text.x = element_text(size = 14), 
        strip.text.y = element_blank(),
        legend.position = "inside",
        legend.justification.inside = c(0.025,0.025)) 
#




#add metric, 
c.resist.posteriors$Metric <- "Resistance"
c.resil.posteriors$Metric <- "Resilience"
c.reco.posteriors$Metric <- "Recovery"
#then combine 
c.posteriors <- rbind(c.resist.posteriors, c.resil.posteriors, c.reco.posteriors)
#rename variables
c.posteriors <- c.posteriors %>%
  mutate(.variable = recode(.variable, 
                            b_scalepre_invrichness = "Pre-treatment<br>Invasive Richness",
                            b_scalepre_natrichness = "Pre-treatment<br>Native Richness",
                            b_scaleCHJU = "Pre-treatment<br>*C. juncea* Cover",
                            b_scaleBRTE = "Pre-treatment<br>*B. tectorum* Cover",
                            b_scaleN_ug.g.instant_2022Spring = "Post-treatment<br>PAN"
  ))

#make fix ordering of factors
c.posteriors$plantings <- factor(c.posteriors$plantings, 
                                 levels = c("Plantings included",
                                            "Plantings excluded"))
c.posteriors$Metric <- factor(c.posteriors$Metric, 
                              levels = c("Resistance", 
                                         "Resilience",
                                         "Recovery"))
c.posteriors$.variable <- factor(c.posteriors$.variable,
                                 levels = c("Post-treatment<br>PAN", 
                                            "Pre-treatment<br>*C. juncea* Cover", "Pre-treatment<br>*B. tectorum* Cover",
                                            "Pre-treatment<br>Native Richness", "Pre-treatment<br>Invasive Richness"))

supfig16b <- ggplot(c.posteriors, aes(y =.variable,
                                      color=plantings,
                                      alpha = nonzero,
                                      shape=plantings)) +
  geom_vline(xintercept=0, linetype="dashed", color="grey60") +
  geom_linerange(aes(xmin = .lower, xmax = .upper), linewidth = 0.7,
                 position=position_dodge(width = 0.5)) +
  geom_point(aes(x=.value, fill = plantings), size=2.25,
             position=position_dodge(width = 0.5)) +
  
  scale_shape_manual(breaks = c("Plantings excluded",
                                "Plantings included"),
                     name=c("Response variable"),
                     values=c(24,25)) +
  scale_alpha_manual(values=c(0.5, 1), guide="none") +
  scale_fill_manual(breaks = c("Plantings excluded",
                               "Plantings included"),
                    name=c("Response variable"),
                    values=c("#4477AA","#a1a1e2ff")) +
  scale_color_manual(breaks = c("Plantings excluded",
                                "Plantings included"),
                     name=c("Response variable"),
                     values=c("#4477AA","#a1a1e2ff")) +
  
  ylab("") +
  xlab("Estimated effect on response") + 
  scale_y_discrete(labels = c("Post-treatment<br>PAN   ", 
                              "Pre-treatment<br>PAN  ",
                              "Pre-treatment <br> *C. juncea* Cover", 
                              "Pre-treatment <br> *B. tectorum* Cover",
                              "Pre-treatment <br> Native Richness", 
                              "Pre-treatment <br> Invasive Richness")) +
  theme_bw() + 
  facet_grid(adjustment~Metric, scales=c("free"), space="free_y") + 
  theme(legend.title = element_blank(),
        axis.title.x = element_text(size = 14),
        axis.text.y = element_markdown(size = 14),
        axis.text.x = element_text(size = 10.5),
        legend.text = element_text(size = 14),
        strip.text.x = element_text(size = 14), 
        strip.text.y = element_blank(),
        legend.position = "inside",
        legend.justification.inside = c(0.025,0.025)) 
#

#combine/stack plots 
supfig16 <- plot_grid(supfig16a, supfig16b, 
          labels = c("a", "b"),
          nrow=2)

ggsave(plot = supfig16,
       file = "figures/supfig16.png",
       width = 9.5, height = 9, unit = c("in"), dpi = 400)


## SupFig 17. Absolute cover of invasive and native species and restoration plantings #####

supfig17 <- df_divcov %>% 
  mutate(Sprayed = ifelse(Sprayed == "Yes", "Sprayed", "Control")) %>%
  select(Site, Plot, Sprayed, Year, invcover_abs, natcover_abs, natexcover_abs) %>%
  mutate(plantingcover_abs = natexcover_abs - natcover_abs) %>%
  mutate(plantingcover_abs = ifelse(Year == 2021, NA, plantingcover_abs)) %>%
  pivot_longer(cols = c(invcover_abs, natcover_abs, plantingcover_abs), names_to = "covertype", values_to = "coveramount") %>% 
  group_by(Sprayed, Year, covertype) %>% 
  reframe(mcover = mean(coveramount),
          sdcover = sd(coveramount)) %>%
  drop_na() %>%
ggplot(aes(x = Year, y = mcover, shape = Sprayed, color = covertype)) + 
  geom_point(aes(x = Year, y = mcover), 
             size = 3, position = position_dodge(width = 0.4)) + 
  geom_errorbar(aes(ymin = mcover - sdcover, ymax = mcover + sdcover), 
                width = 0, position = position_dodge(width = 0.4)) + 
  geom_path(aes(Year, mcover, color = covertype), 
            position = position_dodge(width = 0.4)) +
  scale_shape_manual(values = c(1, 17)) +
  scale_color_manual(values = c("#EE6677", "#228833", "#85d872ff")) +
  theme_bw() +
  labs(y = "Absolute Cover") + 
  guides(color = "none") +
  facet_wrap(~covertype,
             labeller = as_labeller(c(
               "invcover_abs" = "Invasive",
               "natcover_abs" = "Native",
               "plantingcover_abs" = "Restoration Plantings"))) +
  theme(axis.text = element_text(size = 14),
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 14),
        legend.title = element_blank(),
        legend.position = "inside",
        legend.position.inside = c(0.85, 0.85),
        strip.text = element_text(size = 16)) 


ggsave(plot=supfig17, file="figures/supfig17.png",
       width = 9, height = 5, unit = c("in"), dpi = 400)

#
## SupFig18. Interannual compositional change of sprayed and control plots ####

supfig18 <- interannual_compdist %>%
  mutate(Sprayed = ifelse(Sprayed == "Yes", "Sprayed", "Control")) %>%
  group_by(Sprayed, YearComp) %>%
  reframe(
    mvalue = mean(value),
    sdvalue = sd(value)
  ) %>%
  ggplot(aes(x = YearComp, y = mvalue, shape = Sprayed, group = Sprayed)) + 
  geom_point(size = 3, position = position_dodge(width = 0.4)) +
  geom_errorbar(aes(ymin = mvalue - sdvalue, ymax = mvalue + sdvalue), 
                width = 0, position = position_dodge(width = 0.4)) +
  geom_path(position = position_dodge(width = 0.4)) +
  scale_shape_manual(values = c(1, 17)) +
  theme_bw() + ylim(0,1) +
  labs(y = "Interannual Compositional Dissimilarity",
       x = "Year -> Year") + 
  theme(axis.text = element_text(size = 14),
        axis.title = element_text(size = 16),
        legend.text = element_text(size = 14),
        legend.title = element_blank(),
        legend.position = "inside",
        legend.position.inside = c(0.85, 0.85),
        strip.text = element_text(size = 16)) 

ggsave(plot=supfig18, file="figures/supfig18.png",
       width = 8, height = 6, unit = c("in"), dpi = 400)




