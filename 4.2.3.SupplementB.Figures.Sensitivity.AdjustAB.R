## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.2.3. Supplement B Figures Sensitivity Adjust A & B:

## Purpose: This script generates Supplementary Figure 5: Coefficient plot for the robustness checks for estimates of species richness and dominant species (Adjustment Set A), while controlling for additional possible confounders: pre-treatment soil nitrogen, water content, and other dominant species. 
# and Supplementary Figure 6: Treatment effect on soil water content.
#####

## Author: K. Dodson 
## Date: Updated 12/1/2026


library(tidyverse)
library(marginaleffects)
library(here)
library(corrplot)
library(bayesplot)
library(ggdist)
library(ggeffects)
library(modelr)
library(tidybayes)
library(ggtext)

## SupFig 6. Sensitivity analysis to evaluate changes in estimated effect of diversity, dominance, and soil nitrogen with additional plot-level controls, including soil water content  ####
## Bring in Models
model_folder <- "data/outputs"
# Adjustment set A models:
mlist <- list.files(model_folder, pattern = "\\modr_wat.RDS", full.names = T)
models <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models)) {
  assign(name, models[[name]], envir = .GlobalEnv)
}

# Adjustment set B models:
mlist <- list.files(model_folder, pattern = "\\modr_wat_B.RDS", full.names = T)
models_B <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models_B)) {
  assign(name, models_B[[name]], envir = .GlobalEnv)
}


## Extract posterior parameter estimates from each model fit and combine for plotting: 
#Resistance 
ints.inv.resist <- inv_resistmodr_wat %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Invasive Cover",
         adjustment = "Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 & 
                            .upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.resist <- nat_resistmodr_wat%>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resist <- resist_modr_wat %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment = "Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


resist.posteriors <- rbind(ints.inv.resist, ints.nat.resist, ints.comp.resist)

#Resilience 
ints.inv.resil <- inv_resilience24_modr_wat %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Invasive Cover",
         adjustment = "Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 & 
                            .upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.inv.resil.B <- inv_resilience24_modr_wat_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Invasive Cover",
         adjustment = "Resource\nHypothesis",
         nonzero = ifelse(.lower>0 & 
                            .upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


ints.nat.resil <- nat_resilience24_modr_wat%>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.resil.B <- nat_resilience24_modr_wat_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment = "Resource\nHypothesis",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resil <- resil_modr_wat %>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.resil.B <- resil_modr_wat_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Resource\nHypothesis",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


resil.posteriors <- rbind(ints.inv.resil, ints.nat.resil, ints.comp.resil,
                          ints.inv.resil.B, ints.nat.resil.B, ints.comp.resil.B)

#Recovery
ints.inv.reco <- inv_recovermodr_wat%>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Invasive Cover",
         adjustment="Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 & 
                            .upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.inv.reco.B <- inv_recovermodr_wat_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Invasive Cover",
         adjustment="Resource\nHypothesis",
         nonzero = ifelse(.lower>0 & 
                            .upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


ints.nat.reco <- nat_recovermodr_wat%>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment="Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.nat.reco.B <- nat_recovermodr_wat_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Native Cover",
         adjustment="Resource\nHypothesis",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.reco <- recov_modr_wat%>%
  gather_draws(b_scalepre_invrichness,
               b_scalepre_natrichness,
               b_scaleCHJU,
               b_scaleBRTE
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Plant Composition Hypotheses",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))

ints.comp.reco.B <- recov_modr_wat_B %>%
  gather_draws(b_scaleN_ug.g.instant_2022Spring
  ) %>%
  median_qi(.width=c(0.9)) %>%
  mutate(response = "Composition",
         adjustment="Resource\nHypothesis",
         nonzero = ifelse(.lower>0 &.upper>0, "nonzero",
                          ifelse(.lower<0 & .upper<0,
                                 "nonzero", "contains.zero")))


reco.posteriors <- rbind(ints.inv.reco, ints.nat.reco, ints.comp.reco,
                         ints.inv.reco.B, ints.nat.reco.B, ints.comp.reco.B)


## Organization and Renaming 
resist.posteriors$Metric <- "Resistance"
resil.posteriors$Metric <- "Resilience"
reco.posteriors$Metric <- "Recovery"

#combine 
posteriors <- rbind(resist.posteriors, resil.posteriors, reco.posteriors)
#rename variables
posteriors <- posteriors %>%
  mutate( .variable = recode(.variable, 
                             b_scalepre_invrichness = "Pre-treatment<br>Invasive Richness",
                             b_scalepre_natrichness = "Pre-treatment<br>Native Richness",
                             b_scaleCHJU = "Pre-treatment<br>*C. juncea* Cover",
                             b_scaleBRTE = "Pre-treatment<br>*B. tectorum* Cover",
                             b_scaleN_ug.g.instant_2022Spring = "Post-treatment<br>PAN"
                             
  ))

#make response a factor to fix order
posteriors$response <- factor(posteriors$response, 
                              levels = c("Composition", 
                                         "Native Cover",
                                         "Invasive Cover"))
posteriors$Metric <- factor(posteriors$Metric, 
                            levels = c("Resistance", 
                                       "Resilience",
                                       "Recovery"))
posteriors$.variable <- factor(posteriors$.variable,
                               levels = c(
                                          "Post-treatment<br>PAN", 
                                          "Pre-treatment<br>*C. juncea* Cover", 
                                          "Pre-treatment<br>*B. tectorum* Cover",
                                          "Pre-treatment<br>Native Richness", 
                                          "Pre-treatment<br>Invasive Richness"))

## Plot 
supfig6 <- 
  ggplot(posteriors, aes(y =.variable,
                                   color = response,
                                   alpha = nonzero,
                                   shape = response)) +
  geom_vline(xintercept=0, linetype="dashed", color="grey60") +
  geom_linerange(aes(xmin = .lower, xmax = .upper), linewidth = 0.7,
                 position=position_dodge(width = 0.5)) +
  geom_point(aes(x=.value, fill = response), size=2.25,
             position=position_dodge(width = 0.5)) +
  scale_shape_manual(breaks = c("Invasive Cover", 
                                "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c(21, 22, 24)) +
  scale_alpha_manual(values=c(0.5, 1), guide="none") +
  scale_fill_manual(breaks = c("Invasive Cover", "Native Cover",
                               "Composition"),
                    name=c("Response variable"),
                    values=c("#EE6677", "#228833","#4477AA")) +
  scale_color_manual(breaks = c("Invasive Cover", "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228833","#4477AA")) +
  ylab("") +
  xlab("Estimated effect on response") + 
  theme_bw() + facet_grid(adjustment~Metric, scales=c("free"), space="free_y") + 
  theme(legend.title = element_blank(),
        axis.title.x = element_text(size = 14),
        axis.text.y = element_markdown(size = 14),
        axis.text.x = element_text(size = 10.5),
        legend.text = element_text(size = 14),
        strip.text.x = element_text(size = 14), 
        strip.background.y = element_blank(),
        strip.text.y = element_blank(),
        legend.position = "none",
        legend.justification.inside = c(0.025,0.025)) 
supfig6

ggsave(plot = supfig6,
       file = "figures/supfig6.png",
       width = 7.5, height = 4.5, unit = c("in"), dpi = 450)

#

## SupFig 7. Soil water content treatment effect. #####
supfig7 <-
  soildata2 %>%
  mutate(Site = as.factor(Site),
         Plot = as.factor(Plot)) %>%
  left_join(subset(df_divcov, Year == 2021), by = join_by(Site, Plot)) %>%
  filter(Year_Season == "2021Fall" |
           Year_Season == "2022Spring") %>%
  group_by(Year_Season, Sprayed) %>%
  summarise(WC = mean(watercontent_g.g.instant),
            sd = sd(watercontent_g.g.instant)) %>%
  ggplot(aes(Year_Season, WC)) +
  geom_point(aes(color = Sprayed), size = 4,
             position = position_dodge(width = 0.25)) +
  geom_errorbar(aes(x = Year_Season,
                    ymin = WC - sd, ymax = WC + sd, 
                    color = Sprayed), width = 0.25,
                position = position_dodge(width = 0.25))+
  geom_path(aes(group = Sprayed, color = Sprayed),
            position = position_dodge(width = 0.25)) +
  scale_x_discrete(labels = c("Fall 2021
Pre-treatment",
                              "Spring 2022
Post-treatment")) +
  scale_color_manual(name = "Treatment",
                     labels = c("Control", "Treatment"),
                     values = c("#4477AA", "#CCBB44")) +
  xlab("") + ylab("Soil Water Content 
(g water / g soil)") + ylim(0, 0.08) +
  theme_bw() + theme(aspect.ratio = 1/1,
                     legend.title = element_blank(),
                     legend.position = "inside",
                     legend.position.inside = c(0.8, 0.9),
                     axis.text.x = element_text(size = 16),
                     axis.text.y = element_text(size = 12),
                     legend.text = element_text(size = 16),
                     axis.title =  element_text(size = 16))

ggsave(plot = supfig7,
       file = "figures/supfig7.png",
       width = 6, height = 6, unit = c("in"), dpi = 450)

