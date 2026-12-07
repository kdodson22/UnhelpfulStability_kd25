## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.4.2. Supplement D Figures:

## Purpose:  This script generates Supplementary Figures 10-12 #####

## Author: K. Dodson 
## Date: Updated 12/1/2025

library(tidyverse)
library(here)
library(ggeffects)
library(cowplot)
library(bayesplot)
library(modelr)
library(ggtext)
library(ggdist)

#data
# source(here("2.1.Models.Correlation"))
# source(here("4.4.1.SupplementD.Models.R"))

ic_recov_model <- readRDS("data/outputs/ic_recov_model.RDS")
in_recov_model <- readRDS("data/outputs/in_recov_model.RDS")
recovdiff_mod <- readRDS("data/outputs/recovdiff_mod.RDS")
recovdiff_mod_B <- readRDS("data/outputs/recovdiff_mod_b.RDS")

model_folder <- "data/outputs"
mlist <- list.files(model_folder, pattern = "\\_model.RDS", full.names = T)
models <- setNames(lapply(mlist, readRDS), tools::file_path_sans_ext(basename(mlist)))
for (name in names(models)) {
  assign(name, models[[name]], envir = .GlobalEnv)
}

in_recovdiff_mod <- readRDS(file = "in_recovdiff_mod.RDS")
in_recovdiff_mod_B <- readRDS(file = "in_recovdiff_mod_B.RDS")

## SupFig 10.  Relationship between stability metrics within invasive plant cover stability framework. #####
## Invasive cover
iresist_df <- datagrid(model = i_resistxresil_model,
                       ifunc_resistance = seq_range(cor_df_yes$ifunc_resistance, 
                                                    100))
iresist_pred <- predictions(i_resistxresil_model, 
                            newdata = iresist_df,
                            conf_level = 0.9)
iresist_pred <- iresist_pred %>%
  select(estimate:conf.high, 
         ifunc_resistance)

## Native cover
nresist_df <- datagrid(model = n_resistxresil_model,
                       nfunc_resistance = seq_range(cor_df_yes$nfunc_resistance, 
                                                    100))
nresist_pred <- predictions(n_resistxresil_model, 
                            newdata = nresist_df,
                            conf_level = 0.9)
nresist_pred <- nresist_pred %>%
  select(estimate:conf.high, 
         nfunc_resistance)


## Composition
cresist_df <- datagrid(model = c_resistxresil_model,
                       comp_resistance = seq_range(cor_df_yes$comp_resistance, 
                                                   100))
cresist_pred <- predictions(c_resistxresil_model, 
                            newdata = cresist_df,
                            conf_level = 0.9)
cresist_pred <- cresist_pred %>%
  select(estimate:conf.high, 
         comp_resistance)


## Plots 
corrtheme <- theme(aspect.ratio = 1/1,
                   axis.title = element_text(size = 14),
                   plot.caption = element_text(size = 14)) 

i_resistxresil_plot <- ggplot(iresist_pred, aes(x = ifunc_resistance)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(ifunc_resistance, ifunc_resilience)) +
  xlab("Resistance") +
  ylab("Resilience") +
  theme_bw() +
  labs(caption = paste("R\u00b2 = ", round(i_resistxresil_r2[1,1], 2),
                       "\n \u03b2 =", round(i_resistxresil_coef[2,1], 2))) +
  corrtheme

n_resistxresil_plot <- ggplot(nresist_pred, aes(x = nfunc_resistance)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(nfunc_resistance, nfunc_resilience)) +
  xlab("Resistance") +
  ylab("Resilience") +
  theme_bw() +
  labs(caption = paste("R\u00b2 = ", round(n_resistxresil_r2[1,1], 2),
                       "\n \u03b2 =", round(n_resistxresil_coef[2,1], 2))) +
  corrtheme

c_resistxresil_plot <- ggplot(cresist_pred, aes(x = comp_resistance)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(comp_resistance, comp_resilience)) +
  xlab("Resistance") +
  ylab("Resilience") +
  theme_bw() +
  labs(caption = paste("R\u00b2 = ", round(c_resistxresil_r2[1,1], 2),
                       "\n \u03b2 =", round(c_resistxresil_coef[2,1], 2))) +
  corrtheme

supfig10 <- plot_grid(i_resistxresil_plot, n_resistxresil_plot, c_resistxresil_plot,
                     labels = c("a", "b", "c"), nrow = 1, align = "hv")
supfig10
ggsave(supfig10, file = "figures/supfig10.png",
       width = 8, height = 4, unit = c("in"), dpi = 450)


## SupFig11. Estimated effect on response of site-level mean control variables and heat load #####
## Invasive and Compositional Recovery Residuals 
## posterior draws for adjustmentA
ic_recovresid.intercept.A <- as.data.frame(recovdiff_mod) %>%
  dplyr::select(b_Intercept,
                b_scalepre_invrichness:b_scaleHeatload) %>%
  rename("Intercept" = b_Intercept,
         "Pre-treatment<br>Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment<br>Native Richness" = b_scalepre_natrichness,
         "Pre-treatment<br>*C. juncea* Cover" = b_scaleCHJU,
         "Pre-treatment<br>*B. tectorum* Cover" = b_scaleBRTE,
         "Site-Mean<br>Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean<br>Native Richness" = b_scaleslmr.nat,
         "Site-Mean<br>*C. juncea* Cover" = b_scaleslm.chju,
         "Site-Mean<br>*B. tectorum* Cover" = b_scaleslm.brte,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "InvasivexComposition Residual",
         adjustment="Adjustment Set A")

## posterior draws for adjustmentB
ic_recovresid.intercept.B <- as.data.frame(recovdiff_mod_B) %>%
  dplyr::select(b_Intercept,
                b_scalepre_invrichness:b_scaleslm.N.s22) %>%
  rename("Intercept" = b_Intercept,
         "Pre-treatment<br>Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment<br>Native Richness" = b_scalepre_natrichness,
         "Pre-treatment<br>*C. juncea* Cover" = b_scaleCHJU,
         "Pre-treatment<br>*B. tectorum* Cover" = b_scaleBRTE,
         "Post-treatment<br>PAN" = b_scaleN_ug.g.instant_2022Spring,
         "Pre-treatment<br>PAN" = b_scaleN_ug.g.instant_2021Fall,
         "Heat load" = b_scaleHeatload,
         "Site-Mean<br>Post-treatment PAN" = b_scaleslm.N.s22) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean<br>Post-treatment PAN`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "InvasivexComposition Residual",
         adjustment="Adjustment Set B")

## Invasive and Native Recovery Residuals 
## posterior draws for adjustmentA
in_recovresid.intercept.A <- as.data.frame(in_recovdiff_mod) %>%
  dplyr::select(b_Intercept,
                b_scalepre_invrichness:b_scaleHeatload) %>%
  rename("Intercept" = b_Intercept,
         "Pre-treatment<br>Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment<br>Native Richness" = b_scalepre_natrichness,
         "Pre-treatment<br>*C. juncea* Cover" = b_scaleCHJU,
         "Pre-treatment<br>*B. tectorum* Cover" = b_scaleBRTE,
         "Site-Mean<br>Invasive Richness" = b_scaleslmr.inv,
         "Site-Mean<br>Native Richness" = b_scaleslmr.nat,
         "Site-Mean<br>*C. juncea* Cover" = b_scaleslm.chju,
         "Site-Mean<br>*B. tectorum* Cover" = b_scaleslm.brte,
         "Heat load" = b_scaleHeatload) %>%
  pivot_longer(cols = `Intercept`:`Heat load`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "InvasivexNative Residual",
         adjustment="Adjustment Set A")

## posterior draws for adjustmentB
in_recovresid.intercept.B <- as.data.frame(in_recovdiff_mod_B) %>%
  dplyr::select(b_Intercept,
                b_scalepre_invrichness:b_scaleslm.N.s22) %>%
  rename("Intercept" = b_Intercept,
         "Pre-treatment<br>Invasive Richness" = b_scalepre_invrichness,
         "Pre-treatment<br>Native Richness" = b_scalepre_natrichness,
         "Pre-treatment<br>*C. juncea* Cover" = b_scaleCHJU,
         "Pre-treatment<br>*B. tectorum* Cover" = b_scaleBRTE,
         "Post-treatment<br>PAN" = b_scaleN_ug.g.instant_2022Spring,
         "Pre-treatment<br>PAN" = b_scaleN_ug.g.instant_2021Fall,
         "Heat load" = b_scaleHeatload,
         "Site-Mean<br>Post-treatment PAN" = b_scaleslm.N.s22) %>%
  pivot_longer(cols = `Intercept`:`Site-Mean<br>Post-treatment PAN`, 
               names_to = "parameter", 
               values_to = "estimate") %>%
  mutate(Response = "InvasivexNative Residual",
         adjustment="Adjustment Set B")




#combine
##IC
ic.recovresid.intercept <- rbind(ic_recovresid.intercept.A, ic_recovresid.intercept.B)

ic.recovresid.intercept$parameter <- factor(ic.recovresid.intercept$parameter,
                                  levels = c("Heat load",
                                             "Site-Mean<br>Post-treatment PAN",
                                             "Site-Mean<br>*B. tectorum* Cover",
                                             "Site-Mean<br>*C. juncea* Cover", 
                                             "Site-Mean<br>Native Richness",
                                             "Site-Mean<br>Invasive Richness",
                                             "Pre-treatment<br>PAN",
                                             "Post-treatment<br>PAN" ,
                                             "Pre-treatment<br>*B. tectorum* Cover" ,
                                             "Pre-treatment<br>*C. juncea* Cover",
                                             "Pre-treatment<br>Native Richness",
                                             "Pre-treatment<br>Invasive Richness" ,
                                             "Intercept"))
supfig11a <- ggplot(ic.recovresid.intercept,
       aes(x=estimate, y=parameter)) +
  geom_vline(xintercept=0, color="grey60", linetype=2)+
  stat_pointinterval(.width = c(0.50, 0.90), position=position_dodge(width=0.6)) + 
  ylab("") + xlab("Estimated effect on Response") + 
  labs(title="Invasive x Composition 
Recovery Residuals") +
  facet_wrap(~adjustment, scales=c("free"), space="free_y") + 
  theme_bw() + 
  theme(axis.title.x = element_text(size = 14),
        axis.text.y = element_markdown(size = 12),
        plot.title = element_text(size = 14, hjust = 0.5),
        strip.text = element_text(size = 11)) 


##IN
in.recovresid.intercept <- rbind(in_recovresid.intercept.A, in_recovresid.intercept.B)

in.recovresid.intercept$parameter <- factor(in.recovresid.intercept$parameter,
                                            levels = c("Heat load",
                                                       "Site-Mean<br>Post-treatment PAN",
                                                       "Site-Mean<br>*B. tectorum* Cover",
                                                       "Site-Mean<br>*C. juncea* Cover", 
                                                       "Site-Mean<br>Native Richness",
                                                       "Site-Mean<br>Invasive Richness",
                                                       "Pre-treatment<br>PAN",
                                                       "Post-treatment<br>PAN" ,
                                                       "Pre-treatment<br>*B. tectorum* Cover" ,
                                                       "Pre-treatment<br>*C. juncea* Cover",
                                                       "Pre-treatment<br>Native Richness",
                                                       "Pre-treatment<br>Invasive Richness" ,
                                                       "Intercept"))
supfig11b <- ggplot(in.recovresid.intercept,
                    aes(x=estimate, y=parameter)) +
  geom_vline(xintercept=0, color="grey60", linetype=2)+
  stat_pointinterval(.width = c(0.50, 0.90), position=position_dodge(width=0.6)) + 
  ylab("") + xlab("Estimated effect on Response") + 
  labs(title="Invasive x Native 
Recovery Residuals") +
  facet_wrap(~adjustment, scales=c("free"), space="free_y") + 
  theme_bw() + 
  theme(axis.title.x = element_text(size = 14),
        axis.text.y = element_markdown(size = 12),
        plot.title = element_text(size = 14, hjust = 0.5),
        strip.text = element_text(size = 11)) 



supfig11 <- plot_grid(supfig11a, supfig11b,
                      labels = c("a", "b"))
supfig11
ggsave(supfig11, file = "figures/supfig11.png",
       width = 9, height = 10, unit = c("in"), dpi = 450)

##


## SupFig 12. Correlations across frameworks for resistance and resilience. #####
## Invasive x Composition
# RESISTANCE 
icresist_df <- datagrid(model = ic_resist_model,
                        comp_resistance = seq_range(cor_df_yes$comp_resistance, 100))
icresist_pred <- predictions(ic_resist_model, 
                             newdata = icresist_df,
                             conf_level = 0.9)
icresist_pred <- icresist_pred %>%
  select(estimate:conf.high, 
         comp_resistance) 

# RESILIENCE
icresil_df <- datagrid(model = ic_resil_model,
                       comp_resilience = seq_range(cor_df_yes$comp_resilience, 100))
icresil_pred <- predictions(ic_resil_model, 
                            newdata = icresil_df,
                            conf_level = 0.9)
icresil_pred <- icresil_pred %>%
  select(estimate:conf.high, 
         comp_resilience) 

## Invasive x Native 
# RESISTANCE 
inresist_df <- datagrid(model = in_resist_model,
                        nfunc_resistance = seq_range(cor_df_yes$nfunc_resistance, 100))
inresist_pred <- predictions(in_resist_model, 
                             newdata = inresist_df,
                             conf_level = 0.9)
inresist_pred <- inresist_pred %>%
  select(estimate:conf.high, 
         nfunc_resistance) 

# RESILIENCE 
inresil_df <- datagrid(model = in_resil_model,
                       nfunc_resilience = seq_range(cor_df_yes$nfunc_resilience, 100))
inresil_pred <- predictions(in_resil_model, 
                            newdata = inresil_df,
                            conf_level = 0.9)
inresil_pred <- inresil_pred %>%
  select(estimate:conf.high, 
         nfunc_resilience)

## Plots
corrtheme <- theme(aspect.ratio = 1/1,
                   axis.title = element_text(size = 14),
                   plot.caption = element_text(size = 14),
                   plot.title = element_text(hjust = 0.5, size =16, face = "bold")) 

icresist_plot <- ggplot(icresist_pred, aes(x = comp_resistance)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(comp_resistance, ifunc_resistance)) +
  ylab("Invasive Cover") +
  xlab("Compositional") +
  labs(title = "Resistance") +
  theme_bw() +
  labs(caption = paste("R\u00b2 = ", round(ic_resist_r2[1,1], 2),
                       "\n \u03b2 =", round(ic_resist_coef[2,1], 2))) +
  corrtheme

icresil_plot <- ggplot(icresil_pred, aes(x = comp_resilience)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(comp_resilience, ifunc_resilience)) +
  ylab("Invasive Cover") +
  xlab("Compositional") +
  labs(title = "Resilience") +
  theme_bw() +
  labs(caption = paste("R\u00b2 = ", round(ic_resil_r2[1,1], 2),
                       "\n \u03b2 =", round(ic_resil_coef[2,1], 2))) +
  corrtheme

inresist_plot <- ggplot(inresist_pred, aes(x = nfunc_resistance)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(nfunc_resistance, ifunc_resistance)) +
  ylab("Invasive Cover") +
  xlab("Native Cover") +
  theme_bw()  +
  labs(caption = paste("R\u00b2 = ", round(in_resist_r2[1,1], 2),
                       "\n \u03b2 =", round(in_resist_coef[2,1], 2))) +
  corrtheme

inresil_plot <- ggplot(inresil_pred, aes(x = nfunc_resilience)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.15, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  geom_point(data = cor_df_yes, aes(nfunc_resilience, ifunc_resilience)) +
  ylab("Invasive Cover") +
  xlab("Native Cover") +
  theme_bw() +
  labs(caption = paste("R\u00b2 = ", round(in_resil_r2[1,1], 2),
                       "\n \u03b2 =", round(in_resil_coef[2,1], 2))) +
  corrtheme

supfig12 <- plot_grid(icresist_plot, icresil_plot, 
          inresist_plot, inresil_plot, 
          labels = c("a", "b", 
                     "c", "d"),
          nrow = 2)

supfig12

ggsave(supfig12, file = "figures/supfig12.png",
        width = 8, height = 7.5, unit = c("in"), dpi = 450)
