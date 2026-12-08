## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 3.2 Figure 3B

## Purpose: This script generates Figure 3B, showing marginal effects of diversity, dominant species, and soil resources on RRR metrics.

## Author: K. Dodson 
## Date: Updated 12/2026


library(tidyverse)
library(marginaleffects)
library(here)
library(corrplot)
library(bayesplot)
library(ggdist)
library(ggeffects)
library(ggtext)
library(modelr)
library(tidybayes)
library(cowplot)


## Each of the panels below illustrates the marginal effect of a variable of interest on a particular RRR metric, using the predictions function from marginaleffects. This function calculates the effect of variation in the variable of interest on the response, while holding other variables at their means.

## Need to run 3.1.Figure3A.R first

## Pre-treatment Invasive Richness ~ Recovery #####
invrich_quantile <- quantile(RRR_df$pre_invrichness, probs = c(0.025, 0.975), na.rm = TRUE)

#Invasive Cover Model 
if_recov_invrich_df <- datagrid(model = inv_recovermodr,
                                pre_invrichness = seq_range(invrich_quantile, 100))
if_recov_invrich_pred <- predictions(inv_recovermodr, 
                                     newdata = if_recov_invrich_df,
                                     re_formula = NA,
                                     conf_level = 0.5)
if_recov_invrich_pred <- if_recov_invrich_pred %>%
  select(estimate:conf.high, 
         pre_invrichness) %>%
  mutate(mod = "Invasive Cover")

#Native Cover Model
nf_recov_invrich_df <- datagrid(model = nat_recovermodr,
                                pre_invrichness = seq_range(invrich_quantile, 100))
nf_recov_invrich_pred <- predictions(nat_recovermodr, 
                                     newdata = nf_recov_invrich_df,
                                     re_formula = NA,
                                     conf_level = 0.5)
nf_recov_invrich_pred <- nf_recov_invrich_pred %>%
  select(estimate:conf.high, 
         pre_invrichness) %>%
  mutate(mod = "Native Cover")

#Compositional Model 
cc_recov_invrich_df <- datagrid(model = recov_modr,
                                pre_invrichness = seq_range(invrich_quantile, 100))
cc_recov_invrich_pred <- predictions(recov_modr, 
                                     newdata = cc_recov_invrich_df,
                                     re_formula = NA,
                                     conf_level = 0.5)
cc_recov_invrich_pred <- cc_recov_invrich_pred %>%
  select(estimate:conf.high, 
         pre_invrichness) %>%
  mutate(mod = "Composition")

#combine 
recov_invrich_preds <- rbind(if_recov_invrich_pred, nf_recov_invrich_pred, cc_recov_invrich_pred)





## Pre-treatment Native Richness ~ Recovery #####
natrich_quantile <- quantile(RRR_df$pre_natrichness, probs = c(0.025, 0.975), na.rm = TRUE)
#Invasive Cover Model
if_resil_natrich_df <- datagrid(model = inv_recovermodr,
                                pre_natrichness = seq_range(natrich_quantile, 100))
if_resil_natrich_pred <- predictions(inv_recovermodr,
                                     newdata = if_resil_natrich_df,
                                     re_formula = NA,
                                     conf_level = 0.5)
if_resil_natrich_pred <- if_resil_natrich_pred %>%
  select(estimate:conf.high,
         pre_natrichness) %>%
  mutate(mod = "Invasive Cover")

#Native Cover Model
nf_resil_natrich_df <- datagrid(model = nat_recovermodr,
                                pre_natrichness = seq_range(natrich_quantile, 100))
nf_resil_natrich_pred <- predictions(nat_recovermodr,
                                     newdata = nf_resil_natrich_df,
                                     re_formula = NA,
                                     conf_level = 0.5)
nf_resil_natrich_pred <- nf_resil_natrich_pred %>%
  select(estimate:conf.high,
         pre_natrichness) %>%
  mutate(mod = "Native Cover")

#Compositional Model
cc_resil_natrich_df <- datagrid(model = recov_modr,
                                pre_natrichness = seq_range(natrich_quantile, 100))
cc_resil_natrich_pred <- predictions(recov_modr,
                                     newdata = cc_resil_natrich_df,
                                     re_formula = NA,
                                     conf_level = 0.5)
cc_resil_natrich_pred <- cc_resil_natrich_pred %>%
  select(estimate:conf.high,
         pre_natrichness) %>%
  mutate(mod = "Composition")

#combine
recov_natrich_preds <- rbind(if_resil_natrich_pred, nf_resil_natrich_pred, cc_resil_natrich_pred)

## B. tectorum ~ Recovery #####
BRTE_quantile <- quantile(RRR_df$BRTE, probs = c(0.025, 0.975), na.rm = TRUE)
#Invasive Cover Model
if_recov_brte_df <- datagrid(model = inv_recovermodr,
                             BRTE = seq_range(BRTE_quantile, 100))
if_recov_brte_pred <- predictions(inv_recovermodr, 
                                  newdata = if_recov_brte_df,
                                  re_formula = NA,
                                  conf_level = 0.5)
if_recov_brte_pred <- if_recov_brte_pred %>%
  select(estimate:conf.high, 
         BRTE) %>%
  mutate(mod = "Invasive Cover")

#Native Cover Model
nf_recov_brte_df <- datagrid(model = nat_recovermodr,
                             BRTE = seq_range(BRTE_quantile, 100))
nf_recov_brte_pred <- predictions(nat_recovermodr, 
                                  newdata = nf_recov_brte_df,
                                  re_formula = NA,
                                  conf_level = 0.5)
nf_recov_brte_pred <- nf_recov_brte_pred %>%
  select(estimate:conf.high, 
         BRTE) %>%
  mutate(mod = "Native Cover")

#Compositional Model
cc_recov_brte_df <- datagrid(model = recov_modr,
                             BRTE = seq_range(BRTE_quantile, 100))
cc_recov_brte_pred <- predictions(recov_modr, 
                                  newdata = cc_recov_brte_df,
                                  re_formula = NA,
                                  conf_level = 0.5)
cc_recov_brte_pred <- cc_recov_brte_pred %>%
  select(estimate:conf.high, 
         BRTE) %>%
  mutate(mod = "Composition")

#combine 
recov_brte_preds <- rbind(if_recov_brte_pred, nf_recov_brte_pred, cc_recov_brte_pred)



## C. juncea ~ Recovery #####
#generate 5th to 95th quantiles first
CHJU_quantile <- quantile(RRR_df$CHJU, probs = c(0.025, 0.975), na.rm = TRUE)

#Invasive Cover Model
if_recov_chju_df <- datagrid(model = inv_recovermodr,
                             CHJU = seq_range(CHJU_quantile, 100))
if_recov_chju_pred <- predictions(inv_recovermodr, 
                                  newdata = if_recov_chju_df,
                                  re_formula = NA,
                                  conf_level = 0.5)
if_recov_chju_pred <- if_recov_chju_pred %>%
  select(estimate:conf.high, 
         CHJU) %>%
  mutate(mod = "Invasive Cover")

#Native Cover Model
nf_recov_chju_df <- datagrid(model = nat_recovermodr,
                             CHJU = seq_range(CHJU_quantile, 100))
nf_recov_chju_pred <- predictions(nat_recovermodr, 
                                  newdata = nf_recov_chju_df,
                                  re_formula = NA,
                                  conf_level = 0.5)
nf_recov_chju_pred <- nf_recov_chju_pred %>%
  select(estimate:conf.high, 
         CHJU) %>%
  mutate(mod = "Native Cover")

#Compositional Model
cc_recov_chju_df <- datagrid(model = recov_modr,
                             CHJU = seq_range(CHJU_quantile, 100))
cc_recov_chju_pred <- predictions(recov_modr, 
                                  newdata = cc_recov_chju_df,
                                  re_formula = NA,
                                  conf_level = 0.5)
cc_recov_chju_pred <- cc_recov_chju_pred %>%
  select(estimate:conf.high, 
         CHJU) %>%
  mutate(mod = "Composition")

#combine 
recov_chju_preds <- rbind(if_recov_chju_pred, nf_recov_chju_pred, cc_recov_chju_pred)


## POST-PAN ~ Recovery #####
#generate 5th to 95th quantiles first
PAN_quantile <- quantile(RRR_df$N_ug.g.instant_2022Spring, probs = c(0.025, 0.975), na.rm = TRUE)
#INVFUN ~ recovery
if_recov_postN_df <- datagrid(model = inv_recovermodr_B,
                              N_ug.g.instant_2022Spring = seq_range(PAN_quantile, 100))
if_recov_postN_pred <- predictions(inv_recovermodr_B, 
                                   newdata = if_recov_postN_df,
                                   re_formula = NA,
                                   conf_level = 0.5)
if_recov_postN_pred <- if_recov_postN_pred %>%
  select(estimate:conf.high, 
         N_ug.g.instant_2022Spring) %>%
  mutate(mod = "Invasive Cover")

#NATFUN ~ recovery 
nf_recov_postN_df <- datagrid(model = nat_recovermodr_B,
                              N_ug.g.instant_2022Spring = seq_range(PAN_quantile, 100))
nf_recov_postN_pred <- predictions(nat_recovermodr_B, 
                                   newdata = nf_recov_postN_df,
                                   re_formula = NA,
                                   conf_level = 0.5)
nf_recov_postN_pred <- nf_recov_postN_pred %>%
  select(estimate:conf.high, 
         N_ug.g.instant_2022Spring) %>%
  mutate(mod = "Native Cover")


#COMCOM ~ recovery 
cc_recov_postN_df <- datagrid(model = recov_modr_B,
                              N_ug.g.instant_2022Spring = seq_range(PAN_quantile, 100))
cc_recov_postN_pred <- predictions(recov_modr_B,
                                   newdata = cc_recov_postN_df,
                                   re_formula = NA,
                                   conf_level = 0.5)
cc_recov_postN_pred <- cc_recov_postN_pred %>%
  select(estimate:conf.high, 
         N_ug.g.instant_2022Spring) %>%
  mutate(mod = "Composition")

#combine 
recov_postN_preds <- rbind(if_recov_postN_pred, nf_recov_postN_pred, cc_recov_postN_pred)


## Marginal Effects Plots #####

#set plotting theme 
metheme <- theme(aspect.ratio = 1/1,
                 legend.position = "none",
                 axis.text.x = ggtext::element_markdown(size = 12),
                 axis.text.y = element_text(size = 12),
                 axis.title.x = ggtext::element_markdown(size = 14),
                 axis.title.y = element_text(size = 14))



# Pre-treatment Invasive Richness ~ Recovery
me_5b <- ggplot(recov_invrich_preds, aes( x = pre_invrichness,
                                          fill = mod, color = mod,
                                          linetype=mod)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.1, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  scale_color_manual(breaks = c("Invasive Cover", 
                                "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228831","#4477AA")) +
  scale_fill_manual(breaks = c("Invasive Cover", 
                               "Native Cover",
                               "Composition"),
                    name=c("Response variable"),
                    values=c("#EE6677", "#228831","#4477AA")) +
  scale_linetype_manual(breaks = c("Invasive Cover", 
                                   "Native Cover",
                                   "Composition"),
                        values=c("solid", "31", "31")) +
  geom_hline(yintercept=0, linetype="dashed") +
  xlab("Pre-treatment<br>Invasive  Richness") +
  ylab("Recovery") +
  theme_bw() + metheme

# Pre-treatment Native Richness ~ Recovery
me_5c <- ggplot(recov_natrich_preds, aes( x = pre_natrichness,
                                          fill = mod, color = mod,
                                          linetype=mod)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.1, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  scale_color_manual(breaks = c("Invasive Cover", 
                                "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228831","#4477AA")) +
  
  scale_linetype_manual(breaks = c("Invasive Cover", 
                                   "Native Cover",
                                   "Composition"),
                        values=c("31", "31", "solid")) +
  scale_fill_manual(breaks = c("Invasive Cover", 
                               "Native Cover",
                               "Composition"),
                    name=c("Response variable"),
                    values=c("#EE6677", "#228831","#4477AA")) +
  geom_hline(yintercept=0, linetype="dashed") +
  xlab("Pre-treatment<br>Native  Richness") +
  ylab("Recovery") + 
  theme_bw() + metheme


# B. tectorum ~ Recovery
me_5d <- ggplot(recov_brte_preds, aes( x = BRTE,
                                       fill = mod, color = mod,
                                       linetype=mod)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.1, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  scale_color_manual(breaks = c("Invasive Cover", 
                                "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228831","#4477AA")) +
  
  scale_linetype_manual(breaks = c("Invasive Cover", 
                                   "Native Cover",
                                   "Composition"),
                        values=c("31", "31", "solid")) +
  scale_fill_manual(breaks = c("Invasive Cover", 
                               "Native Cover",
                               "Composition"),
                    name=c("Response variable"),
                    values=c("#EE6677", "#228831","#4477AA")) +
  geom_hline(yintercept=0, linetype="dashed") +
  xlab("Pre-treatment<br>*B. tectorum*  Cover (%)") +
  ylab("Recovery") +
  theme_bw() + metheme



# C. juncea ~ Recovery
me_5f <- ggplot(recov_chju_preds, aes( x = CHJU,
                                       fill = mod, color = mod,
                                       linetype=mod)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.1, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  scale_color_manual(breaks = c("Invasive Cover", 
                                "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228831","#4477AA")) +
  
  scale_linetype_manual(breaks = c("Invasive Cover", 
                                   "Native Cover",
                                   "Composition"),
                        values=c("solid", "31", "solid")) +
  scale_fill_manual(breaks = c("Invasive Cover", 
                               "Native Cover",
                               "Composition"),
                    name=c("Response variable"),
                    values=c("#EE6677", "#228831","#4477AA")) +
  geom_hline(yintercept=0, linetype="dashed") +
  xlab("Pre-treatment<br>*C. juncea*  Cover (%)") +
  ylab("Recovery") +
  theme_bw() + metheme



# Post-Treatment PAN ~ Recovery
me_5h <- ggplot(recov_postN_preds, aes( x = N_ug.g.instant_2022Spring,
                                        fill = mod, color = mod,
                                        linetype=mod)) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high),
              alpha=0.1, colour = NA) + 
  geom_line(aes(y=estimate), linewidth=1) +
  scale_color_manual(breaks = c("Invasive Cover", 
                                "Native Cover",
                                "Composition"),
                     name=c("Response variable"),
                     values=c("#EE6677", "#228831","#4477AA")) +
  scale_fill_manual(breaks = c("Invasive Cover", 
                               "Native Cover",
                               "Composition"),
                    name=c("Response variable"),
                    values=c("#EE6677", "#228831","#4477AA")) +
  scale_linetype_manual(breaks = c("Invasive Cover", 
                                   "Native Cover",
                                   "Composition"),
                        values=c("solid", "31", "solid")) +
  geom_hline(yintercept=0, linetype="dashed") +
  xlab("Post-treatment<br>Plant-available N (PAN)") +
  ylab("Recovery") +
  theme_bw() + metheme


#get legend 
me_legend <- get_legend(figure3A +
                          guides(color = guide_legend(nrow = 3)) +
                          theme(legend.position = "right",
                                legend.title = element_blank(),
                                legend.text = element_text(size = 12)))

# Combine panels:
figure3B<- plot_grid(me_5b, me_5c, me_legend, me_5d,    
                       me_5f, me_5h,   
                       nrow = 2, axis = "tblr", align = "hv",
                       labels = c("b","c", "", "d","e","f"))
figure3B


figure3A_B <- plot_grid(figure3A, figure3B, nrow=2, labels=c("a", ""),
                        rel_heights = c(0.8, 1))

figure3A_B

ggsave(figure3A_B, file = "figures/figure3AB_coefficients_margeffects_combined.png",
       width = 8, height = 10, dpi = 450)
