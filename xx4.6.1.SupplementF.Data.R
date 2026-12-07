## Resistance and resilience to restoration: Plant diversity and soil resources promote the post-disturbance stability of invaded communities #####

## 4.6.1 Supplement F Data:

## Purpose: This script prepares data for supp fig 16 - absolute cover of invasive, native and restoration plantings, and supfig 17. - interannual compositional change and comparison in cover between control and sprayed plots 

## Author: KED
## Updated: 11/19/2026
######

## This analysis requires use of Ecotraj 0.1.1
# library(remotes)
# remotes::install_version("ecotraj", version = "0.1.1")

library(tidyverse)
library(vegan)
library(here)
library(corrplot)
library(brms)
library(tidybayes)
library(ggtext)
library(ecotraj)


#data
source(here("1.0.Data.Set-up.R"))


## DATA PREP #####
df_divcov$Site <- factor(df_divcov$Site, 
                         levels = c("1","2","3","4","5",
                                    "6","7","8","9","10"))
df_divcov$Plot <- factor(df_divcov$Plot, 
                         levels = c("1","2","3","4","5",
                                    "6","7","8","9","10",
                                    "11","12","13"))
pretreat$Site <- factor(pretreat$Site, 
                        levels = c("1","2","3","4","5",
                                   "6","7","8","9","10"))
pretreat$Plot <- factor(pretreat$Plot, 
                        levels = c("1","2","3","4","5",
                                   "6","7","8","9","10",
                                   "11","12","13"))

## NATIVE AND INVASIVE COVER CHANGE ####

supfig16 <- df_divcov %>% 
  mutate(Sprayed = ifelse(Sprayed == "Yes", "Sprayed", "Control")) %>%
  select(Site, Plot, Sprayed, Year, invcover_abs, natcover_abs, natexcover_abs) %>%
  mutate(plantingcover_abs = natexcover_abs - natcover_abs) %>%
  mutate(plantingcover_abs = ifelse(Year == 2021, NA, plantingcover_abs)) %>%
  pivot_longer(cols = c(invcover_abs, natcover_abs, plantingcover_abs), names_to = "covertype", values_to = "coveramount") %>% 
  group_by(Sprayed, Year, covertype) %>% 
  reframe(mcover = mean(coveramount),
          sdcover = sd(coveramount)) %>%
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
  labs(y = "Absolute Cover") + guides(color = "none") +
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

supfig16

ggsave(plot=supfig16, file="figures/supfig16.png",
       width = 9, height = 5, unit = c("in"), dpi = 400)
  
#
## INTERANNUAL COMPOSITIONAL CHANGE ####
#create 'metadata' df with site, plot, date, and treatment info
scr.3 <- spp.comp.rel 

dist <- vegdist(scr.3, method = "bray")

interannual_compdist <- dist %>%
  #convert to matrix
  as.matrix() %>%
  #resolve rownames
  as_tibble(rownames="sample") %>%
  pivot_longer(-sample) %>%
  #rename columns to keep straight comparisons
  dplyr::rename(PlotID = sample,
                CompareID = name) %>%
  #remove same site comparisons
  filter(PlotID != CompareID) %>%
  #remove opposite of site comparisons
  mutate(
    pair_min = pmin(PlotID, CompareID),
    pair_max = pmax(PlotID, CompareID)
  ) %>%
  distinct(pair_min, pair_max, .keep_all = TRUE) %>%
  dplyr::select(-pair_min, -pair_max) %>%
  separate(PlotID, into = c("Site.1", "Plot.1","Year.1")) %>%
  separate(CompareID, into = c("Site.2", "Plot.2","Year.2")) %>%
  #filter for only same site-plot comparisons (across-years)
  filter(Site.1 == Site.2 & Plot.1 == Plot.2) %>%
  #make year-comparison variable 
  mutate(YearComp = paste(Year.1, Year.2, sep = "_")) %>%
  #add treatment info 
  left_join(pretreat %>% 
              mutate(Site = as.character(Site), Plot = as.character(Plot)) %>%
              dplyr::select(Site, Plot, Sprayed), 
            join_by(Site.1 == Site,
                    Plot.1 == Plot)) %>%
  mutate(value = ifelse(value == 1, 0.999, 
                        ifelse(value == 0, 0.001, value))) %>%
  filter(YearComp == "2021_2022" |YearComp == "2022_2023" | YearComp == "2023_2024")

         

supfig17 <- interannual_compdist %>%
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

ggsave(plot=supfig17, file="figures/supfig17.png",
       width = 8, height = 6, unit = c("in"), dpi = 400)










