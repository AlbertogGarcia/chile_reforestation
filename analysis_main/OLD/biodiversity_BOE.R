############################################################
# Biodiversity impact calculation
# Native Forest Law / PES paper
############################################################

library(readxl)
library(tidyverse)
library(sf)
library(ggplot2)
library(stringi)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 1. File paths
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

clean_data_dir <- here::here(
  my_data_dir,
  "data",
  "native_forest_law",
  "cleaned_output"
)

results_dir <- here::here(
  "analysis_main",
  "results"
)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 2. Read property-level data
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

all_property_wide <- readRDS(
  paste0(clean_data_dir, "/all_property_share_wide.rds")
)

compliers <- all_property_wide %>%
  filter(treat == 1 & received_bonus == 1) %>%
  select(
    property_ID,
    rptpro_tipo_concurso,
    rptpro_numero_region,
    rptpre_region,
    rptpro_superficie,
    rptpre_superficie_predial,
    rptpro_monto_total
  ) %>%
  rename(numero_region = rptpro_numero_region) %>%
  mutate(
    proportion_subsidized = ifelse(
      rptpre_superficie_predial != 0,
      rptpro_superficie / rptpre_superficie_predial,
      NA_real_
    ),
    numero_region = ifelse(numero_region == 16, 8, numero_region)
  )

smallholder_compliers <- compliers %>%
  filter(rptpro_tipo_concurso != "Otros Interesados")
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# 4. Biodiversity meta-analysis values
#
# These are Hedges' g effect sizes for species richness
# relative to native forest.
#
# Native forest is the reference category, so g = 0.
#
# pla = plantation forest relative to native forest
# mat = matorral/shrubland relative to native forest
# ag  = agriculture/pasture/crop/grassland relative to native forest
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

biodiv_values <- tribble(
  ~land_cover, ~mean,       ~sd,         ~ci_lower,   ~ci_upper,
  "pla",       -1.3232442,  0.33427924,  -1.9784195, -0.668069,
  "mat",       -1.0860939,  0.69227935,  -2.4429365,  0.2707487,
  "ag",        -1.1987627,  1.09040147,  -3.3359103,  0.93838491
)

g_native <- 0

g_ag <- biodiv_values %>%
  filter(land_cover == "ag") %>%
  pull(mean)

g_pla <- biodiv_values %>%
  filter(land_cover == "pla") %>%
  pull(mean)

g_mat <- biodiv_values %>%
  filter(land_cover == "mat") %>%
  pull(mean)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# 5. Land-cover treatment effects
#
# For a property that enrolls only part of its land,
# the full-property share effect is downscaled by enrolled area.
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

main_complier_impacts <- data.frame(
  Trees_main     =  0.013546,
  Crop_main      = -0.003435,
  Grassland_main = -0.009697
)

smallholder_complier_impacts <- data.frame(
  Trees_main     =  0.01824,
  Crop_main      = -0.00499,
  Grassland_main = -0.01286
)

############################################################
# 6. Biodiversity calculation function
#
# Main assumption:
#   all program-induced tree cover is native forest.
#
# Since native forest is the reference category:
#   g_tree = 0
# Crop and grassland are both assigned the agriculture/pasture
#   biodiversity value, g_ag.
############################################################

# Effect of enrolling the full property on the biodiversity index.
#
# Units:
#   Hedges' g species-richness index units relative to native forest.
tree_effect <- smallholder_complier_impacts$Trees_main[1]
crop_effect <- smallholder_complier_impacts$Crop_main[1]
grassland_effect <- smallholder_complier_impacts$Grassland_main[1]
  
g_tree <- g_native
g_crop <- g_ag
g_grassland <- g_ag

biodiv_effect_full_property <-
  tree_effect      * g_tree +
  crop_effect      * g_crop +
  grassland_effect * g_grassland
  
biodiv_impacts <- smallholder_compliers %>%
  mutate(enrolled_ha = rptpro_superficie,
         property_ha = rptpre_superficie_predial,
         enrolled_share = if_else(
           property_ha > 0,
           enrolled_ha / property_ha,
           NA_real_
           ),
         # Change in the whole-property biodiversity index,
         # downscaled by the share of the property enrolled.
         biodiv_index_change_property = biodiv_effect_full_property * enrolled_share,
      # Units: standardized species-richness index hectares.
      biodiv_index_ha = biodiv_effect_full_property * enrolled_ha,
      biodiv_effect_per_enrolled_ha = biodiv_effect_full_property
    )


############################################################
# 7. Summary function
############################################################

smallholder_biodiv_summary <- biodiv_impacts %>%
    summarise(
      n_properties = n(),
      
      total_property_ha =
        sum(property_ha, na.rm = TRUE),
      
      total_enrolled_ha =
        sum(enrolled_ha, na.rm = TRUE),
      
      mean_enrolled_share =
        mean(enrolled_share, na.rm = TRUE),
      
      mean_biodiv_index_change_property =
        mean(biodiv_index_change_property, na.rm = TRUE),
      
      total_biodiv_index_ha =
        sum(biodiv_index_ha, na.rm = TRUE),
      
      biodiv_index_ha_per_enrolled_ha =
        total_biodiv_index_ha / total_enrolled_ha
    )



############################################################
# Print key per-enrolled-hectare effects
############################################################

effect_per_enrolled_ha <- smallholder_biodiv_summary %>%
  pull(biodiv_index_ha_per_enrolled_ha)

effect_per_enrolled_ha

