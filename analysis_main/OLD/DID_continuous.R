library(tidyverse)
library(fixest)
library(sf)
library(kableExtra)
library(modelsummary)
library(dotwhisker)
library(here)
library(ggplot2)
library(ggpubr)
library(janitor)
library(systemfit)
library(data.table)
library(car)

# remotes::install_version(
#   "modelsummary",
#   version = "1.3.0",
#   repos = "https://cran.r-project.org"
# )
packageVersion("modelsummary") 

clean_data_dir <- here::here(my_data_dir, "data", "native_forest_law", "cleaned_output")

palette <- list("white" = "#FAFAFA",
                "light_grey" = "#d9d9d9",
                "dark_grey" = "grey30",
                "dark" = "#0c2230",
                "red" = "#ed195a",
                "blue" = "#1c86ee",
                "green" = "#7CAE7A",
                "dark_green" = "#496F5D",
                "gold" = "#DAA520",
                "brown" = "#613104")
#dollar_per_utm <- 36679 * 0.0010274427

matched_data_long <- readRDS(paste0(clean_data_dir, "/matched_data_long.rds"))%>%
  mutate(post = ifelse(treat == 1 & Year >= first.treat, 1, 0),
         intensity = ifelse(treat == 1, rptpre_superficie_bonificada/rptpre_superficie_predial, 0)) %>%
  group_by(subclass, control_contest) %>% filter(!max(intensity, na.rm = T)>1) %>% ungroup

intensity_avg <- matched_data_long %>%
  filter(treat == 1 & Year == first.treat & is.finite(intensity)) %>%
  select(intensity)%>%
  pull() %>% mean()

matched_noncomplier_data_long <- readRDS(paste0(clean_data_dir, "/matched_noncomplier_data_long.rds"))%>%
  mutate(treat = (first.treat > 0)*1,
         post = ifelse(treat == 1 & Year >= first.treat, 1, 0),
         intensity = ifelse(treat == 1, rptpre_superficie_bonificada/rptpre_superficie_predial, 0))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Trees
twfe_trees_all <- feols(Trees ~ treat : post : intensity| Year + property_ID, data = matched_data_long)
summary(twfe_trees_all, vcov = ~property_ID)

twfe_trees_smallholder <- feols(Trees ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(control_contest != "Otros Interesados"))
summary(twfe_trees_smallholder, vcov = ~property_ID)

twfe_trees_other <- feols(Trees ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(control_contest == "Otros Interesados"))
summary(twfe_trees_other, vcov = ~property_ID)

twfe_trees_contest <- feols(Trees ~ treat:post:intensity + treat:post:intensity:`control_contest`| Year + property_ID, data = matched_data_long)
summary(twfe_trees_contest, vcov = ~property_ID)

twfe_trees_binary <- feols(Trees ~ treat : post | Year + property_ID, data = matched_data_long)
summary(twfe_trees_binary, vcov = ~property_ID)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Grassland

twfe_grassland_all <- feols(Grassland ~ treat : post : intensity| Year + property_ID, data = matched_data_long)
summary(twfe_grassland_all, vcov = ~property_ID)

twfe_grassland_smallholder <- feols(Grassland ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(control_contest != "Otros Interesados"))
summary(twfe_grassland_smallholder, vcov = ~property_ID)

twfe_grassland_other <- feols(Grassland ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(control_contest == "Otros Interesados"))
summary(twfe_grassland_other, vcov = ~property_ID)

twfe_grassland_contest <- feols(Grassland ~ treat:post:intensity + treat:post:intensity:`control_contest`| Year + property_ID, data = matched_data_long)
summary(twfe_grassland_contest, vcov = ~property_ID)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Crop

twfe_crop_all <- feols(Crop ~ treat : post : intensity| Year + property_ID, data = matched_data_long)
summary(twfe_crop_all, vcov = ~property_ID)

twfe_crop_smallholder <- feols(Crop ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(control_contest != "Otros Interesados"))
summary(twfe_crop_smallholder, vcov = ~property_ID)

twfe_crop_other <- feols(Crop ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(control_contest == "Otros Interesados"))
summary(twfe_crop_other, vcov = ~property_ID)

twfe_crop_contest <- feols(Crop ~ treat:post:intensity + treat:post:intensity:`control_contest`| Year + property_ID, data = matched_data_long)
summary(twfe_crop_contest, vcov = ~property_ID)
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Jointly testing whether smallholders are distinct from other interested

# matched_data_longer <- matched_data_long %>%
#   mutate(treated = treat*post*intensity) %>%
#   pivot_longer(cols = c("Trees", "Grassland", "Crop"), names_to = "LU_outcome", values_to = "y")
# 
# est <- feols(y ~ LU_outcome + LU_outcome:(treated * control_contest) | Year + property_ID, 
#              vcov = ~property_ID,
#              data = matched_data_longer)
# coef(est)
# linearHypothesis(est, c(
#   "LU_outcomeTrees:treated:control_contestPequeños Propietarios = 0",
#   "LU_outcomeGrassland:treated:control_contestPequeños Propietarios = 0",
#   "LU_outcomeCrop:treated:control_contestPequeños Propietarios = 0"
# ))

## Results: The joint Wald test indicates that the interaction term is statistically significant across the three outcomes \chi^2(3)=9.73, p=0.02104
# suggesting that the treatment effect varies between the two contests
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Noncompliers
twfe_trees_nonc <- feols(Trees ~ treat : post : intensity| Year + property_ID, data = matched_noncomplier_data_long)
summary(twfe_trees_nonc, vcov = ~property_ID)

twfe_grassland_nonc <- feols(Grassland ~ treat : post : intensity| Year + property_ID, data = matched_noncomplier_data_long)
summary(twfe_grassland_nonc, vcov = ~property_ID)

twfe_crop_nonc <- feols(Crop ~ treat : post : intensity| Year + property_ID, data = matched_noncomplier_data_long)
summary(twfe_crop_nonc, vcov = ~property_ID)
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  regression table for smallholders and other interested parties

models_contest = list("(1)" = twfe_trees_smallholder,
              "(2)" = twfe_crop_smallholder,
              "(3)" = twfe_grassland_smallholder,
              "(4)" = twfe_trees_other,
              "(5)" = twfe_crop_other,
              "(6)" = twfe_grassland_other
)

crop_smallholder <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest != "Otros Interesados")$Crop, na.rm = T), digits = 3) 
grassland_smallholder <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest != "Otros Interesados")$Grassland, na.rm = T) , digits = 3)
trees_smallholder <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest != "Otros Interesados")$Trees, na.rm = T)  , digits = 3)

crop_other <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest == "Otros Interesados")$Crop, na.rm = T), digits = 3) 
grassland_other <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest == "Otros Interesados")$Grassland, na.rm = T) , digits = 3)
trees_other <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest == "Otros Interesados")$Trees, na.rm = T)  , digits = 3)

rows <- tribble(~term, ~`(1)`, ~`(2)`, ~`(3)`, ~`(4)`, ~`(5)`, ~`(6)`,
                'Control group', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1'
                , 'Pre-treat mean', as.character(trees_smallholder), as.character(crop_smallholder), as.character(grassland_smallholder), as.character(trees_other), as.character(crop_other), as.character(grassland_other)
)%>%
  as.data.frame()

f1 <- function(x) format(round(x, 5), big.mark=",")
#options("modelsummary_format_numeric_latex" = "plain")

modelsummary(models_contest,
             output="latex",
             title = '\\label{tab:twfe-contest}Estimates of subsidy impact across Smallholder and Other Interested Parties contests',
             fmt = f1, # 4 digits and trailing zero
             vcov = ~property_ID,
             stars = c('*' = .1, '**' = .05, '***' = .01),
             coef_rename = c("treat:post:intensity" = "Intensity"),
             gof_omit = 'DF|Deviance|Adj|Within|Pseudo|AIC|BIC|Log|Year|FE|Std|RMSE'
             , add_rows = rows
             , notes = "Standard errors are clustered at the property level."
)%>%
  kable_styling(latex_options = c("hold_position"))%>%
  add_header_above(c("Outcome" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1))%>%
  add_header_above(c(" " = 1, "Smallholders" = 3, "Other Interested Parties" = 3))%>%
  kableExtra::save_kable(paste0(here("analysis_main", "results"), "/twfe_contest_table.tex"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  regression table for all participants and then noncompliers

models_compliers = list("(1)" = twfe_trees_all,
              "(2)" = twfe_crop_all,
              "(3)" = twfe_grassland_all,
              "(4)" = twfe_trees_nonc,
              "(5)" = twfe_crop_nonc,
              "(6)" = twfe_grassland_nonc
)


crop_all <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1)$Crop, na.rm = T), digits = 3) 
grassland_all <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1)$Grassland, na.rm = T) , digits = 3)
trees_all <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 )$Trees, na.rm = T)  , digits = 3)

crop_nonc <- round(mean(subset(matched_noncomplier_data_long, Year < first.treat & treat == 1 )$Crop, na.rm = T), digits = 3) 
grassland_nonc <- round(mean(subset(matched_noncomplier_data_long, Year < first.treat & treat == 1 )$Grassland, na.rm = T) , digits = 3)
trees_nonc <- round(mean(subset(matched_noncomplier_data_long, Year < first.treat & treat == 1 )$Trees, na.rm = T)  , digits = 3)

rows <- tribble(~term, ~`(1)`, ~`(2)`, ~`(3)`, ~`(4)`, ~`(5)`, ~`(6)`,
                'Control group', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1'
                , 'Pre-treat mean', as.character(trees_all), as.character(crop_all), as.character(grassland_all), as.character(trees_nonc), as.character(crop_nonc), as.character(grassland_nonc)
)%>%
  as.data.frame()

f1 <- function(x) format(round(x, 5), big.mark=",")
options("modelsummary_format_numeric_latex" = "plain")
modelsummary(models_compliers,
             output="latex",
             title = '\\label{tab:twfe-compliers}Estimates of subsidy impact for all landowners receiving payment versus those who do not follow-through',
             fmt = f1, # 4 digits and trailing zero
             vcov = ~property_ID,
             stars = c('*' = .1, '**' = .05, '***' = .01),
             coef_rename = c("treat:post:intensity" = "Intensity"),
             gof_omit = 'DF|Deviance|Adj|Within|Pseudo|AIC|BIC|Log|Year|FE|Std|RMSE'
             , add_rows = rows
             , notes = "Standard errors are clustered at the property level."
)%>%
  kable_styling(latex_options = c("hold_position"))%>%
  add_header_above(c("Outcome" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1))%>%
  add_header_above(c(" " = 1, "All compliers" = 3, "Noncompliers" = 3))%>%
  kableExtra::save_kable(paste0(here("analysis_main", "results"), "/twfe_compliers_table.tex"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
############### alternative regression table including within-specification comparison of smallholders and other interested parties

models_contest_alt = list("(1)" = twfe_trees_smallholder,
                      "(2)" = twfe_crop_smallholder,
                      "(3)" = twfe_grassland_smallholder,
                      "(4)" = twfe_trees_other,
                      "(5)" = twfe_crop_other,
                      "(6)" = twfe_grassland_other,
                      "(7)" = twfe_trees_contest,
                      "(8)" = twfe_crop_contest,
                      "(9)" = twfe_grassland_contest
)

rows <- tribble(~term, ~`(1)`, ~`(2)`, ~`(3)`, ~`(4)`, ~`(5)`, ~`(6)`, ~`(7)`, ~`(8)`, ~`(9)`,
                'Match ratio', '3-to-1', '3-to-1', '3-to-1', '3-to-1', '3-to-1', '3-to-1', '3-to-1', '3-to-1', '3-to-1',
                'Pre-treat mean', as.character(trees_smallholder), as.character(crop_smallholder), as.character(grassland_smallholder), as.character(trees_other), as.character(crop_other), as.character(grassland_other), as.character(trees_all), as.character(crop_all), as.character(grassland_all)    
)%>%
  as.data.frame()

f1 <- function(x) format(round(x, 5), big.mark=",")
options("modelsummary_format_numeric_latex" = "plain")
modelsummary(models_contest_alt,
             output="latex",
             title = '\\label{tab:twfe-contest}Estimates of subsidy impact between Smallholder and Other Interested Parties contests',
             fmt = f1, # 4 digits and trailing zero
             vcov = ~property_ID,
             stars = c('*' = .1, '**' = .05, '***' = .01),
             coef_rename = c("treat:post:intensity" = "Intensity",
                             "treat:post:intensity:control_contestPequeños Propietarios" = "Intensity x Smallholder"),
             gof_omit = 'DF|Deviance|Adj|Within|Pseudo|AIC|BIC|Log|Year|FE|Std|RMSE'
             , add_rows = rows
             , notes = "Standard errors are clustered at the property level."
             , linesep = c("", "\\addlinespace", "", "", "", "", "")
)%>%
  kable_styling(latex_options = c("hold_position"))%>%
  add_header_above(c("Outcome" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1, "Forest" = 1, "Crop" = 1, "Grassland" = 1))%>%
  add_header_above(c(" " = 1, "Smallholders" = 3, "Other Interested Parties" = 3, "All" = 3))%>%
  kableExtra::save_kable(paste0(here("analysis_main", "results"), "/twfe_contest_table_alternate.tex"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  Spec chart

tidy_models <- twfe_trees_smallholder %>% tidy(vcov = ~property_ID) %>% mutate(group = "Smallholders", outcome = "Tree cover") 
tidy_models <- twfe_grassland_smallholder %>% tidy(vcov = ~property_ID) %>% mutate(group = "Smallholders", outcome = "Grassland")  %>% rbind(tidy_models)
tidy_models <- twfe_crop_smallholder %>% tidy(vcov = ~property_ID) %>% mutate(group = "Smallholders", outcome = "Crop") %>% rbind(tidy_models)

tidy_models <- twfe_trees_other %>% tidy(vcov = ~property_ID) %>% mutate(group = "Other interested", outcome = "Tree cover") %>% rbind(tidy_models)
tidy_models <- twfe_grassland_other %>% tidy(vcov = ~property_ID) %>% mutate(group = "Other interested", outcome = "Grassland") %>% rbind(tidy_models)
tidy_models <- twfe_crop_other %>% tidy(vcov = ~property_ID) %>% mutate(group = "Other interested", outcome = "Crop") %>% rbind(tidy_models)


plot_models <- tidy_models %>%
  select(-term)%>%
  rename(model = outcome,
         term = group)

spec_chart <- dwplot(plot_models,
       whisker_args = list(size = 1.1,
                           aes(colour = model)),
       dot_args = list(
         aes(fill = model
           #  , shape = model
             ), 
         size = 3,
         shape = 21,
         color = palette$white)
       ) + 
  theme_minimal() + 
  geom_vline(xintercept = 0, linetype = "dashed")+
  labs(#title = "ATT estimates by contest group", 
       x = "ATT (continuous TWFE)", 
       y = "Contest") +
  theme(plot.title = element_text(face="bold"),
        legend.position = "bottom",
        legend.background = element_rect(colour="grey80"),
        legend.title.align = .5,
        axis.text.y = element_text(angle = 90, vjust = 0.5, hjust=0.5)
        ) +
  coord_flip()+
  scale_x_continuous(minor_breaks = c(-0.02, -0.01, 0, 0.01, 0.02, 0.03))+
#  scale_shape_discrete(name  = "Outcome", breaks = c(0, 1, 2)) + # breaks assign shapes
  scale_color_manual(values = c(palette$green, palette$gold, palette$brown), name = "Outcome") +# start/end for light/dark greys
scale_fill_manual(values = c(palette$green, palette$gold, palette$brown), name = "Outcome") # start/end for light/dark greys
spec_chart

ggsave(plot = spec_chart, paste0(here("analysis_main", "figs"), "/spec_chart_DIDcontinuous.png"), width = 7, height = 5)
ggsave(plot = spec_chart, paste0(here("analysis_main", "figs_pdf"), "/spec_chart_DIDcontinuous.pdf"), width = 7, height = 5)

#%%%%%
### Same for overall results

tidy_models_ovr <- twfe_trees_all %>% tidy(vcov = ~property_ID) %>% mutate(outcome = "Tree cover") 
tidy_models_ovr <- twfe_grassland_all %>% tidy(vcov = ~property_ID) %>% mutate(outcome = "Grassland") %>% rbind(tidy_models_ovr)
tidy_models_ovr <- twfe_crop_all %>% tidy(vcov = ~property_ID) %>% mutate(outcome = "Crop") %>% rbind(tidy_models_ovr)


plot_models_ovr <- tidy_models_ovr %>%
 # select(-term)%>%
  rename(model = outcome)

library(dotwhisker)
spec_chart_ovr <- dwplot(plot_models_ovr,
                         whisker_args = list(size = 1,
                                             aes(colour = model)),
                         dot_args = list(
                           aes(fill = model
                               #  , shape = model
                           ), 
                           size = 3,
                           shape = 21,
                           color = palette$white)
) + 
  theme_minimal() + 
  geom_vline(xintercept = 0, linetype = "dashed")+
  labs(#title = "ATT estimates by contest group", 
    x = "ATT (continuous TWFE)",
    y = "") +
  coord_flip()+
  theme(plot.title = element_text(face="bold"),
        legend.position = "right",
        legend.background = element_rect(colour="grey80"),
        # legend.title = element_blank(),
        legend.title.align = .5,
        axis.ticks.x = element_blank(),
        #axis.title.y = element_blank()
        axis.text.x = element_blank()#text(angle = 90, vjust = 0.5, hjust=0.5)
  ) +
  scale_x_continuous(minor_breaks = c(-0.02, -0.01, 0, 0.01, 0.02))+
  #  scale_shape_discrete(name  = "Outcome", breaks = c(0, 1, 2)) + # breaks assign shapes
  scale_color_manual(values = c(palette$green, palette$gold, palette$brown), name = "Outcome") +# start/end for light/dark greys
  scale_fill_manual(values = c(palette$green, palette$gold, palette$brown), name = "Outcome") # start/end for light/dark greys

spec_chart_ovr

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Results table for comparisons w/ staggered DID estimator

# staggeredDID_results <- readRDS(here("analysis_main", "results", "staggeredDID_results.rds"))%>%
#   filter(outcome == "Trees", group == "all")
# 
# continuous_twfe_sum <- summary(twfe_trees_all, vcov = ~property_ID)
# binary_twfe_sum <- summary(twfe_trees_binary, vcov = ~property_ID)
# 
# 
# comp_results <- data.frame("Model" = c("Continuous TWFE", "TWFE", "Staggered DID"),
#                            "PostxIntensity" = c(continuous_twfe_sum$coefficients, NA, NA),
#                            "se1" = c(continuous_twfe_sum$se, NA, NA),
#                            "Post" = c(NA, binary_twfe_sum$coefficients, staggeredDID_results$ATT),
#                            "se2" = c(NA, binary_twfe_sum$se, staggeredDID_results$se),
#                            "pre-treat" = trees_all, 
#                            "Nprop" = length(unique(matched_data_long$property_ID))
# )%>% 
#   mutate_at(vars(se1, se2), ~ ifelse(!is.na(.), paste0("(", round(., digits = 5), ")    "), " ")) %>%
#   mutate_at(vars(PostxIntensity, Post), ~ ifelse(!is.na(.), paste0(round(., digits = 6), "***"), " ")) %>%
#   t()%>%
#   row_to_names(row_number = 1) %>%
#   as.data.frame()
# 
# row.names(comp_results) <- c("Post x Intensity", " ", "Post", "  ", "Pre-treat mean", "N properties")
# 
# kable(comp_results,
#       format = "latex",
#       booktabs = T,
#       caption = "Estimates of the impact of Native Forest Law subsidy payments by estimator",
#      # col.names = NULL,
#       align = c("l", "c", "c", "c"),
#       label = "estimator-comp-table"
# )%>%
#  # collapse_rows(columns = 1)%>%
#   kableExtra::row_spec(4, hline_after = TRUE)%>%
#   #add_header_above(c(" " = 1, "Outcome" = 3))%>%
#   footnote(general = "* p<0.1, ** p<0.05, *** p<0.01; standard errors clustered at property level")%>%
#   kable_styling(latex_options = c("hold_position"))%>%
#   kableExtra::save_kable(here("analysis_main", "results", "estimator_comparison.tex"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  Credit access and poverty interaction models
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

colnames(matched_data_long %>% select(contains("pct_")))

twfe_credit1 <- feols(Trees ~ treat:post:intensity
                       + treat:post:intensity:`control_contest`
                       | Year + property_ID, 
                      data = matched_data_long
                      , vcov = ~property_ID)
summary(twfe_credit1)

twfe_credit2 <- feols(Trees ~ treat:post:intensity
                       + treat:post:intensity:`control_contest`
                       + treat:post:intensity:asinh(dollars_ha)
                      | Year + property_ID, 
                      data = matched_data_long
                      , vcov = ~property_ID)
summary(twfe_credit2)

twfe_credit3 <- feols(Trees ~ treat:post:intensity
                       + treat:post:intensity:`control_contest`
                       + treat:post:intensity:asinh(cpov_pct_2007)
                       + treat:post:intensity:asinh(dollars_ha)
                      | Year + property_ID, 
                      data = matched_data_long
                      , vcov = ~property_ID)
summary(twfe_credit3)

twfe_credit4 <- feols(Trees ~ treat:post:intensity
                       + treat:post:intensity:`control_contest`
                       + treat:post:intensity:asinh(cpov_pct_2007)
                       + treat:post:intensity:asinh(dollars_ha)
                       + treat:post:intensity:asinh(pct_CreditoBancoANY)
                       + treat:post:intensity:asinh(pct_CreditoIndap)
                       + treat:post:intensity:asinh(pct_LineaCredito)
                      | Year + property_ID, 
                      data = matched_data_long
                      , vcov = ~property_ID)
summary(twfe_credit4)

twfe_credit5 <- feols(Trees ~ treat:post:intensity
                       + treat:post:intensity:`control_contest`
                       + treat:post:intensity:asinh(cpov_pct_2007)
                      + treat:post:intensity:asinh(dollars_ha)
                       + treat:post:intensity:asinh(pct_CreditoBancoANY)
                       + treat:post:intensity:asinh(pct_CreditoIndap)
                       + treat:post:intensity:asinh(pct_LineaCredito)
                      + treat:post:intensity:asinh(pct_SeguroAgricola)
                      + treat:post:intensity:extension
                      | Year + property_ID,
                      data = matched_data_long
                      , vcov = ~property_ID)
summary(twfe_credit5)

models_credit = list("(1)" = twfe_credit1,
                        "(2)" = twfe_credit2,
                        "(3)" = twfe_credit3,
                        "(4)" = twfe_credit4,
                     "(5)" = twfe_credit5
)


rows <- tribble(~term, ~`(1)`, ~`(2)`, ~`(3)`, ~`(4)`, ~`(5)`, 
                'Control group', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1'
                , 'Pre-treat mean', as.character(trees_all), as.character(trees_all), as.character(trees_all), as.character(trees_all), as.character(trees_all)
)%>%
  as.data.frame()

f1 <- function(x) format(round(x, 5), big.mark=",")

modelsummary(models_credit,
             output="latex",
             title = '\\label{twfe-credit}Heterogeneous impacts of Native Forest Law subsidies.',
             fmt = f1, # 4 digits and trailing zero
             vcov = ~property_ID,
             stars = c('*' = .1, '**' = .05, '***' = .01),
             coef_rename = c("treat:post:intensity" = "Intensity",
                             "treat:post:intensity:control_contestPequeños Propietarios" = "Intensity x Smallholder",
                             "treat:post:intensity:asinh(dollars_ha)" = "Intensity x IHS(USD per hectare)",
                             "treat:post:intensity:asinh(cpov_pct_2007)" = "Intensity x IHS(Poverty %)",
                             "treat:post:intensity:asinh(pct_CreditoBancoANY)" = "Intensity x IHS(Bank credit %)",
                             "treat:post:intensity:asinh(pct_LineaCredito)" = "Intensity x IHS(Agribusiness credit %)",
                             "treat:post:intensity:asinh(pct_CreditoIndap)" = "Intensity x IHS(INDAP credit %)",
                             "treat:post:intensity:asinh(pct_SeguroAgricola)" = "Intensity x IHS(Ag. insurance %)",
                             "treat:post:intensity:extension" = "Intensity x Extensionist"
                             ),
             gof_omit = 'DF|Deviance|Adj|Within|Pseudo|AIC|BIC|Log|Year|FE|Std|RMSE'
             , add_rows = rows
             , notes = "Standard errors are clustered at the property level."
)%>%
  kable_styling(latex_options = c("hold_position"))%>%
  add_header_above(c("Outcome" = 1, "Forest" = 5)) %>%
  kableExtra::save_kable(paste0(here("analysis_main", "results"), "/twfe_credit_table.tex"))


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  Credit access marginal effects plots
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
library(patchwork)
library(marginaleffects)
me_data <- matched_data_long %>%
  mutate(treatment = as.numeric(treat) * post * intensity,
         ihs_cpov = asinh(cpov_pct_2007),
         ihs_CreditoBanco = asinh(pct_CreditoBancoANY),
         ihs_CreditoIndap = asinh(pct_CreditoIndap),
         ihs_LineaCredito = asinh(pct_LineaCredito),
         ihs_dollars_ha = asinh(dollars_ha)
  )
matched_trees_credito <- feols(Trees ~ treatment*ihs_cpov
                            + treatment:ihs_CreditoBanco
                            + treatment:ihs_CreditoIndap
                            + treatment:ihs_LineaCredito
                            + treatment:ihs_dollars_ha
                            | Year + property_ID, data = me_data %>% filter(is.finite(treatment)))


credito_ME <- marginaleffects::plot_comparisons(matched_trees_credito, variables = "treatment", condition = list("ihs_CreditoBanco"))+
  theme_minimal()+
  geom_hline(yintercept = 0)+
  ylab("Expected effect of\naward on forest cover")+
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        plot.margin = unit(c(0,0,0,0), "cm"))+
  scale_x_continuous(#labels = scales::label_percent(),
                 #    limits = c(0.011, .395), 
                 breaks = c(0.05, 0.15, 0.25)
  )
credito_ME

credito_density <- ggplot(me_data %>% filter(treat ==1), aes(x = ihs_CreditoBanco)) +
  geom_histogram(aes(y=..density..), fill = palette$light_grey, color = palette$dark) + 
  geom_density(aes(y=..density..), bw = 0.015) +
  theme_minimal()+theme(plot.margin = unit(c(0,0,0,0.18), "cm"))+
  xlab("Inverse hyperbolic sine of comuna-level bank credit utilization (%)") + ylab("Density\n")+
  scale_x_continuous(#labels = scales::label_percent(),
                    # limits = c(0.011, .395), 
                     breaks = c(0.05, 0.15, 0.25)
                     )
credito_density

credito_MEplot <- ggarrange(credito_ME, credito_density, ncol = 1, nrow = 2,
          labels = NULL#c("A", "B"),
        #  legend = "bottom", common.legend = T
          )
credito_MEplot
ggsave(plot = credito_MEplot, paste0(here("analysis_main", "figs"), "/Meffects_credito.png"), width = 7, height = 7)
ggsave(plot = credito_MEplot, paste0(here("analysis_main", "figs_pdf"), "/Meffects_credito.pdf"), width = 7, height = 7)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  Comuna poverty marginal effects plots
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

matched_trees_cpov <- feols(Trees ~ + treatment*ihs_cpov
                            + treatment:dollars_ha
                            | Year + property_ID, data = me_data %>% filter(is.finite(treatment)))


ihs_cpov_ME <- marginaleffects::plot_comparisons(matched_trees_cpov, variables = "treatment", condition = list("ihs_cpov"))+
  theme_minimal()+
  geom_hline(yintercept = 0)+
  ylab("Expected effect of\naward on forest cover")+
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        plot.margin = unit(c(0,0,0,0), "cm"))+
  scale_x_continuous(labels = scales::label_percent(),
                     limits = c(0.03, .3714), 
                     breaks = c(0.1, 0.2, 0.3)
  )
ihs_cpov_ME

ihs_cpov_density <- ggplot(me_data %>% filter(treat ==1), aes(x = ihs_cpov)) +
  geom_histogram(aes(y=..density..), fill = palette$light_grey, color = palette$dark) + 
  geom_density(aes(y=..density..), bw = 0.015) +
  theme_minimal()+
  theme(plot.margin = unit(c(0,0,0,0.45), "cm"),
        panel.grid.minor.y = element_blank())+
  xlab("Inverse hyperbolic sine of comuna-level poverty (%)") + ylab("Density\n")+
  scale_y_continuous(breaks = seq(0, 10, by = 2)) + 
  scale_x_continuous(limits = c(0.03, .3714), breaks = c(.1, .2, .3))
ihs_cpov_density

MEplot <- ggarrange(ihs_cpov_ME, ihs_cpov_density, ncol = 1, nrow = 2,
                    labels = NULL#c("A", "B"),
                    #  legend = "bottom", common.legend = T
)
MEplot

#%%%%%%%%%%%%%%%%%%%%
#### Combining spec chart and comuna poverty marginal effects plots
#%%%%%%%%%%%%%%%%%%%%


schart_MEplot <- ggarrange(spec_chart, MEplot 
                               , ncol = 2, nrow = 1,
                               labels = c("A", "B")
                               #  legend = "bottom", common.legend = T
)
schart_MEplot

ggsave(plot = schart_MEplot, paste0(here("analysis_main", "figs"), "/schart_ME_duo.png"), width = 10, height = 5)
ggsave(plot = schart_MEplot, paste0(here("analysis_main", "figs_pdf"), "/schart_ME_duo.pdf"), width = 10, height = 5)



#%%%%%%%%%%%%%%%%%%%%
#### Same marginal effects plot separated by contest
#%%%%%%%%%%%%%%%%%%%%

matched_trees_cpov_contest <- feols(Trees ~ treatment*ihs_cpov*control_contest
                                    + treatment:dollars_ha
                            | Year + property_ID, data = me_data %>% filter(is.finite(treatment)))
summary(matched_trees_cpov_contest, vcov = ~property_ID)

ihs_cpov_ME <- marginaleffects::plot_comparisons(matched_trees_cpov_contest, variables = "treatment", condition = list("ihs_cpov", "control_contest"))+
  theme_minimal()+
  geom_hline(yintercept = 0, linetype = "dashed")+
  ylab("Expected effect of\naward on forest cover")+
  theme(axis.title.x = element_blank(),
        axis.text.x = element_blank(),
        plot.margin = unit(c(0,0,0,0), "cm"),
        legend.position = "none")+
  scale_color_manual(values = c(palette$red, palette$blue))+
  scale_fill_manual(values = c(palette$red, palette$blue))+
  scale_x_continuous(limits = c(0.03, .3714), breaks = c(.1, .2, .3))
ihs_cpov_ME

ihs_cpov_density <- ggplot(me_data %>% filter(treat ==1), aes(x = ihs_cpov)) +
  geom_histogram(aes(y=..density.., fill = `Contest type`), color = palette$dark, alpha = 0.65) + 
  geom_density(aes(y=..density.., color = `Contest type`), bw = 0.01) +
  theme_minimal()+
  theme(plot.margin = unit(c(0,0,0,0.435), "cm"),
        legend.position = "bottom",
        panel.grid.minor.y = element_blank())+
  xlab("Inverse hyperbolic sine of comuna-level poverty (%)") + ylab("Density\n")+
  scale_color_manual(values = c(palette$red, palette$blue))+
  scale_fill_manual(values = c(palette$red, palette$blue))+
  scale_y_continuous(breaks = seq(0, 20, by = 5)) +
  scale_x_continuous(limits = c(0.03, .3714), breaks = c(.1, .2, .3))
ihs_cpov_density

MEplot_contest <- ggarrange(ihs_cpov_ME, ihs_cpov_density, ncol = 1, nrow = 2,
                    labels = NULL#c("A", "B")
                   # , legend = "bottom", common.legend = F
)
MEplot_contest
ggsave(plot = MEplot_contest, paste0(here("analysis_main", "figs"), "/Meffects_comunapov_contest.png"), width = 7, height = 7)
ggsave(plot = MEplot_contest, paste0(here("analysis_main", "figs_pdf"), "/Meffects_comunapov_contest.pdf"), width = 7, height = 7)




#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#### Alternative matching approaches
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

ratios <- seq(from = 1, to = 5)
calipers <- c(0.25, 0.5,1,2, "none")
altmatch_results <- twfe_trees_all %>% tidy(vcov = ~property_ID) %>% mutate(ratio = 3, caliper = "none", outcome = "Tree cover") 
for(calip in calipers){
  
  for(r in ratios){
    
    if(r == 3 & calip == "none"){
      altmatch_results <- altmatch_results
      
    } else{
      
      this_data <- readRDS(paste0(clean_data_dir, "/matched_data_long_", r, "_", calip,  ".rds"))%>%
        mutate(post = ifelse(treat == 1 & Year >= first.treat, 1, 0),
               intensity = ifelse(treat == 1, rptpre_superficie_bonificada/rptpre_superficie_predial, 0))
      
      ##### Trees
      twfe_trees <- feols(Trees ~ treat : post : intensity| Year + property_ID, data = this_data)
      altmatch_results <- twfe_trees %>% tidy(vcov = ~property_ID) %>% mutate(ratio = r, caliper = calip, outcome = "Tree cover") %>% rbind(altmatch_results)
      
    }
    
  }
  
}



plot_models <- altmatch_results %>%
  select(-term)%>%
  mutate(term = as.numeric(ratio),
         model = caliper)%>%
  arrange(-term)

altmatch_pal <- c(palette$blue, palette$red, palette$dark_green, palette$gold, palette$dark)

spec_altmatch <- dwplot(plot_models,
                     whisker_args = list(size = 1.1,
                                         aes(colour = model)),
                     dot_args = list(
                       aes(fill = model
                           #  , shape = model
                       ), 
                       size = 3,
                       shape = 21,
                       color = palette$white)
) + 
  theme_bw() + 
  geom_vline(xintercept = 0, linetype = "dashed")+
  labs(#title = "ATT estimates by contest group", 
    x = "ATT for tree cover (main specification)", 
    y = "# of nearest neighbors") +
  theme(plot.title = element_text(face="bold"),
        legend.position = "bottom",
        legend.background = element_rect(colour="grey80"),
        legend.title.align = .5,
        axis.text.y = element_text(angle = 90, vjust = 0.5, hjust=0.5)
  ) +
  coord_flip()+
  scale_x_continuous(minor_breaks = c(-0.02, -0.01, 0, 0.01, 0.02, 0.03),
                     limits = c(-0.01, 0.035))+
  #  scale_shape_discrete(name  = "Outcome", breaks = c(0, 1, 2)) + # breaks assign shapes
  scale_color_manual(values = altmatch_pal, name = "Caliper") +# start/end for light/dark greys
  scale_fill_manual(values = altmatch_pal, name = "Caliper") # start/end for light/dark greys
spec_altmatch

ggsave(plot = spec_altmatch, paste0(here("analysis_main", "figs"), "/spec_chart_altmatch.png"), width = 8, height = 5)
ggsave(plot = spec_altmatch, paste0(here("analysis_main", "figs_pdf"), "/spec_chart_altmatch.pdf"), width = 8, height = 5)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  Cohort-specific tree cover estimates
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

cohorts <- seq(2009, 2018, by = 1)
cohort_results <- data.frame()
for(i in cohorts){
  this_twfe <- feols(Trees ~ treat : post : intensity| Year + property_ID, data = matched_data_long %>% filter(first.treat %in% c(0, i)))
  
  this_summary <- summary(this_twfe, vcov = ~property_ID)
  
  cohort_results <- data.frame("cohort" = i, "coef" = this_summary$coefficients, "se" = this_summary$se)%>%
    rbind(cohort_results)
  print(i)
}

library(rio)
export(cohort_results, "results/cohort_results.rds")
