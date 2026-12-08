library(dplyr)
library(fixest)
library(sf)
library(kableExtra)
library(modelsummary)
library(here)
library(ggplot2)
library(ggpubr)
library(janitor)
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

dollar_per_utm <- 36679 * 0.0010274427

matched_data_long <- readRDS(paste0(clean_data_dir, "/matched_data_long.rds"))%>%
  mutate(post = ifelse(treat == 1 & Year >= first.treat, 1, 0),
         dollars = ifelse(treat == 1, rptpro_monto_total*dollar_per_utm, 0),
         dollars_ha = ifelse(treat == 1, dollars/rptpre_superficie_predial/100, 0))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Trees
twfe_trees_all <- feols(Trees ~ treat : post : dollars_ha| Year + property_ID, data = matched_data_long)
summary(twfe_trees_all, vcov = ~property_ID)

twfe_trees_smallholder <- feols(Trees ~ treat : post : dollars_ha| Year + property_ID, data = matched_data_long %>% filter(control_contest != "Otros Interesados"))
summary(twfe_trees_smallholder, vcov = ~property_ID)

twfe_trees_other <- feols(Trees ~ treat : post : dollars_ha| Year + property_ID, data = matched_data_long %>% filter(control_contest == "Otros Interesados"))
summary(twfe_trees_other, vcov = ~property_ID)

twfe_trees_pov <- feols(Trees ~ treat:post:dollars_ha + treat:post:dollars_ha:asinh(cpov_pct_2007)| Year + property_ID, data = matched_data_long)
summary(twfe_trees_pov, vcov = ~property_ID)


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  regression table for smallholders and other interested parties

models_dollars = list("(1)" = twfe_trees_all,
                      "(2)" = twfe_trees_smallholder,
                      "(3)" = twfe_trees_other,
                      "(4)" = twfe_trees_pov
)

trees_smallholder <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest != "Otros Interesados")$Trees, na.rm = T)  , digits = 3)
trees_other <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 & control_contest == "Otros Interesados")$Trees, na.rm = T)  , digits = 3)
trees_all <- round(mean(subset(matched_data_long, Year < first.treat & treat == 1 )$Trees, na.rm = T)  , digits = 3)
rows <- tribble(~term, ~`(1)`, ~`(2)`, ~`(3)`, ~`(4)`,
                'Contest', 'All', 'Smallholder', 'Other interested', 'All',
                'Control group', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1', 'matched 3-to-1'
                #, 'Pre-treat mean', as.character(trees_all), as.character(trees_smallholder), as.character(trees_other), as.character(trees_all)
)%>%
  as.data.frame()

f1 <- function(x) format(round(x, 7), big.mark=",")
#options("modelsummary_format_numeric_latex" = "plain")

modelsummary(models_dollars,
             output="latex",
             title = '\\label{tab:twfe-dollars-ha}Estimates of subsidy impact on tree cover using alternate dollars per hectare continuous treatment definition.',
             fmt = f1, # 4 digits and trailing zero
             vcov = ~property_ID,
             stars = c('*' = .1, '**' = .05, '***' = .01),
             coef_rename = c("treat:post:dollars_ha" = "USD hundreds per hectare",
                             "treat:post:dollars_ha:asinh(cpov_pct_2007)" = "USD hundreds per hectare x IHS(Poverty %)"
                             ),
             gof_omit = 'DF|Deviance|Adj|Within|Pseudo|AIC|BIC|Log|Year|FE|Std|RMSE'
             , add_rows = rows
             , notes = "Standard errors are clustered at the property level."
)%>%
  kable_styling(latex_options = c("hold_position"))%>%
  #add_header_above(c("Contest" = 1, "All" = 2, "Smallholders" = 1, "Other Interested Parties" = 1))%>%
  add_header_above(c("Outcome" = 1, "Forest" = 4))%>%
  kableExtra::save_kable(paste0(here("analysis_main", "results"), "/twfe_dollars_table.tex"))

