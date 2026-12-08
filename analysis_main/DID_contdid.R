library(did)
library(Rcpp)
library(tidyverse)
library(fixest)
library(sf)
library(kableExtra)
library(ggpubr)
library(here)
library(contdid)
#my_data_dir <- here::here("remote")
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


matched_data_long <- readRDS(paste0(clean_data_dir, "/matched_data_long.rds")) %>%
  mutate(
    dose_post = rptpre_superficie_bonificada / rptpre_superficie_predial
  ) %>%
  filter(is.na(dose_post) | (is.finite(dose_post) & dose_post >= 0))


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
###############  Callaway contdid estimates
library(plm)

contdata <- matched_data_long %>%
  left_join(dose_check %>% select(property_ID, intensity),
            by = "property_ID") %>%
  mutate(intensity = if_else(first.treat > 0, intensity, 0)) %>%
  filter(is.finite(intensity), intensity <= 1) %>%
  distinct(property_ID, Year, .keep_all = TRUE) %>%
  make.pbalanced(index = c("property_ID", "Year")) %>%
  group_by(property_ID) %>%
  filter(
    all(!is.na(Trees)),
    all(!is.na(intensity))
  ) %>%
  ungroup()

library(contdid)


set.seed(10260701)
cd_res <- cont_did(
  yname = "Trees",
  tname = "Year",
  idname = "property_ID",
  dname = "intensity",
  data = contdata,
  # xformla= ~ ind_dist + natin_dist + city_dist + elev + pop + Forest + Plantation + Grassland_baseline + Crop_baseline + Trees_trend + Trees0800
  # , xformla not yet
  gname = "first.treat",
  target_parameter = "level",
  aggregation = "eventstudy",
  treatment_type = "continuous",
  control_group = "notyettreated",
  cband = TRUE,
  base_period = "universal",
  clustervars = "property_ID"
)

summary(cd_res)
att.ovr <- cd_res$overall_att$overall.att
se.ovr <- cd_res$overall_att$overall.se
es_res <- cd_res$event_study
contdid_results <- data.frame(contest = "Combined",
                              e = es_res$egt,
                              ATT = es_res$att.egt,
                              se = es_res$se.egt,
                              crit = es_res$crit.val.egt[1])

contdid_plot <- ggplot(contdid_results %>% filter(contest == "Combined", e >= -15),
                       aes(x = e, y = ATT)) + 
  labs(y = "ATT (Callaway et al. continuous DID)", x = "Years since enrollment", title = "Event study using continuous DID estimator")+
  geom_hline(yintercept = 0, color = palette$dark, linewidth = 0.25)+
  geom_errorbar(aes(ymin= ATT - crit*se, ymax=ATT + crit*se), width = 0.1, linewidth = 0.4, color = palette$blue)+
  geom_vline(xintercept = -1, linetype = "dashed", color = palette$dark, linewidth = 0.25)+
  geom_point(color = palette$green)+
  theme_classic()+
  theme(legend.title = element_blank(),
        plot.title = element_text(hjust = 0.5))
contdid_plot



cd_res <- cont_did(
  yname = "Trees",
  tname = "Year",
  idname = "property_ID",
  dname = "intensity",
  data = contdata %>% filter(control_contest == "Otros Interesados"),
  # xformla= ~ ind_dist + natin_dist + city_dist + elev + pop + Forest + Plantation + Grassland_baseline + Crop_baseline + Trees_trend + Trees0800
  # , xformla not yet
  gname = "first.treat",
  target_parameter = "level",
  aggregation = "eventstudy",
  treatment_type = "continuous",
  control_group = "notyettreated",
  cband = TRUE,
  base_period = "universal",
  clustervars = "property_ID"
)

summary(cd_res)
att.ovr <- cd_res$overall_att$overall.att
se.ovr <- cd_res$overall_att$overall.se
es_res <- cd_res$event_study
contdid_results <- data.frame(contest = "Other interested",
                              e = es_res$egt,
                              ATT = es_res$att.egt,
                              se = es_res$se.egt,
                              crit = es_res$crit.val.egt[1]) %>%
  rbind(contdid_results)

contdid_plot_other <- ggplot(contdid_results %>% filter(contest == "Other interested", e >= -15), 
                             aes(x = e, y = ATT)) + 
  labs(y = "ATT (Callaway et al. continuous DID)", x = "Years since enrollment", title = "Other interested parties (continuous DID estimator)")+
  geom_hline(yintercept = 0, color = palette$dark, linewidth = 0.5)+
  geom_errorbar(aes(ymin= ATT - crit*se, ymax=ATT + crit*se), width = 0.1, linewidth = 0.4, color = palette$red)+
  geom_vline(xintercept = -1, linetype = "dashed", color = palette$dark, linewidth = 0.25)+
  geom_point(color = palette$red)+
  ylim(-0.0208, 0.0308) +
  theme_classic()+
  theme(legend.title = element_blank(),
        plot.title = element_text(hjust = 0.5))
contdid_plot_other


cd_res <- cont_did(
  yname = "Trees",
  tname = "Year",
  idname = "property_ID",
  dname = "intensity",
  data = contdata %>% filter(control_contest != "Otros Interesados"),
  # xformla= ~ ind_dist + natin_dist + city_dist + elev + pop + Forest + Plantation + Grassland_baseline + Crop_baseline + Trees_trend + Trees0800
  # , xformla not yet
  gname = "first.treat",
  target_parameter = "level",
  aggregation = "eventstudy",
  treatment_type = "continuous",
  control_group = "notyettreated",
  cband = TRUE,
  base_period = "universal",
  clustervars = "property_ID"
)

summary(cd_res)
att.ovr <- cd_res$overall_att$overall.att
se.ovr <- cd_res$overall_att$overall.se
es_res <- cd_res$event_study
contdid_results <- data.frame(contest = "Smallholder",
                              e = es_res$egt,
                              ATT = es_res$att.egt,
                              se = es_res$se.egt,
                              crit = es_res$crit.val.egt[1]) %>%
  rbind(contdid_results)

contdid_plot_smallholder <- ggplot(contdid_results %>% filter(contest == "Smallholder", e >= -15), 
                                   aes(x = e, y = ATT)) + 
  labs(y = "ATT (Callaway et al. continuous DID)", x = "Years since enrollment", title = "Smallholders (continuous DID estimator)")+
  geom_hline(yintercept = 0, color = palette$dark, linewidth = 0.25)+
  geom_errorbar(aes(ymin= ATT - crit*se, ymax=ATT + crit*se), width = 0.1, linewidth = 0.4, color = palette$blue)+
  geom_vline(xintercept = -1, linetype = "dashed", color = palette$dark, linewidth = 0.5)+
  geom_point(color = palette$blue)+
  ylim(-0.0205, 0.0308) +
  theme_classic()+
  theme(legend.title = element_blank(),
        plot.title = element_text(hjust = 0.5))
contdid_plot_smallholder

ggarrange(contdid_plot_smallholder, contdid_plot_other, ncol = 1, nrow = 2,
          labels = c("A", "B"),
          legend = "bottom", common.legend = T)
ggsave(paste0(here("analysis_main", "figs"), "/eventstudy_contdid_duo.png"), width = 5.5, height = 8)
ggsave(paste0(here("analysis_main", "figs_pdf"), "/eventstudy_contdid_duo.pdf"), width = 5.5, height = 8)

