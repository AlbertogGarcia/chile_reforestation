library(tidyverse)
library(stringi)
library(readxl)

#my_data_dir <- here::here("remote")
rm(list = setdiff(ls(), "my_data_dir"))

output_dir <- file.path(my_data_dir, "data", "native_forest_law", "cleaned_output")

select <- dplyr::select

accents <- function(x){
  x <- stri_trans_general(x, id = "Latin-ASCII")
}


dollar_per_utm <- 36679 * 0.0010274427

data_enrolled <- readRDS(paste0(output_dir, "/covariates_enrolled.rds"))%>%
  mutate(treat = 1,
         pre_comuna = accents(tolower(pre_comuna)))

data_neverenrolled <- readRDS(paste0(output_dir, "/covariates_neverenrolled2.rds"))%>%
  mutate(treat = 0,
         first.treat = 0,
         pre_comuna = accents(tolower(desccomu)))%>% 
  mutate_at("polyarea", as.double)



# xls files downloaded from CONAF
#stands
rodal_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/rodal.xlsx"))
#activities
actividades_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/actividad.xlsx"))


property_df <- readRDS(paste0(output_dir, "/property_df.rds")) %>%
  mutate(pre_comuna = accents(tolower(rptpre_comuna)),
         timber = as.numeric(ifelse(rptpro_objetivo_manejo == "PRODUCCION MADERERA", 1, 0)),
         proportion_subsidized = ifelse(rptpre_superficie_predial != 0, rptpro_superficie / rptpre_superficie_predial,NA),
         extensionista = ifelse(rptpro_tipo_presenta == "Extensionista", 1, 0)
  )%>%
  group_by(pre_comuna, rptpre_id, ROL)%>%
  slice_head()

activity_df <- rodal_df %>%
  full_join(actividades_df, by = "rptro_id") %>%
  mutate(TRUE_col = TRUE)%>%
  select(rptac_tipo, rptpre_id, TRUE_col
         )%>%
  distinct()%>%
  pivot_wider(names_from = rptac_tipo, values_from = TRUE_col, values_fill = FALSE)


enrolled_data <- data_enrolled %>%
  left_join(property_df, by = c("rptpre_id", "rptpro_id", "pre_comuna", "ROL", "rptpro_ano"))%>%
  group_by(ID)%>%
  mutate(first.treat = min(rptpro_ano))%>%
  filter(rptpro_ano == min(rptpro_ano))%>%
  slice_head()%>%
  ungroup %>%
  left_join(activity_df, by = "rptpre_id")

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## Add in comuna-level poverty and 2007 AG census data

comunal_pov <- readxl::read_excel(paste0(my_data_dir,"/data/analysis_lc/comunal_poverty.xlsx")
                        )%>%
  mutate(comuna = tolower(accents(comuna)))
table(comunal_pov$comuna)

censo2007_credito <- readRDS(paste0(output_dir, "/censo2007_credito.rds"))%>%
  select(-c(region))

comunal_pov_credit_codigoA <- comunal_pov %>%
  inner_join(censo2007_credito, by = c("codigo" = "dir_comuna")) %>%
  rename(comuna = comuna.x) %>%
  select(-comuna.y, -glosa)

comunal_pov_credit_codigoB <- comunal_pov %>%
  inner_join(censo2007_credito, by = c("codigo" = "dir_comuna")) %>%
  rename(comuna = comuna.y) %>%
  select(-comuna.x, -glosa)

comunal_pov_credit_nombre <- comunal_pov %>%
  inner_join(censo2007_credito, by = "comuna") %>%
  select(-glosa, -dir_comuna)

comunal_pov_credit <- bind_rows(comunal_pov_credit_nombre, comunal_pov_credit_codigoA, comunal_pov_credit_codigoB) %>%
  distinct() %>%
  select(-c(codigo, dir_region, dir_provincia, cpov_pct_2009, cpov_index_2009, cpov_pct_2008, cpov_index_2008))%>%
  mutate_at(vars(cpov_index_2007, cpov_pct_2007), as.numeric) %>%
  mutate(across(contains("pct"), ~./100))
length(unique(comunal_pov_credit$comuna))

saveRDS(comunal_pov_credit, paste0(output_dir, "/comunal_pov_credit.rds"))


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

all_property_wide <- enrolled_data %>%
  bind_rows(data_neverenrolled)%>%
  select(-ends_with("_1999"))%>%
  group_by(treat, ID)%>%
  dplyr::mutate(property_ID = cur_group_id())%>%
  ungroup %>%
  left_join(comunal_pov_credit, by = c("pre_comuna" = "comuna"))
 
table(all_property_wide$first.treat)
summary(all_property_wide$cpov_index_2007)

all_property_share_wide <- all_property_wide %>%
  mutate(lu_pixels_count = Forest + Plantation + Urban + Water + `Snow/ice` + `No data` + `Pasture and ag` + Shrub + `Permanent bare soil` + `Temporary bare soil`)%>%
  mutate_at(vars(Crop_2000:`Wetland_2018`), ~ . / pixels_count)%>%
  mutate_at(vars(Forest, Plantation), ~ . / lu_pixels_count)%>%
  mutate(property_hectares = pixels_count / 0.09,
         extension = ifelse(extensionista == 0 | is.na(extensionista), 0, 1),
         dollars_ha = ifelse(treat == 1, rptpro_monto_total*dollar_per_utm/rptpre_superficie_predial, 0),
         ind_dist = unlist(ind_dist),
         natin_dist = unlist(natin_dist),
         city_dist = unlist(city_dist)
  )

saveRDS(all_property_share_wide, paste0(output_dir, "/all_property_share_wide2.rds"))



# Find possible region columns
names(all_property_share_wide)[
  grepl("regi", names(all_property_share_wide), ignore.case = TRUE)
]

# Check completeness by treatment status
all_property_share_wide %>%
  sf::st_drop_geometry() %>%
  group_by(treat) %>%
  summarise(
    n = n(),
    ciren_region_missing = sum(is.na(ciren_region)),
    regidere_missing = sum(is.na(regidere))
  )
