# Harmonized score construction, regressions, and follow-through-weighted
# counterfactual plots.


rm(list = setdiff(ls(), "my_data_dir"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## Output directories
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

results_dir <- here::here("analysis_main", "results")

fig_dir <- here::here("analysis_main", "figs")
fig_pdf_dir <- here::here("analysis_main", "figs_pdf")

library(readxl)
library(tidyverse)
library(ggplot2)
library(ggpubr)
library(rio)
library(stringi)
library(fixest)
library(modelsummary)
library(kableExtra)
library(here)

`%ni%` <- Negate(`%in%`)  # "not in" function

#my_data_dir <- here::here("remote")
output_dir <- here::here(my_data_dir, "data", "native_forest_law", "cleaned_output")
clean_data_dir <- output_dir
select <- dplyr::select

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#### Read in and combine Native Forest Law admin data
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# fcn to remove accents
accents <- function(x){
  x <- stri_trans_general(x, id = "Latin-ASCII")
}

normalize_score_text <- function(x) {
  x <- accents(tolower(as.character(x)))
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", "-")
  stringr::str_replace_all(x, "(^-+|-+$)", "")
}

safe_max <- function(x, default = NA_real_) {
  x <- as.numeric(x)
  if (length(x) == 0L || all(is.na(x))) return(default)
  max(x, na.rm = TRUE)
}

safe_sum <- function(x, default = NA_real_) {
  x <- as.numeric(x)
  if (length(x) == 0L || all(is.na(x))) return(default)
  sum(x, na.rm = TRUE)
}

weighted_mean_safe <- function(x, w) {
  keep <- is.finite(x) & is.finite(w) & w > 0
  if (any(keep)) return(weighted.mean(x[keep], w[keep]))
  if (any(is.finite(x))) return(mean(x[is.finite(x)]))
  NA_real_
}

score_binary_100 <- function(x) {
  x_num <- suppressWarnings(as.numeric(as.character(x)))
  x_chr <- normalize_score_text(x)
  
  dplyr::case_when(
    is.na(x) ~ 0,
    !is.na(x_num) & x_num > 0 ~ 100,
    x_chr %in% c("si", "yes", "true", "verdadero") ~ 100,
    TRUE ~ 0
  )
}

dollar_per_utm <- 36679 * 0.0010274427

# xls files downloaded from CONAF
#projects
proyecto_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/proyecto.xlsx"))

# Keep contest year in a separate lookup so the original unified-2021 data
# objects below remain unchanged for the compliance and counterfactual work.
contest_year_df <- proyecto_df %>%
  transmute(rptpro_id, contest_year = as.integer(rptpro_ano), rptpro_literal)

if (any(is.na(contest_year_df$contest_year))) {
  stop("Every project must have rptpro_ano to construct varying-year scores.")
}

# These are the historical outer weights used only for the poverty-regression
# variables ending in _varying. All original, un-suffixed score variables below
# retain the unified 2021 specification.
annual_score_weights <- tibble::tribble(
  ~first_year, ~last_year, ~smallholder, ~w_vt, ~w_vi, ~w_vp, ~w_vps, ~outer_rule_status,
  2009L, 2012L, 1L, 0.50, 0.20, 0.10, 0.20, "verified",
  2009L, 2012L, 0L, 0.60, 0.10, 0.20, 0.10, "verified",
  2013L, 2015L, 1L, 0.50, 0.20, 0.10, 0.20, "verified",
  2013L, 2015L, 0L, 0.60, 0.20, 0.20, 0.00, "verified",
  2016L, 2016L, 1L, 0.50, 0.20, 0.10, 0.20, "assumed_from_2013_15",
  2016L, 2016L, 0L, 0.60, 0.20, 0.20, 0.00, "assumed_from_2013_15",
  2017L, 2018L, 1L, 0.45, 0.20, 0.30, 0.05, "verified",
  2017L, 2018L, 0L, 0.50, 0.30, 0.20, 0.00, "verified",
  2019L, 2021L, 1L, 0.40, 0.20, 0.35, 0.05, "verified",
  2019L, 2021L, 0L, 0.45, 0.20, 0.35, 0.00, "verified",
  2022L, 2026L, 1L, 0.40, 0.20, 0.35, 0.05, "verified",
  2022L, 2026L, 0L, 0.25, 0.20, 0.55, 0.00, "verified"
)

annual_score_weights_by_year <- annual_score_weights %>%
  rowwise() %>%
  mutate(contest_year = list(seq.int(first_year, last_year))) %>%
  tidyr::unnest(contest_year) %>%
  ungroup() %>%
  select(contest_year, smallholder, w_vt, w_vi, w_vp, w_vps, outer_rule_status)

attach_annual_weights <- function(df) {
  out <- df %>% left_join(annual_score_weights_by_year, by = c("contest_year", "smallholder"), relationship = "many-to-one")
  if (any(is.na(out$w_vt))) {
    missing <- out %>% filter(is.na(w_vt)) %>% distinct(contest_year, smallholder)
    stop("Missing year/contest rules: ", paste(capture.output(print(missing)), collapse = " "))
  }
  out
}

#properties and coordinates
predio_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/predio.xlsx"))
#owners
propietario_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/propietario.xlsx"))
#stands
rodal_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/rodal.xlsx"))
#activities
actividades_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/actividad.xlsx"))

coordinadas_df <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/program/coordinadas_predio.xlsx"))

# get comuna_pov and credit stats
comunal_pov_and_credito <- readRDS(paste0(output_dir, "/comunal_pov_credit.rds"))

#%%%%%%%%%%%%%%%%%%%%%%%%
### Combine together
#%%%%%%%%%%%%%%%%%%%%%%%
property_df <- proyecto_df %>%
  full_join(predio_df, by = "rptpro_id") %>%
  full_join(propietario_df, by = "rptpre_id")%>%
  mutate(`Contest type` = ifelse(rptpro_tipo_concurso == "Otros Interesados", "Other interested", "Smallholder"),
         received_bonus = as.numeric(ifelse(rptpro_tiene_bonificacion_saff == "No" | is.na(rptpro_tiene_bonificacion_saff) , 0, 1)),
         submitted_management_plan = as.numeric(
           !is.na(readr::parse_number(as.character(rptpro_plan_segun_saff)))
         )
  )%>%
  separate(rptpre_rol, into = c("rol1", "rol2", "additional_props"), remove = F)%>%
  mutate(ROL = paste0(rol1, "-", rol2),
         additional_props = ifelse(is.na(additional_props), 0, 1),
         indig_etnia = ifelse(is.na(rptprop_etnia) , 0, 1),
         rptprop_razon_social = accents(tolower(rptprop_razon_social)), 
         ind_comunidad = grepl(pattern = "indigena", rptprop_razon_social)*1,
         indigenous = ifelse(ind_comunidad == 1 | indig_etnia == 1, 1, 0),
         extensionista = ifelse(rptpro_tipo_presenta == "Extensionista", 1, 0),
         timber = ifelse(rptpro_objetivo_manejo == "PRODUCCION MADERERA", 1, 0),
         nontimber = ifelse(rptpro_objetivo_manejo == "PRODUCCION NO MADERERA", 1, 0),
         dollars_ha = rptpro_monto_total*dollar_per_utm/rptpre_superficie_predial)

# Identify owners so that multiple properties belonging to one owner are not
# automatically treated as a collective application. Adjust the candidate list
# if the owner identifier in propietario.xlsx has a different name.
owner_id_candidates <- c(
  "rptprop_id",
  "rptprop_rut",
  "rptprop_run",
  "rptprop_identificador"
)
owner_id_var <- owner_id_candidates[owner_id_candidates %in% names(property_df)][1]

if (length(owner_id_var) == 1L && !is.na(owner_id_var)) {
  property_df <- property_df %>%
    mutate(owner_key = as.character(.data[[owner_id_var]]))
} else {
  property_df <- property_df %>%
    mutate(owner_key = NA_character_)
  warning(
    "No owner identifier was found. Collective status is approximated from the number of properties."
  )
}

admin_df <- property_df %>%
  mutate(comuna = tolower(accents(rptpre_comuna))
  )%>%
  left_join(comunal_pov_and_credito, by = "comuna", relationship = "many-to-many")

# Get specific stands added in
rodal_admin_df <- admin_df %>%
  left_join(rodal_df, by = c("rptpre_id"), relationship = "many-to-many")



#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 1. Rebuild VT: terrain variables
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# The official rule is VT = 0.30 * TF + 0.70 * VE for both contests.
# TF is the forest-type score. VE is the literal-specific score.

rodal_project_df <- property_df %>%
  distinct(rptpro_id, rptpre_id, .keep_all = TRUE) %>%
  left_join(rodal_df, by = "rptpre_id", relationship = "many-to-many") %>%
  distinct(rptpro_id, rptro_id, .keep_all = TRUE)

# Forest-type score tables.
tf_maderera_100 <- c("ro-ra-co", "lenga", "siempreverde")
tf_maderera_75 <- c("roble-hualo", "esclerofilo", "co-ra-te")
tf_maderera_50 <- c("coihue-magallanes")
tf_maderera_25 <- c("cipres-cordillera", "cipres-guaitecas")

tf_nomaderera_100 <- c("ro-ra-co", "roble-hualo", "esclerofilo")
tf_nomaderera_75 <- c("co-ra-te")
tf_nomaderera_50 <- c("lenga", "siempreverde")
tf_nomaderera_25 <- c(
  "cipres-cordillera",
  "cipres-guaitecas",
  "coihue-magallanes"
)

tf_ecologico_100 <- c("roble-hualo", "esclerofilo", "xerofitico")
tf_ecologico_75 <- c(
  "alerce",
  "araucaria",
  "cipres-cordillera",
  "palma"
)
tf_ecologico_50 <- c("lenga", "siempreverde")
tf_ecologico_25 <- c(
  "cipres-guaitecas",
  "ro-ra-co",
  "co-ra-te",
  "coihue-magallanes"
)

# Literal-a species conservation scores.
ve_ecologico_100 <- c("peligro", "peligro-critico", "en-peligro")
ve_ecologico_75 <- c("vulnerable")
ve_ecologico_50 <- c(
  "rara",
  "especie-unica",
  "ambiente-unico",
  "representativa-diversidad-biologica"
)

# Literal-b product scores.
ve_nomaderera_productos_100 <- c("quillay", "ulmo", "avellano")
ve_nomaderera_productos_75 <- c("boldo")
ve_nomaderera_productos_50 <- c("fuinque", "maqui", "fuinque-maqui")

rodal_score_df <- rodal_project_df %>%
  mutate(
    forest_type = normalize_score_text(rptro_tipo_forestal),
    conservation_category = normalize_score_text(rptro_categoria_conservacion),
    species_name = normalize_score_text(rptro_especie),
    burned = score_binary_100(rptro_bosque_quemado) == 100,
    
    tf = case_when(
      rptpro_objetivo_manejo == "PRODUCCION MADERERA" &
        forest_type %in% tf_maderera_100 ~ 100,
      rptpro_objetivo_manejo == "PRODUCCION MADERERA" &
        forest_type %in% tf_maderera_75 ~ 75,
      rptpro_objetivo_manejo == "PRODUCCION MADERERA" &
        forest_type %in% tf_maderera_50 ~ 50,
      rptpro_objetivo_manejo == "PRODUCCION MADERERA" &
        forest_type %in% tf_maderera_25 ~ 25,
      
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        forest_type %in% tf_nomaderera_100 ~ 100,
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        forest_type %in% tf_nomaderera_75 ~ 75,
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        forest_type %in% tf_nomaderera_50 ~ 50,
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        forest_type %in% tf_nomaderera_25 ~ 25,
      
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        forest_type %in% tf_ecologico_100 ~ 100,
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        forest_type %in% tf_ecologico_75 ~ 75,
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        forest_type %in% tf_ecologico_50 ~ 50,
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        forest_type %in% tf_ecologico_25 ~ 25,
      TRUE ~ 0
    ),
    
    ve_ecologico = case_when(
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        conservation_category %in% ve_ecologico_100 ~ 100,
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        conservation_category %in% ve_ecologico_75 ~ 75,
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" &
        conservation_category %in% ve_ecologico_50 ~ 50,
      TRUE ~ NA_real_
    ),
    
    ve_productos = case_when(
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        (species_name %in% ve_nomaderera_productos_100 |
           conservation_category %in% ve_nomaderera_productos_100) ~ 100,
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        (species_name %in% ve_nomaderera_productos_75 |
           conservation_category %in% ve_nomaderera_productos_75) ~ 75,
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        (species_name %in% ve_nomaderera_productos_50 |
           conservation_category %in% ve_nomaderera_productos_50) ~ 50,
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" &
        !is.na(species_name) & species_name != "" ~ 25,
      TRUE ~ NA_real_
    )
  )

# VE also depends on activity type for non-timber projects and on forest
# development state for timber projects.
actividades_admin_df <- rodal_score_df %>%
  left_join(actividades_df, by = "rptro_id", relationship = "many-to-many") %>%
  mutate(
    activity_type = normalize_score_text(rptac_tipo),
    development_state = normalize_score_text(rptac_estado_desarrollo),
    development_fallback = normalize_score_text(rptro_categoria_conservacion),
    development_value = coalesce(development_state, development_fallback),
    
    ve_maderera_row = case_when(
      rptpro_objetivo_manejo != "PRODUCCION MADERERA" ~ NA_real_,
      str_detect(development_value, "irregular") ~ 50,
      development_value %in% c(
        "regeneracion",
        "repoblado",
        "monte-bravo-bajo"
      ) ~ 100,
      development_value == "monte-bravo-alto" ~ 75,
      development_value == "latizal-bajo" ~ 50,
      development_value %in% c("latizal-alto", "fustal-joven") ~ 25,
      TRUE ~ 15
    ),
    
    ve_nomaderera_activity = case_when(
      rptpro_objetivo_manejo != "PRODUCCION NO MADERERA" ~ NA_real_,
      str_detect(activity_type, "sendero") ~ 100,
      str_detect(activity_type, "corta-fuego|cortafuego") ~ 25,
      burned & activity_type %in% c(
        "corta-combustible",
        "zanja",
        "zanja-infiltracion",
        "corta-recuperacion",
        "fajina",
        "construccion-fajina",
        "empalizada",
        "empalizada-madera",
        "proteccion",
        "proteccion-individual",
        "plantacion-suplementaria",
        "limpia"
      ) ~ 100,
      TRUE ~ NA_real_
    )
  ) %>%
  group_by(rptro_id) %>%
  summarise(
    ve_maderera = safe_max(ve_maderera_row),
    ve_nomaderera_activity = safe_max(ve_nomaderera_activity),
    .groups = "drop"
  )

rodal_score <- rodal_score_df %>%
  left_join(actividades_admin_df, by = "rptro_id") %>%
  rowwise() %>%
  mutate(
    ve = case_when(
      rptpro_objetivo_manejo == "PRODUCCION NO MADERERA" ~
        safe_max(c(ve_productos, ve_nomaderera_activity), default = 0),
      rptpro_objetivo_manejo == "PRODUCCION MADERERA" ~
        coalesce(ve_maderera, 15),
      rptpro_objetivo_manejo ==
        "BOSQUE PRESERVACION Y FORMACIONES XEROFITICAS DE ALTO VALOR ECOLOGICO" ~
        coalesce(ve_ecologico, 0),
      TRUE ~ NA_real_
    )
  ) %>%
  ungroup()

# surface-weighting when a project contains more than one forest type or literal-specific category.
VT_score <- rodal_score %>%
  group_by(rptpro_id) %>%
  summarise(
    tf = weighted_mean_safe(tf, rptro_superficie),
    ve = weighted_mean_safe(ve, rptro_superficie),
    .groups = "drop"
  ) %>%
  mutate(VT = 0.30 * tf + 0.70 * ve) %>%
  right_join(
    property_df %>% distinct(rptpro_id) %>% select(rptpro_id),
    by = "rptpro_id"
  )


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 2. Rebuild VI and VPS: applicant and collective variables
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

project_property_structure <- property_df %>%
  distinct(rptpro_id, rptpre_id, .keep_all = TRUE) %>%
  group_by(rptpro_id) %>%
  summarise(
    n_predios = n_distinct(rptpre_id, na.rm = TRUE),
    total_predial_area = safe_sum(rptpre_superficie_predial),
    mean_predial_area = total_predial_area / n_predios,
    score_region = first(rptpre_region),
    score_comuna = first(rptpre_comuna),
    .groups = "drop"
  )

project_owner_structure <- property_df %>%
  distinct(rptpro_id, owner_key, indigenous) %>%
  group_by(rptpro_id) %>%
  summarise(
    n_owners = if (all(is.na(owner_key))) {
      NA_integer_
    } else {
      n_distinct(owner_key, na.rm = TRUE)
    },
    any_indigenous = any(indigenous == 1, na.rm = TRUE),
    any_non_indigenous = any(indigenous == 0, na.rm = TRUE),
    VPI = case_when(
      any_indigenous & any_non_indigenous ~ 75,
      any_indigenous ~ 100,
      TRUE ~ 0
    ),
    .groups = "drop"
  )

project_structure_df <- project_property_structure %>%
  left_join(project_owner_structure, by = "rptpro_id") %>%
  mutate(
    # Bases Administrativas section 6.2: a collective application must include
    # at least two properties belonging to different owners.
    is_collective = n_predios >= 2 &
      if_else(is.na(n_owners), TRUE, n_owners >= 2),
    # For an individual application, TP uses the applicant's total set of
    # silvo-agricultural properties. For a collective application, the rules
    # divide collective area by the number of properties.
    tp_surface = if_else(
      is_collective,
      mean_predial_area,
      total_predial_area
    ),
    region_clean = normalize_score_text(score_region),
    comuna_clean = normalize_score_text(score_comuna),
    region_group = case_when(
      comuna_clean %in% c(
        "lonquimay",
        "chaiten",
        "futaleufu",
        "hualaihue",
        "palena"
      ) ~ "south",
      region_clean %in% c("1", "i", "2", "ii", "3", "iii", "4", "iv", "15", "xv") |
        str_detect(
          region_clean,
          "arica|parinacota|tarapaca|antofagasta|atacama|coquimbo"
        ) ~ "north",
      region_clean %in% c("11", "xi", "12", "xii") |
        str_detect(region_clean, "aysen|magallanes|antartica") ~ "south",
      TRUE ~ "central"
    )
  )

project_contest_df <- property_df %>%
  distinct(rptpro_id, .keep_all = TRUE) %>%
  select(rptpro_id, rptpro_tipo_concurso)

# Smallholder TP thresholds vary geographically. Scores are 100/80/60/40/20.
VI_score_small <- project_structure_df %>%
  left_join(project_contest_df, by = "rptpro_id") %>%
  filter(rptpro_tipo_concurso != "Otros Interesados") %>%
  mutate(
    TP = case_when(
      region_group == "central" & tp_surface <= 10 ~ 100,
      region_group == "central" & tp_surface <= 20 ~ 80,
      region_group == "central" & tp_surface <= 40 ~ 60,
      region_group == "central" & tp_surface <= 80 ~ 40,
      region_group == "central" & tp_surface <= 200 ~ 20,
      
      region_group == "north" & tp_surface <= 10 ~ 100,
      region_group == "north" & tp_surface <= 20 ~ 80,
      region_group == "north" & tp_surface <= 40 ~ 60,
      region_group == "north" & tp_surface <= 80 ~ 40,
      region_group == "north" & tp_surface <= 500 ~ 20,
      
      region_group == "south" & tp_surface <= 45 ~ 100,
      region_group == "south" & tp_surface <= 100 ~ 80,
      region_group == "south" & tp_surface <= 220 ~ 60,
      region_group == "south" & tp_surface <= 580 ~ 40,
      region_group == "south" & tp_surface <= 800 ~ 20,
      TRUE ~ NA_real_
    ),
    VI_contest = 0.50 * TP + 0.50 * VPI
  ) %>%
  select(rptpro_id, TP, VPI, VI_contest, region_group, tp_surface)

# Other interested parties receive 100 points through 700 ha and 50 above 700.
VI_score_other <- project_structure_df %>%
  left_join(project_contest_df, by = "rptpro_id") %>%
  filter(rptpro_tipo_concurso == "Otros Interesados") %>%
  mutate(
    TP = case_when(
      is.na(tp_surface) ~ NA_real_,
      tp_surface <= 700 ~ 100,
      tp_surface > 700 ~ 50
    ),
    VI_contest = 0.50 * TP + 0.50 * VPI
  ) %>%
  select(rptpro_id, TP, VPI, VI_contest, region_group, tp_surface)

VI_score_contest <- bind_rows(VI_score_small, VI_score_other) %>%
  distinct(rptpro_id, .keep_all = TRUE)

# Combined-contest counterfactual: apply the Other Interested VI rule to all.
VI_score_together <- project_structure_df %>%
  mutate(
    TP_together = case_when(
      is.na(tp_surface) ~ NA_real_,
      tp_surface <= 700 ~ 100,
      tp_surface > 700 ~ 50
    ),
    VI_together = 0.50 * TP_together + 0.50 * VPI
  ) %>%
  select(rptpro_id, VPI, TP_together, VI_together)

# VPS applies only to smallholder collective applications and is based on the
# number of properties in the collective project.
VPS_score <- project_structure_df %>%
  left_join(project_contest_df, by = "rptpro_id") %>%
  mutate(
    VPS = case_when(
      rptpro_tipo_concurso == "Otros Interesados" ~ 0,
      !is_collective ~ 0,
      n_predios >= 10 ~ 100,
      n_predios >= 7 ~ 75,
      n_predios >= 4 ~ 50,
      n_predios >= 2 ~ 25,
      TRUE ~ 0
    )
  ) %>%
  select(rptpro_id, n_predios, n_owners, is_collective, VPS)

# Year-varying VPS is kept separate from VPS so the original unified-2021
# score and every downstream counterfactual object remain exactly as written.
# For Other Interested applicants in 2009--12, VPS is the area-weighted
# activity-priority score. Each activity receives the full stand area because
# activities apply to the whole stand.
legacy_employment_points <- function(literal, activity, forest_type, density) {
  literal <- toupper(as.character(literal))
  activity <- normalize_score_text(activity)
  forest_type <- normalize_score_text(forest_type)
  density <- suppressWarnings(as.numeric(density))
  a_high <- c("ro-ra-co", "co-ra-te", "siempreverde", "coihue-magallanes", "lenga", "araucaria", "alerce", "cipres-cordillera", "cipres-guaitecas")
  b_high <- c("roble-hualo", "ro-ra-co", "co-ra-te", "siempreverde", "coihue-magallanes", "lenga", "cipres-guaitecas")
  c_100 <- c("roble-hualo", "ro-ra-co", "co-ra-te", "siempreverde")
  c_75 <- c("ro-ra-co", "co-ra-te", "coihue-magallanes", "lenga")
  c_50_plant <- c("esclerofilo", "roble-hualo", "ro-ra-co", "co-ra-te", "coihue-magallanes", "lenga")
  c_50_limpia <- c("ro-ra-co", "co-ra-te", "siempreverde", "cipres-guaitecas")
  c_50_poda <- c("roble-hualo", "ro-ra-co", "co-ra-te", "siempreverde", "coihue-magallanes", "lenga", "cipres-guaitecas")
  c_100_regen <- c("siempreverde", "cipres-guaitecas")
  case_when(
    is.na(activity) | activity == "" ~ NA_real_,
    literal == "A" & str_detect(activity, "sender") ~ 100,
    literal == "A" & str_detect(activity, "control") ~ 75,
    literal == "A" & activity == "siembra-directa" & density >= 1000 ~ 50,
    literal == "A" & activity == "enriquecimiento" & density >= 330 & forest_type %in% a_high ~ 50,
    literal == "A" ~ 25,
    literal == "B" & str_detect(activity, "sender") ~ 100,
    literal == "B" & str_detect(activity, "clareo-no-maderero") & forest_type %in% b_high ~ 100,
    literal == "B" & str_detect(activity, "clareo-no-maderero") & forest_type == "esclerofilo" ~ 75,
    literal == "B" & str_detect(activity, "plantacion-suplementaria") & density >= 330 & forest_type %in% b_high ~ 50,
    literal == "B" ~ 25,
    literal == "C" & activity %in% c("clareo-temprano", "clareo-tardio") ~ 100,
    literal == "C" & activity == "raleo-latizal-bajo" & forest_type %in% c_100 ~ 100,
    literal == "C" & str_detect(activity, "plantacion-suplementaria") & density >= 660 & forest_type %in% c_100_regen ~ 100,
    literal == "C" & activity == "regeneracion" & forest_type %in% c_100_regen ~ 100,
    literal == "C" & str_detect(activity, "plantacion-suplementaria") & density >= 660 & forest_type %in% c_75 ~ 75,
    literal == "C" & activity == "regeneracion" & forest_type %in% c_75 ~ 75,
    literal == "C" & activity == "poda-baja" ~ 75,
    literal == "C" & str_detect(activity, "plantacion-suplementaria") & density >= 330 & forest_type %in% c_50_plant ~ 50,
    literal == "C" & activity == "limpia" & forest_type %in% c_50_limpia ~ 50,
    literal == "C" & activity == "poda-formacion" & forest_type %in% c_50_poda ~ 50,
    literal == "C" ~ 25,
    TRUE ~ 25
  )
}

legacy_other_vps <- rodal_project_df %>%
  select(rptpro_id, rptpro_literal, rptro_id, rptro_superficie, rptro_tipo_forestal) %>%
  left_join(contest_year_df %>% select(rptpro_id, contest_year), by = "rptpro_id") %>%
  left_join(actividades_df, by = "rptro_id", relationship = "one-to-many") %>%
  filter(contest_year <= 2012L) %>%
  mutate(employment_activity_points = legacy_employment_points(rptpro_literal, rptac_tipo, rptro_tipo_forestal, rptac_densidad), activity_area_weight = as.numeric(rptro_superficie)) %>%
  filter(!is.na(employment_activity_points), !is.na(activity_area_weight)) %>%
  group_by(rptpro_id) %>%
  summarise(VPS_employment_varying = weighted.mean(employment_activity_points, activity_area_weight), employment_activity_rows_varying = n(), .groups = "drop")

VPS_score_varying <- project_structure_df %>%
  left_join(project_contest_df, by = "rptpro_id") %>%
  left_join(contest_year_df %>% select(rptpro_id, contest_year), by = "rptpro_id") %>%
  left_join(legacy_other_vps, by = "rptpro_id") %>%
  mutate(
    smallholder = rptpro_tipo_concurso != "Otros Interesados",
    VPS_collective_varying = case_when(!smallholder ~ 0, !is_collective ~ 0, n_predios >= 10 ~ 100, n_predios >= 7 ~ 75, n_predios >= 4 ~ 50, n_predios >= 2 ~ 25, TRUE ~ 0),
    VPS_employment_varying = coalesce(VPS_employment_varying, 25),
    vps_employment_fallback_varying = !smallholder & contest_year <= 2012L & is.na(employment_activity_rows_varying),
    VPS_varying = case_when(smallholder ~ VPS_collective_varying, contest_year <= 2012L ~ VPS_employment_varying, TRUE ~ 0)
  ) %>%
  select(rptpro_id, contest_year, VPS_varying, VPS_employment_varying, vps_employment_fallback_varying)


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 3. Rebuild VP: project variables
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

actividad_rendimiento <- rodal_project_df %>%
  left_join(actividades_df, by = "rptro_id")%>%
  mutate(rendimiento = case_when(
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("xerofitico") ~ 0.5,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("esclerofilo", "palma", "cipres-cordillera") ~ 1.5,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 2.08,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("alerce") ~ 2.8,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %ni% c("xerofitico", "esclerofilo", "palma", "cipres-cordillera", "alerce", "co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 2.73,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("xerofitico") ~ 1.65,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("esclerofilo", "palma", "cipres-cordillera") ~ 4.95,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 6.86,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("alerce") ~ 9.21,
    rptpro_literal == "A" & rptac_tipo %in% c("enriquecimiento") & rptac_densidad >= 330 & rptro_tipo_forestal %ni% c("xerofitico", "esclerofilo", "palma", "cipres-cordillera", "alerce", "co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 9.01,
    rptpro_literal == "A" & rptac_tipo %in% c("zanja") & rptac_densidad >= 100 & rptac_densidad < 330 ~ 6.78,
    rptpro_literal == "A" & rptac_tipo %in% c("zanja") & rptac_densidad >= 330 ~ 22.38,
    rptpro_literal == "A" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %in% c("xerofitico") ~ 2.34,
    rptpro_literal == "A" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %in% c("esclerofilo", "palma", "cipres-cordillera") ~ 6.66,
    rptpro_literal == "A" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 7.86,
    rptpro_literal == "A" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %ni% c("xerofitico", "esclerofilo", "palma", "cipres-cordillera", "co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 9.46,
    rptpro_literal == "A" & rptac_tipo %in% c("control") & rptro_tipo_forestal %in% c("xerofitico", "esclerofilo", "palma", "cipres-cordillera") ~ 2,
    rptpro_literal == "A" & rptac_tipo %in% c("control") & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 3.2,
    rptpro_literal == "A" & rptac_tipo %in% c("control") & rptro_tipo_forestal %in% c("araucaria", "siempreverde", "alerce", "cipres-guaitecas", "coihue-magallanes", "lenga") ~ 3.2,
    rptpro_literal == "A" & rptac_tipo %in% c("control") & rptro_tipo_forestal %ni% c("araucaria", "siempreverde", "alerce", "cipres-guaitecas", "coihue-magallanes", "lenga", "co-ra-te", "ro-ra-co", "roble-hualo", "lenga", "xerofitico", "esclerofilo", "palma", "cipres-cordillera") ~ 4.8,
    rptpro_literal == "A" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %in% c("co-ra-te", "siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 1.38,
    rptpro_literal == "A" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %ni% c("co-ra-te", "siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 1.24,
    rptpro_literal == "A" & rptac_tipo %in% c("proteccion") & rptro_tipo_forestal %in% c("xerofitico", "esclerofilo", "palma", "cipres-cordillera") ~ 10.67,
    rptpro_literal == "A" & rptac_tipo %in% c("proteccion") & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 13.07,
    rptpro_literal == "A" & rptac_tipo %in% c("proteccion") & rptro_tipo_forestal %ni% c("xerofitico", "esclerofilo", "palma", "cipres-cordillera", "co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 16.27,
    rptpro_literal == "A" & rptac_tiene_cerco %in% c("Si", 1)~ 19.62,
    rptpro_literal == "B" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 6.66,
    rptpro_literal == "B" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 7.86,
    rptpro_literal == "B" & rptac_tipo %in% c("siembra-directa") & rptro_tipo_forestal %ni% c("xerofitico", "esclerofilo", "cipres-cordillera", "co-ra-te", "ro-ra-co", "roble-hualo", "lenga") ~ 9.46,
    rptpro_literal == "B" & rptac_tipo %in% c("limpia") & rptro_tipo_forestal %in% c("esclerofilo") ~ 1.33,
    rptpro_literal == "B" & rptac_tipo %in% c("limpia") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 3.2,
    rptpro_literal == "B" & rptac_tipo %in% c("limpia") & rptro_tipo_forestal %ni% c("esclerofilo", "siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 2.13,
    rptpro_literal == "B" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %in% c("esclerofilo") ~ 4,
    rptpro_literal == "B" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 8.61,
    rptpro_literal == "B" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %ni% c("esclerofilo", "siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 6.85,
    rptpro_literal == "B" & rptac_tipo %in% c("regeneracion") & rptro_tipo_forestal %in% c("esclerofilo") ~ 32.7,
    rptpro_literal == "B" & rptac_tipo %in% c("regeneracion") & rptro_tipo_forestal %in% c("roble-hualo") ~ 38.22,
    rptpro_literal == "B" & rptac_tipo %in% c("regeneracion") & rptro_tipo_forestal %in% c("cipres-cordillera") ~ 36.34,
    rptpro_literal == "B" & rptac_tipo %in% c("regeneracion") & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "lenga") ~ 15.84,
    rptpro_literal == "B" & rptac_tipo %in% c("regeneracion") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 20.83,
    rptpro_literal == "B" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 1.11,
    rptpro_literal == "B" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "co-ra-te", "lenga") ~ 1.28,
    rptpro_literal == "B" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "co-ra-te", "lenga", "esclerofilo", "cipres-cordillera") ~ 1.42,
    rptpro_literal == "B" &
      str_detect(rptac_tipo, "clareo") &
      (rptac_estado_desarrollo == "monte_bravo_bajo" |
         rptro_categoria_conservacion == "monte_bravo_bajo") &
      rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "cipres-cordillera", "lenga") ~ 9.5,
    rptpro_literal == "B" &
      str_detect(rptac_tipo, "clareo") &
      (rptac_estado_desarrollo == "monte_bravo_bajo" |
         rptro_categoria_conservacion == "monte_bravo_bajo") &
      rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "cipres-cordillera", "lenga") ~ 14.29,
    rptpro_literal == "B" &
      str_detect(rptac_tipo, "clareo") &
      (rptac_estado_desarrollo == "monte_bravo_alto" |
         rptro_categoria_conservacion == "monte_bravo_alto") &
      rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "cipres-cordillera", "lenga") ~ 5.7,
    rptpro_literal == "B" &
      str_detect(rptac_tipo, "clareo") &
      (rptac_estado_desarrollo == "monte_bravo_alto" |
         rptro_categoria_conservacion == "monte_bravo_alto") &
      rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "cipres-cordillera", "lenga") ~ 8.57,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 7.03,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga") ~ 7.53,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %in% c("co-ra-te") ~ 9.2,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "lenga", "esclerofilo", "cipres-cordillera", "co-ra-te") ~ 9.7,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 4.6,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga") ~ 5.1,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %in% c("co-ra-te") ~ 5.6,
    rptpro_literal == "B" & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto")) & str_detect(rptac_tipo, "raleo") & rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "lenga", "esclerofilo", "cipres-cordillera", "co-ra-te") ~ 6.1,
    rptpro_literal == "B" & str_detect(rptac_tipo, "poda") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 2,
    rptpro_literal == "B" & str_detect(rptac_tipo, "poda") & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga") ~ 3.33,
    rptpro_literal == "B" & str_detect(rptac_tipo, "poda") & rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "lenga", "esclerofilo", "cipres-cordillera") ~ 4,
    rptpro_literal == "B" & rptac_tipo %in% c("plantacion-suplementaria") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 1.6,
    rptpro_literal == "B" & rptac_tipo %in% c("plantacion-suplementaria") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga", "co-ra-te") ~ 2.08,
    rptpro_literal == "B" & rptac_tipo %in% c("plantacion-suplementaria") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %ni% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga", "esclerofilo", "cipres-cordillera") ~ 2.73,
    rptpro_literal == "B" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 4.98,
    rptpro_literal == "B" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga", "co-ra-te") ~ 6.86,
    rptpro_literal == "B" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad >= 330 & rptro_tipo_forestal %ni% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga", "esclerofilo", "cipres-cordillera") ~ 9.02,
    rptpro_literal == "B" & rptac_tipo %in% c("zanja") & (rptac_densidad < 330 | is.na(rptac_densidad)) ~ 6.78,
    rptpro_literal == "B" & rptac_tipo %in% c("zanja") & rptac_densidad >= 330 ~ 22.38,
    rptpro_literal == "B" & rptac_tipo %in% c("proteccion") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 10.67,
    rptpro_literal == "B" & rptac_tipo %in% c("proteccion") & rptac_densidad >= 330 & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga", "co-ra-te") ~ 13.07,
    rptpro_literal == "B" & rptac_tipo %in% c("proteccion") & rptac_densidad >= 330 & rptro_tipo_forestal %ni% c("co-ra-te", "ro-ra-co", "roble-hualo", "lenga", "esclerofilo", "cipres-cordillera") ~ 16.27,
    rptpro_literal == "C" & rptac_tipo %in% c("siembra-directa", "regeneracion") & rptro_tipo_forestal %in% c("esclerofilo") ~ 4,
    rptpro_literal == "C" & rptac_tipo %in% c("siembra-directa", "regeneracion") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 8.61,
    rptpro_literal == "C" & rptac_tipo %in% c("siembra-directa", "regeneracion") & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo") ~ 6.85,
    rptpro_literal == "C" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %in% c("esclerofilo") ~ 32.3,
    rptpro_literal == "C" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %in% c("roble-hualo", "cipres-cordillera") ~ 38.5,
    rptpro_literal == "C" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %in% c("co-ra-te", "ro-ra-co", "lenga") ~ 16.1,
    rptpro_literal == "C" & rptac_tipo %in% c("enriquecimiento") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 21.9,
    rptpro_literal == "C" & rptac_tipo %in% c("limpia") & rptro_tipo_forestal %in% c("esclerofilo") ~ 1.6,
    rptpro_literal == "C" & rptac_tipo %in% c("limpia") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 4.41,
    rptpro_literal == "C" & rptac_tipo %in% c("limpia") & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo") ~ 3.09,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-regeneracion") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 1.13,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-regeneracion") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 1.52,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-regeneracion") & rptro_tipo_forestal %in% c("co-ra-te") ~ 1.37,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-regeneracion") & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo", "cipres-cordillera", "co-ra-te") ~ 1.28,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("esclerofilo") ~ 1.5,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 2.97,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & (rptac_densidad < 330 | is.na(rptac_densidad)) & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo") ~ 2.09,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad == 330 & rptro_tipo_forestal %in% c("esclerofilo") ~ 4.95,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad == 330 & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 6.43,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad == 330 & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo") ~ 9.81,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad == 660 & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 19.62,
    rptpro_literal == "C" & rptac_tipo %in% c("plantacion-suplementaria") & rptac_densidad == 660 & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 13.82,
    rptpro_literal == "C" & rptac_tipo %in% c("zanja") & (rptac_densidad < 330 | is.na(rptac_densidad)) ~ 6.78, 
    rptpro_literal == "C" & rptac_tipo %in% c("zanja") & rptac_densidad == 330 ~ 22.38, 
    rptpro_literal == "C" & rptac_tipo %in% c("zanja") & rptac_densidad > 330 ~ 44.76, 
    rptpro_literal == "C" & rptac_tipo %in% c("proteccion") & rptro_tipo_forestal %in% c("esclerofilo") ~ 10.66,
    rptpro_literal == "C" & rptac_tipo %in% c("proteccion") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 17.22,
    rptpro_literal == "C" & rptac_tipo %in% c("proteccion") & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo") ~ 13.7,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-liberacion", "corta-mejoramiento") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 1.08,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-liberacion", "corta-mejoramiento") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 1.46,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-liberacion", "corta-mejoramiento") & rptro_tipo_forestal %in% c("co-ra-te") ~ 1.31,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-liberacion", "corta-mejoramiento") & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo", "cipres-cordillera", "co-ra-te") ~ 1.11,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 1.11,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 1.42,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %in% c("co-ra-te") ~ 1.28,
    rptpro_literal == "C" & rptac_tipo %in% c("corta-sanitaria") & rptro_tipo_forestal %ni% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "esclerofilo", "cipres-cordillera", "co-ra-te") ~ 1.22,
    rptpro_literal == "C" & rptac_tipo %in% c("anillado") & rptro_tipo_forestal %in% c("co-ra-te", "siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ .28,
    rptpro_literal == "C" & rptac_tipo %in% c("anillado") & rptro_tipo_forestal %ni% c("co-ra-te", "siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ .24,
    rptpro_literal == "C" &
      str_detect(rptac_tipo, "clareo") &
      (rptac_estado_desarrollo == "monte_bravo_bajo" |
         rptro_categoria_conservacion == "monte_bravo_bajo") &
      rptro_tipo_forestal %in% c("roble-hualo", "cipres-cordillera", "ro-ra-co", "lenga") ~ 9.5,
    rptpro_literal == "C" &
      str_detect(rptac_tipo, "clareo") &
      (rptac_estado_desarrollo == "monte_bravo_bajo" |
         rptro_categoria_conservacion == "monte_bravo_bajo") &
      rptro_tipo_forestal %ni% c("roble-hualo", "cipres-cordillera", "ro-ra-co", "lenga") ~ 14.29,
    rptpro_literal == "C" & str_detect(rptac_tipo, "clareo") & (rptac_estado_desarrollo == "monte_bravo_alto"  | rptro_categoria_conservacion == "monte_bravo_alto") & rptro_tipo_forestal %in% c("roble-hualo", "cipres-cordillera", "ro-ra-co", "lenga") ~ 5.7,
    rptpro_literal == "C" & str_detect(rptac_tipo, "clareo") & (rptac_estado_desarrollo == "monte_bravo_alto" | rptro_categoria_conservacion == "monte_bravo_alto") & rptro_tipo_forestal %ni% c("roble-hualo", "cipres-cordillera", "ro-ra-co", "lenga") ~ 8.57,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo"))  & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 7.33,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo")) & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 10,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo"))  & rptro_tipo_forestal %in% c("co-ra-te") ~ 9.5,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_bajo" | rptro_categoria_conservacion == "latizal_bajo" | rptac_tipo %in% c("raleo-latizal-bajo", "raleo-no-maderero-latizal-bajo")) & rptro_tipo_forestal %ni% c("esclerofilo", "cipres-cordillera", "siempreverde", "cipres-guaitecas", "coihue-magallanes", "co-ra-te") ~ 7.83,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto"))  & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 5,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_alto"| rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto"))  & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 6.5,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto"))  & rptro_tipo_forestal %in% c("co-ra-te") ~ 6,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("raleo-latizal-alto", "raleo-no-maderero-latizal-alto")) & rptro_tipo_forestal %ni% c("esclerofilo", "cipres-cordillera", "siempreverde", "cipres-guaitecas", "coihue-magallanes", "co-ra-te") ~ 5.5,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "fustal_joven" | rptro_categoria_conservacion == "fustal_joven" | rptac_tipo %in% c("raleo-fustal-joven"))  & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 4.03,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "fustal_joven"| rptro_categoria_conservacion == "fustal_joven" | rptac_tipo %in% c("raleo-fustal-joven"))  & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes") ~ 5.27,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "fustal_joven" | rptro_categoria_conservacion == "fustal_joven" | rptac_tipo %in% c("raleo-fustal-joven"))  & rptro_tipo_forestal %in% c("co-ra-te") ~ 4.77,
    rptpro_literal == "C" & str_detect(rptac_tipo, "raleo") & (rptac_estado_desarrollo == "fustal_joven"| rptro_categoria_conservacion == "fustal_joven" | rptac_tipo %in% c("raleo-fustal-joven"))  & rptro_tipo_forestal %ni% c("esclerofilo", "cipres-cordillera", "siempreverde", "cipres-guaitecas", "coihue-magallanes", "co-ra-te") ~ 4.53,
    rptpro_literal == "C" &
      str_detect(rptac_tipo, "poda") &
      (rptac_estado_desarrollo == "latizal_bajo" |
         rptro_categoria_conservacion == "latizal_bajo" |
         rptac_tipo %in% c("poda-latizal-bajo")) &
      rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 2,
    rptpro_literal == "C" &
      str_detect(rptac_tipo, "poda") &
      (rptac_estado_desarrollo == "latizal_bajo" |
         rptro_categoria_conservacion == "latizal_bajo" |
         rptac_tipo %in% c("poda-latizal-bajo")) &
      rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga") ~ 3.33,
    rptpro_literal == "C" &
      str_detect(rptac_tipo, "poda") &
      (rptac_estado_desarrollo == "latizal_bajo" |
         rptro_categoria_conservacion == "latizal_bajo" |
         rptac_tipo %in% c("poda-latizal-bajo")) &
      rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "lenga", "esclerofilo", "cipres-cordillera") ~ 4,
    rptpro_literal == "C" & str_detect(rptac_tipo, "poda") & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("poda-latizal-alto")) & rptro_tipo_forestal %in% c("esclerofilo", "cipres-cordillera") ~ 2.67,
    rptpro_literal == "C" & str_detect(rptac_tipo, "poda") & (rptac_estado_desarrollo == "latizal_alto" | rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("poda-latizal-alto"))  & rptro_tipo_forestal %in% c("roble-hualo", "ro-ra-co", "lenga") ~ 4,
    rptpro_literal == "C" & str_detect(rptac_tipo, "poda") & (rptac_estado_desarrollo == "latizal_alto"| rptro_categoria_conservacion == "latizal_alto" | rptac_tipo %in% c("poda-latizal-alto"))  & rptro_tipo_forestal %ni% c("roble-hualo", "ro-ra-co", "lenga", "esclerofilo", "cipres-cordillera") ~ 5.6,
    rptpro_literal == "C" & str_detect(rptac_tipo, "corta") & rptac_tipo %ni% c("corta-liberacion", "corta-mejoramiento", "corta-sanitaria", "corta-regeneracion") & rptro_tipo_forestal %in% c("esclerofilo") ~ 9.17,
    rptpro_literal == "C" & str_detect(rptac_tipo, "corta") & rptac_tipo %ni% c("corta-liberacion", "corta-mejoramiento", "corta-sanitaria", "corta-regeneracion")  & rptro_tipo_forestal %in% c("cipres-cordillera") ~ 7.64,
    rptpro_literal == "C" & str_detect(rptac_tipo, "corta") & rptac_tipo %ni% c("corta-liberacion", "corta-mejoramiento", "corta-sanitaria", "corta-regeneracion")  & rptro_tipo_forestal %in% c("siempreverde", "cipres-guaitecas", "coihue-magallanes", "co-ra-te") ~ 11.38,
    rptpro_literal == "C" & str_detect(rptac_tipo, "corta") & rptac_tipo %ni% c("corta-liberacion", "corta-mejoramiento", "corta-sanitaria", "corta-regeneracion") & rptro_tipo_forestal %ni% c("esclerofilo", "cipres-cordillera", "siempreverde", "cipres-guaitecas", "coihue-magallanes", "co-ra-te") ~ 8.5
  ),
  MO_val = ifelse(
    is.na(rendimiento * rptro_superficie),
    0,
    rendimiento * rptro_superficie
  ),
  BQ = score_binary_100(rptro_bosque_quemado),
  PM = score_binary_100(rptpro_tiene_plan_saff)
  )


score_VBSU <- actividad_rendimiento %>%
  group_by(rptpro_id) %>%
  summarise(
    BQ = safe_max(BQ, default = 0),
    PM = safe_max(PM, default = 0),
    MO_val = sum(MO_val, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Smallholder labor thresholds.
    MO_small = case_when(
      MO_val >= 1000 ~ 100,
      MO_val >= 750 ~ 80,
      MO_val >= 500 ~ 60,
      MO_val >= 250 ~ 40,
      TRUE ~ 20
    ),
    # Other Interested labor thresholds.
    MO_other = case_when(
      MO_val >= 3000 ~ 100,
      MO_val >= 2100 ~ 80,
      MO_val >= 1500 ~ 60,
      MO_val >= 750 ~ 40,
      TRUE ~ 20
    ),
    VBSU_small = 0.30 * PM + 0.30 * MO_small + 0.40 * BQ,
    VBSU_other = 0.50 * PM + 0.20 * MO_other + 0.30 * BQ
  )

project_amount_df <- admin_df %>%
  distinct(rptpro_id, .keep_all = TRUE) %>%
  select(
    rptpro_id,
    rptpro_tipo_concurso,
    rptpro_monto_total,
    rptpro_aporte,
    rptpro_bono_segun_saff
  ) %>%
  left_join(
    project_structure_df %>%
      select(rptpro_id, n_predios, is_collective),
    by = "rptpro_id"
  ) %>%
  mutate(
    smallholder = as.integer(rptpro_tipo_concurso != "Otros Interesados"),
    bonus_amount_for_score = case_when(
      smallholder == 1 & is_collective & n_predios > 0 ~
        rptpro_monto_total / n_predios,
      TRUE ~ rptpro_monto_total
    )
  )

VMBS_score_contest <- project_amount_df %>%
  mutate(
    VMBS_contest = case_when(
      smallholder == 1 & bonus_amount_for_score <= 15 ~ 100,
      smallholder == 1 & bonus_amount_for_score <= 30 ~ 80,
      smallholder == 1 & bonus_amount_for_score <= 50 ~ 60,
      smallholder == 1 & bonus_amount_for_score <= 90 ~ 40,
      smallholder == 1 & bonus_amount_for_score > 90 ~ 20,
      
      smallholder == 0 & bonus_amount_for_score <= 30 ~ 100,
      smallholder == 0 & bonus_amount_for_score <= 60 ~ 80,
      smallholder == 0 & bonus_amount_for_score <= 110 ~ 60,
      smallholder == 0 & bonus_amount_for_score <= 200 ~ 40,
      smallholder == 0 & bonus_amount_for_score > 200 ~ 20,
      TRUE ~ NA_real_
    )
  ) %>%
  select(rptpro_id, VMBS_contest)

VMBS_score_together <- project_amount_df %>%
  mutate(
    VMBS_together = case_when(
      rptpro_monto_total <= 30 ~ 100,
      rptpro_monto_total <= 60 ~ 80,
      rptpro_monto_total <= 110 ~ 60,
      rptpro_monto_total <= 200 ~ 40,
      rptpro_monto_total > 200 ~ 20,
      TRUE ~ NA_real_
    )
  ) %>%
  select(rptpro_id, VMBS_together)

VP_common_components <- project_amount_df %>%
  transmute(
    rptpro_id,
    # Applicant financing is the applicant contribution divided by total
    # eligible financing
    financing_share = case_when(
      is.na(rptpro_aporte) | is.na(rptpro_monto_total) ~ NA_real_,
      rptpro_aporte + rptpro_monto_total <= 0 ~ NA_real_,
      TRUE ~ rptpro_aporte / (rptpro_aporte + rptpro_monto_total)
    ),
    VFCI = case_when(
      financing_share >= 0.50 ~ 100,
      financing_share >= 0.30 ~ 75,
      financing_share >= 0.20 ~ 50,
      financing_share >= 0.10 ~ 25,
      financing_share < 0.10 ~ 15,
      TRUE ~ NA_real_
    ),
    VASOB = score_binary_100(rptpro_bono_segun_saff)
  )

VP_score_contest <- project_amount_df %>%
  select(rptpro_id, smallholder) %>%
  left_join(VMBS_score_contest, by = "rptpro_id") %>%
  left_join(VP_common_components, by = "rptpro_id") %>%
  left_join(score_VBSU, by = "rptpro_id") %>%
  mutate(
    VBSU_contest = if_else(smallholder == 1, VBSU_small, VBSU_other),
    MO_contest = if_else(smallholder == 1, MO_small, MO_other),
    VP_contest = case_when(
      smallholder == 1 ~
        0.45 * VBSU_small +
        0.35 * VASOB +
        0.10 * VMBS_contest +
        0.10 * VFCI,
      smallholder == 0 ~
        0.55 * VBSU_other +
        0.30 * VASOB +
        0.10 * VMBS_contest +
        0.05 * VFCI,
      TRUE ~ NA_real_
    )
  ) %>%
  select(
    rptpro_id,
    PM,
    MO_val,
    MO_contest,
    BQ,
    VBSU_contest,
    VASOB,
    VMBS_contest,
    VFCI,
    financing_share,
    VP_contest
  )

# Combined-contest counterfactual: apply the complete Other Interested project
# rule to all applicants.
VP_score_together <- VMBS_score_together %>%
  left_join(VP_common_components, by = "rptpro_id") %>%
  left_join(score_VBSU, by = "rptpro_id") %>%
  mutate(
    VP_together =
      0.55 * VBSU_other +
      0.30 * VASOB +
      0.10 * VMBS_together +
      0.05 * VFCI
  ) %>%
  select(rptpro_id, VP_together)


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 4. Project-level analysis dataset used by all regressions
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

score_analysis_df <- admin_df %>%
  distinct(rptpro_id, .keep_all = TRUE) %>%
  select(
    rptpro_id,
    rptpre_id,
    rptpre_region,
    rptpre_comuna,
    rptpro_tipo_concurso,
    rptpro_objetivo_manejo,
    cpov_pct_2007,
    dollars_ha,
    pct_CreditoIndap,
    pct_CreditoBancoANY,
    pct_LineaCredito,
    pct_SeguroAgricola,
    extensionista,
    timber,
    rptpro_puntaje,
    received_bonus,
    rptpre_superficie_predial,
    rptpre_superficie_bonificada,
    rptpro_monto_total
  ) %>%
  left_join(VI_score_contest, by = "rptpro_id") %>%
  left_join(
    VI_score_together %>%
      select(rptpro_id, TP_together, VI_together),
    by = "rptpro_id"
  ) %>%
  left_join(VP_score_contest, by = "rptpro_id") %>%
  left_join(VP_score_together, by = "rptpro_id") %>%
  left_join(VPS_score, by = "rptpro_id") %>%
  left_join(VT_score, by = "rptpro_id") %>%
  mutate(
    smallholder = as.integer(
      rptpro_tipo_concurso != "Otros Interesados"
    ),
    # Smallholder: 0.40 VT + 0.20 VI + 0.35 VP + 0.05 VPS
    # Other:       0.45 VT + 0.20 VI + 0.35 VP
    technical_puntaje = case_when(
      smallholder == 1 ~ 0.40 * VT + 0.35 * VP_contest,
      smallholder == 0 ~ 0.45 * VT + 0.35 * VP_contest,
      TRUE ~ NA_real_
    ),
    
    # Preserve the decomposition used in the regressions: social_puntaje is
    # the complete non-VT portion of the official score.
    social_puntaje = case_when(
      smallholder == 1 ~
        0.20 * VI_contest +
        0.05 * VPS,
      smallholder == 0 ~
        0.20 * VI_contest,
      TRUE ~ NA_real_
    ),
    adjusted_puntaje = rptpro_puntaje - social_puntaje,
    recreated_puntaje_together =
      0.45 * VT +
      0.20 * VI_together +
      0.35 * VP_together
    ,
    technical_puntaje_together = 0.45 * VT,
    intensity = rptpre_superficie_bonificada /
      rptpre_superficie_predial
  )

# Historical-score dataset used only by the poverty regressions. The component
# builders remain harmonized to the 2021 definitions; only the contest-year
# outer weights and the pre-2013 Other Interested employment term vary.
score_analysis_varying_df <- score_analysis_df %>%
  left_join(contest_year_df %>% select(rptpro_id, contest_year), by = "rptpro_id") %>%
  left_join(VPS_score_varying %>% select(-contest_year), by = "rptpro_id") %>%
  attach_annual_weights() %>%
  mutate(
    technical_puntaje_varying = w_vt * VT + w_vp * VP_contest,
    social_puntaje_varying = w_vi * VI_contest + w_vps * VPS_varying,
    recreated_puntaje_varying = technical_puntaje_varying + social_puntaje_varying,
    adjusted_puntaje_varying = rptpro_puntaje - social_puntaje_varying,
    score_complete_varying = !is.na(recreated_puntaje_varying)
  )

safe_correlation <- function(x, y) {
  keep <- is.finite(x) & is.finite(y)
  if (sum(keep) < 3L || stats::sd(x[keep]) == 0 || stats::sd(y[keep]) == 0) return(NA_real_)
  stats::cor(x[keep], y[keep])
}

score_coverage_audit_varying <- score_analysis_varying_df %>%
  group_by(contest_year, rptpro_tipo_concurso, outer_rule_status) %>%
  summarise(n_projects = n(), n_scored = sum(score_complete_varying), n_unscored = sum(!score_complete_varying), n_legacy_vps_fallback = sum(vps_employment_fallback_varying, na.rm = TRUE), .groups = "drop")

if (any(score_coverage_audit_varying$n_scored == 0L)) {
  stop("At least one observed year/contest has no varying reconstructed score. Inspect score_coverage_audit_varying.")
}

score_reconstruction_audit_varying <- score_analysis_varying_df %>%
  filter(score_complete_varying, !is.na(rptpro_puntaje)) %>%
  mutate(reconstruction_error_varying = recreated_puntaje_varying - rptpro_puntaje) %>%
  group_by(contest_year, rptpro_tipo_concurso, outer_rule_status) %>%
  summarise(n = n(), mean_observed_score = mean(rptpro_puntaje), mean_recreated_score = mean(recreated_puntaje_varying), mean_error = mean(reconstruction_error_varying), mae = mean(abs(reconstruction_error_varying)), rmse = sqrt(mean(reconstruction_error_varying^2)), correlation = safe_correlation(recreated_puntaje_varying, rptpro_puntaje), .groups = "drop")

print(score_coverage_audit_varying)
print(score_reconstruction_audit_varying)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 5. Poverty regressions using the reconstructed scores
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

score_pov0 <- feols(
  cpov_pct_2007 ~ social_puntaje_varying 
  ,
  data = score_analysis_varying_df
)
score_pov0

score_pov <- feols(
  cpov_pct_2007 ~
    technical_puntaje_varying + social_puntaje_varying 
  ,
  data = score_analysis_varying_df
)

score_pov2 <- feols(
  cpov_pct_2007 ~
    technical_puntaje_varying + social_puntaje_varying +
    timber +
    rptpro_monto_total + 
    received_bonus
  ,
  data = score_analysis_varying_df
)

score_pov3 <- feols(
  cpov_pct_2007 ~
    technical_puntaje_varying + social_puntaje_varying +
    timber +
    rptpro_monto_total + 
    received_bonus
  ,
  data = score_analysis_varying_df %>% filter(smallholder == 1)
)

score_pov4 <- feols(
  cpov_pct_2007 ~
    technical_puntaje_varying + social_puntaje_varying +
    timber +
    rptpro_monto_total +
    received_bonus
  ,
  data = score_analysis_varying_df %>% filter(smallholder != 1)
)

score_pov5 <- feols(
  cpov_pct_2007 ~
    technical_puntaje_varying +
    social_puntaje_varying*smallholder +
    timber +
    rptpro_monto_total +
    received_bonus
  ,
  data = score_analysis_varying_df
)


poverty_models <- list(
  "(1)" = score_pov,
  "(2)" = score_pov2,
  "(3)" = score_pov3,
  "(4)" = score_pov4
)

poverty_rows <- tribble(
  ~term, ~mod1, ~mod2, ~mod3, ~mod4, 
  "Subsample", "Full sample", "Full sample", "Smallholders", "Other interested parties"
) %>%
  as.data.frame()

poverty_coef_names <- c(
  "social_puntaje_varying" = "Social score",
  "technical_puntaje_varying" = "Project score",
  "timber" = "Timber production objective",
  "rptpro_monto_total" = "Subsidy amount",
  "received_bonus" = "Received bonus",
  "smallholder" = "Smallholder",
  "social_puntaje_varying:smallholder" = "Social score x Smallholder"
)

options("modelsummary_format_numeric_latex" = "plain")

modelsummary(
  poverty_models,
  output = "latex",
  title = "Association between reconstructed score components and comuna poverty.",
  fmt = 5,
  vcov = ~rptpre_id,
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  coef_map = poverty_coef_names,
  coef_omit = "Intercept",
  gof_omit = "DF|Deviance|Adj|Within|Pseudo|BIC|Year|FE|Std|RMSE|AIC",
  add_rows = poverty_rows,
  notes = "Standard errors are clustered at the property level."
) %>%
  kable_styling(latex_options = "hold_position") %>%
  add_header_above(c("Outcome variable" = 1, "Poverty %" = 4))%>%
  save_kable(file.path(results_dir, "poverty-score_assoc.tex"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 6. Follow-through regressions
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

compliance_mod1 <- feols(
  received_bonus ~
    social_puntaje +
    technical_puntaje +
    dollars_ha +
    extensionista + 
    smallholder +
    cpov_pct_2007|
    rptpre_region,
  data = score_analysis_df
)

compliance_mod2 <- feols(
  received_bonus ~
    social_puntaje +
    technical_puntaje +
    dollars_ha +
    extensionista + 
    smallholder +
    pct_CreditoIndap +
    pct_CreditoBancoANY +
    cpov_pct_2007|
    rptpre_region,
  data = score_analysis_df
)

compliance_mod3 <- feols(
  received_bonus ~
    social_puntaje +
    technical_puntaje +
    dollars_ha +
    extensionista + 
    pct_CreditoIndap +
    pct_CreditoBancoANY +
    cpov_pct_2007|
    rptpre_region,
  data = score_analysis_df %>% filter(smallholder == 1)
)

compliance_mod4 <- feols(
  received_bonus ~
    social_puntaje +
    technical_puntaje +
    dollars_ha +
    extensionista + 
    pct_CreditoIndap +
    pct_CreditoBancoANY +
    cpov_pct_2007|
    rptpre_region,
  data = score_analysis_df %>% filter(smallholder == 0)
)

compliance_mod5 <- feglm(
  received_bonus ~
    social_puntaje +
    technical_puntaje +
    dollars_ha +
    extensionista +
    smallholder +
    pct_CreditoIndap +
    pct_CreditoBancoANY +
    cpov_pct_2007 |
    rptpre_region,
  data = score_analysis_df,
  family = binomial("logit")
)

compliance_models <- list(
  "(1)" = compliance_mod1,
  "(2)" = compliance_mod2,
  "(3)" = compliance_mod3,
  "(4)" = compliance_mod4,
  "(5)" = compliance_mod5
)

compliance_rows <- tribble(
  ~term, ~mod1, ~mod2, ~mod3, ~mod4, ~mod5,
  "Subsample", "Full sample", "Full sample", "Smallholders", "Other interested","Full sample", 
  "Model", "LPM", "LPM", "LPM", "LPM", "Logit",
  "Region FE", "Yes", "Yes", "Yes", "Yes", "Yes"
) %>%
  as.data.frame()

compliance_coef_names <- c(
  # "(Intercept) = Intercept",
  "social_puntaje" = "Social score",
  "smallholder:social_puntaje" = "Smallholder x Social score",
  "social_puntaje:smallholder" = "Smallholder x Social score",
  "technical_puntaje" = "Project score",
  "cpov_pct_2007" = "Poverty %",
  "pct_CreditoIndap" = "INDAP credit %",
  "pct_LineaCredito" = "Agribusiness credit %",
  "pct_SeguroAgricola" = "Ag. insurance %",
  "pct_CreditoBancoANY" = "Bank credit %",
  "smallholder" = "Smallholder",
  "extensionista" = "Extensionist",
  "dollars_ha" = "USD per hectare"
)

modelsummary(
  compliance_models,
  output = "latex",
  title = "Determinants of applicant follow-through.",
  fmt = 4,
  vcov = ~rptpre_id,
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  coef_rename = compliance_coef_names,
  coef_omit = "Intercept",
  gof_omit = "AIC|BIC|Log.Lik|Deviance|Pseudo|Year|FE|Std|RMSE|Within|Adj\\.R2 Within|R2 Within",
  add_rows = compliance_rows,
  notes = "Standard errors are clustered at the property level."
) %>%
  kable_styling(latex_options = "hold_position") %>%
  add_header_above(c("Outcome variable" = 1, "Followed through" = 5))%>%
  save_kable(file.path(results_dir, "compliance_determinants.tex"))


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 7. Predict follow-through separately by contest
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# followthrough_model_other <- feglm(
#   received_bonus ~
#     social_puntaje +
#     technical_puntaje +
#     dollars_ha +
#     extensionista +
#     smallholder +
#     pct_CreditoIndap +
#     pct_CreditoBancoANY +
#     cpov_pct_2007 |
#     rptpre_region,
#   data = score_analysis_df %>% filter(smallholder == 1),
#   family = binomial("logit")
# )
# 
# followthrough_model_smallholder <- feglm(
#   received_bonus ~
#     social_puntaje +
#     technical_puntaje +
#     dollars_ha +
#     extensionista +
#     smallholder +
#     pct_CreditoIndap +
#     pct_CreditoBancoANY +
#     cpov_pct_2007 |
#     rptpre_region,
#   data = score_analysis_df %>% filter(smallholder == 1),
#   family = binomial("logit")
# )

followthrough_model_smallholder <- compliance_mod5
followthrough_model_other <- compliance_mod5

# Generate predictions separately for each contest.
pred_followthrough_smallholder <- score_analysis_df %>%
  filter(smallholder == 1) %>%
  mutate(
    pred_followthrough = predict(
      followthrough_model_smallholder,
      newdata = .,
      type = "response"
    )
  ) %>%
  drop_na(pred_followthrough) %>%
  select(rptpro_id, pred_followthrough)

pred_followthrough_other <- score_analysis_df %>%
  filter(smallholder == 0) %>%
  mutate(
    pred_followthrough = predict(
      followthrough_model_other,
      newdata = .,
      type = "response"
    )
  ) %>%
  drop_na(pred_followthrough) %>%
  select(rptpro_id, pred_followthrough)

# Combine contest-specific predictions.
pred_followthrough_df <- bind_rows(
  pred_followthrough_smallholder,
  pred_followthrough_other
) %>%
  mutate(
    pred_followthrough = as.numeric(pred_followthrough),
    pred_followthrough = pmax(pred_followthrough, 0)
  )

# Add predictions back to the dataset.
score_analysis_df <- score_analysis_df %>%
  select(-any_of("pred_followthrough")) %>%
  right_join(
    pred_followthrough_df,
    by = "rptpro_id"
  )

score_analysis_df %>% summarise(
  n_rows = n(),
  n_projects = n_distinct(rptpro_id)
)

# Palette used in the plots below.
palette <- list(
  "white" = "#FAFAFA",
  "light_grey" = "#d9d9d9",
  "dark_grey" = "grey30",
  "dark" = "#0c2230",
  "red" = "#ed195a",
  "blue" = "#1c86ee",
  "green" = "#7CAE7A",
  "dark_green" = "#496F5D",
  "gold" = "#DAA520",
  "brown" = "#613104"
)


counterfactual_base <- score_analysis_df %>%
  mutate(counterfactual_intensity =
           rptpre_superficie_bonificada / rptpre_superficie_predial,
         actual_score = rptpro_puntaje,
         separate_technical_score = adjusted_puntaje,
         combined_score = recreated_puntaje_together,
         combined_technical_score =
           0.45 * VT +
           0.35 * VP_together
  )

n_smallholders <- counterfactual_base %>%
  summarise(
    n = sum(
      smallholder == 1 
    )
  ) %>%
  pull(n)

scores_all <- counterfactual_base %>%
  group_by(rptpro_tipo_concurso) %>%
  mutate(
    # Rank applicants within their actual contest.
    actual_contest_rank = rank(
      desc(actual_score),
      ties.method = "average",
      # na.last = "keep"
    ),
    separate_technical_contest_rank = rank(
      desc(separate_technical_score),
      ties.method = "average",
      # na.last = "keep"
    )
  ) %>%
  ungroup() %>%
  mutate(
    # Stack the contests:
    # all smallholders first, then all Other Interested applicants.
    actual_rank = case_when(
      smallholder == 1 ~ actual_contest_rank,
      smallholder == 0 ~ actual_contest_rank + n_smallholders,
      TRUE ~ NA_real_
    ),
    separate_technical_rank = case_when(
      smallholder == 1 ~ separate_technical_contest_rank,
      smallholder == 0 ~
        separate_technical_contest_rank +
        n_smallholders,
      TRUE ~ NA_real_
    ),
    actual_priority_pctl =
      1 - percent_rank(actual_rank),
    separate_technical_priority_pctl =
      1 - percent_rank(separate_technical_rank),
    combined_rank = rank(
      desc(combined_score),
      ties.method =# "first",
        "max",
      na.last = "keep"
    ),
    combined_priority_pctl =
      1 - percent_rank(combined_rank),
    combined_technical_rank = rank(
      desc(combined_technical_score),
      ties.method =# "first",
        "max",
      # na.last = "keep"
    ),
    combined_technical_priority_pctl =
      1 - percent_rank(combined_technical_rank)
  )


scores_all %>%
  group_by(smallholder) %>%
  summarise(
    min_actual_rank = min(actual_rank, na.rm = TRUE),
    median_actual_rank = median(actual_rank, na.rm = TRUE),
    max_actual_rank = max(actual_rank, na.rm = TRUE),
    .groups = "drop"
  )

scores_all %>%
  arrange(actual_rank) %>%
  select(rptpro_id, smallholder, actual_score, actual_rank) %>%
  print(n = 25)








scores_all %>%
  select(smallholder, actual_priority_pctl, combined_priority_pctl) %>%
  pivot_longer(cols = c("actual_priority_pctl", "combined_priority_pctl"), names_to = "rank_type", values_to = "rank_pctl") %>%
  ggplot(aes(y = smallholder, x = rank_pctl, color = rank_type
  )) +
  geom_smooth()+
  theme_classic()+
  theme(legend.position = "top")+
  guides(color=guide_legend(title="Scoring method",
                            title.position="top", title.hjust = 0.5,
                            override.aes=list(fill=NA)
  )
  )+
  scale_y_continuous(labels = scales::percent,
                     #  breaks = c(0, .1, .30, .5, .70),
                     # limits = c(0, 1),
                     name = "Proportion smallholders")+
  xlab("Application rank percentile (higher = better)")+
  scale_color_manual(values = c(palette$dark, palette$red)
                     , breaks = c("actual_priority_pctl", "combined_priority_pctl"),
                     labels = c("Actual", "Combined contests")
  )
ggsave(paste0(here("analysis_main", "figs"), "/priority_score_smallholder.png"), width = 6, height = 7)
ggsave(paste0(here("analysis_main", "figs_pdf"), "/priority_score_smallholder.pdf"), width = 6, height = 7)

# scores_all %>%
#   select(smallholder, cpov_pct_2007, actual_priority_pctl, combined_priority_pctl, combined_technical_priority_pctl, separate_technical_priority_pctl) %>%
#   pivot_longer(cols = c("actual_priority_pctl", "combined_priority_pctl", "combined_technical_priority_pctl", "separate_technical_priority_pctl"), names_to = "rank_type", values_to = "rank_pctl") %>%
#   ggplot(aes(y = cpov_pct_2007, x = rank_pctl, color = rank_type
#                              )) +
#   geom_smooth(method = lm, alpha = .25)+
#   theme_classic()+
#   theme(legend.position = "top")+
#   guides(color=guide_legend(title="Scoring method",
#                             title.position="top", title.hjust = 0.5, 
#                             override.aes=list(fill=NA)
#   )
#   )+
#   scale_y_continuous(labels = scales::percent,
#                      name = "Application rank percentile (higher = better)")+
#   xlab("Comuna poverty (%)")+
#   scale_color_manual(values = c(palette$dark, palette$blue, palette$gold, palette$red)
#                      , breaks = c("actual_priority_pctl", "separate_technical_priority_pctl", "combined_priority_pctl", "combined_technical_priority_pctl"),
#                      labels = c("Actual", "Removed social components", "Combined contests", "Combined contests &\nremoved social components")
#   )
# 
# ggsave(paste0(here("analysis_main", "figs"), "/priority_score_cpov.png"), width = 6, height = 7)
# ggsave(paste0(here("analysis_main", "figs_pdf"), "/priority_score_cpov.pdf"), width = 6, height = 7)


#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 9. Predict conditional and expected realized treatment effects
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# treat:post:intensity                                      -0.020631
# treat:post:intensity:control_contestPequeños Propietarios  0.015007
# treat:post:intensity:cpov_pct_2007                         0.106957
# treat:post:intensity:dollars_ha                            0.000048
# treat:post:intensity:pct_CreditoBancoANY                  -0.236005
# treat:post:intensity:pct_CreditoIndap                      0.073716
# These coefficients come from the treatment-effect heterogeneity model
beta <- -0.020631
beta_small <- 0.015007
beta_cpov <- 0.106957
beta_dollars_ha <- 0.000048
beta_CreditoBanco <- -0.236005
beta_CreditoIndap <- 0.073716

scores_all <- scores_all %>%
  filter(is.finite(dollars_ha))

scores_effects <- scores_all %>%
  mutate(
    conditional_treatment_effect = (
      beta +
        beta_cpov * cpov_pct_2007 +
        beta_small * smallholder +
        beta_dollars_ha * dollars_ha +
        beta_CreditoBanco * pct_CreditoBancoANY +
        beta_CreditoIndap * pct_CreditoIndap 
    ) * counterfactual_intensity,
    # incorporate the predicted probability of follow-through
    expected_treatment_effect =
      conditional_treatment_effect *
      pred_followthrough,
    conditional_additional_forest_ha =
      conditional_treatment_effect *
      rptpre_superficie_predial,
    expected_additional_forest_ha =
      expected_treatment_effect *
      rptpre_superficie_predial
  ) 

rank_labels <- c(
  "actual_priority_pctl" =
    "Actual",
  "separate_technical_priority_pctl" =
    "Project score only\n(separate contests)",
  "combined_priority_pctl" =
    "Combined contest",
  "combined_technical_priority_pctl" =
    "Project score only &\ncombined contest"
)

rank_colors <- c(
  "actual_priority_pctl" = palette$dark,
  "separate_technical_priority_pctl" = palette$blue,
  "combined_priority_pctl" = palette$gold,
  "combined_technical_priority_pctl" = palette$red
)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## 10. Baseline counterfactual plots
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

scores_counterfactual <- scores_effects %>%
  select(
    rptpro_id,
    rptpro_tipo_concurso,
    smallholder,
    conditional_treatment_effect,
    conditional_additional_forest_ha,
    expected_treatment_effect,
    expected_additional_forest_ha,
    rptpro_monto_total,
    all_of(names(rank_labels))
  ) %>%
  pivot_longer(
    cols = all_of(names(rank_labels)),
    names_to = "rank_type",
    values_to = "priority_pctl"
  ) %>%
  mutate(
    rank_type = factor(
      rank_type,
      levels = names(rank_labels)
    )
  )

counterfactual_impact_plot <- ggplot(
  scores_counterfactual,
  aes(
    x = priority_pctl,
    y = conditional_treatment_effect,
    color = rank_type
  )
) +
  geom_smooth(
    linewidth = 1.5,
    se = TRUE
  ) +
  theme_classic(16) +
  theme(
    legend.position = "top"
  ) +
  guides(
    color = guide_legend(
      title = "Scoring method",
      title.position = "top",
      title.hjust = 0.5,
      override.aes = list(fill = NA)
    )
  ) +
  scale_x_continuous(
    labels = scales::percent,
    limits = c(0, 1),
    name = "Applicant priority percentile (higher = better)"
  ) +
  ylab(
    "Predicted treatment effect (forest share)"
  ) +
  scale_color_manual(
    values = rank_colors,
    breaks = names(rank_labels),
    labels = unname(rank_labels)
  )
counterfactual_impact_plot

ggsave(paste0(here("analysis_main", "figs"), "/counterfactual_impact_plot.png"), width = 7.5, height = 7.5)
ggsave(paste0(here("analysis_main", "figs_pdf"), "/counterfactual_impact_plot.pdf"), width = 7.5, height = 6.5)

ggsave(paste0(here("analysis_main", "figs"), "/counterfactual_impact_plot.svg"), width = 12, height = 7.5)



# Same but now eighting impact by predicted follow-through
counterfactual_impact_plot_expected <- ggplot(
  scores_counterfactual,
  aes(
    x = priority_pctl,
    y = expected_treatment_effect,
    color = rank_type
  )
) +
  geom_smooth(
    linewidth = 1.4,
    se = TRUE
  ) +
  theme_classic(16) +
  theme(
    legend.position = "top"
  ) +
  guides(
    color = guide_legend(
      title = "Scoring method",
      title.position = "top",
      title.hjust = 0.5,
      override.aes = list(fill = NA)
    )
  ) +
  xlab("Applicant priority rank (higher = better)"
  ) +
  ylab(
    "Expected realized treatment effect\n(forest share)"
  ) +
  scale_color_manual(
    values = rank_colors,
    breaks = names(rank_labels),
    labels = unname(rank_labels)
  )
counterfactual_impact_plot_expected

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
## Funding counterfactuals plotted
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# First plot has on the x-axis, the allocated funding
# So shows the expected impacts as a function of funding allocated
funding_counterfactual_expected <- scores_counterfactual %>%
  filter(
    !is.na(expected_additional_forest_ha)
  ) %>%
  group_by(rank_type) %>%
  arrange(desc(priority_pctl), .by_group = TRUE) %>%
  mutate(
    percent_funded = cumsum(rptpro_monto_total) / sum(rptpro_monto_total),
    cumulative_expected_impact = cumsum(expected_additional_forest_ha)
  ) %>%
  ungroup()

counterfactual_funding_plot_expected <- ggplot(
  funding_counterfactual_expected,
  aes(
    x = percent_funded,
    y = cumulative_expected_impact,
    color = rank_type
  )
) +
  geom_line(linewidth = 1) +
  theme_classic(14) +
  theme(legend.position = "top") +
  guides(
    color = guide_legend(
      title = "Scoring method",
      title.position = "top",
      title.hjust = 0.5
    )
  ) +
  scale_x_continuous(
    labels = scales::percent,
    limits = c(0, 1),
    name = "Share of total requested funding allocated"
  ) +
  ylab("Cumulative expected additional forest (ha)") +
  scale_color_manual(
    values = rank_colors,
    breaks = names(rank_labels),
    labels = unname(rank_labels),
    drop = FALSE
  )
counterfactual_funding_plot_expected

ggsave(paste0(here("analysis_main", "figs"), "/counterfactual_funding_plot.png"), width = 7.5, height = 7.5)
ggsave(paste0(here("analysis_main", "figs"), "/counterfactual_funding_plot.svg"), width = 12, height = 7.5)
ggsave(paste0(here("analysis_main", "figs_pdf"), "/counterfactual_funding_plot.pdf"), width = 7.5, height = 6.5)
