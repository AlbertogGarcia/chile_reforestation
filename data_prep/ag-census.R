library(readxl)
library(tidyverse)
library(ggplot2)
library(rio)
library(stringi)
library(purrr)

#my_data_dir <- here::here("remote")
data_dir <- here::here(my_data_dir, "external_data", "censo2007")
output_dir <- here::here(my_data_dir, "data", "native_forest_law", "cleaned_output")

select <- dplyr::select

# fcn to remove accents
accents <- function(x){
  x <- stri_trans_general(x, id = "Latin-ASCII")
}
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#### Read in and combine Native Forest Law admin data
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
rpc_2007 <- read_excel(paste0(data_dir, "/rpc_2007.xlsx"))
# list relevant xlsx files (two-digit prefix - name)
files_otras <- list.files(paste0(data_dir, "/OTRAS_CONSULTAS"), pattern = "\\.xlsx$", full.names = TRUE)
files_dir <- list.files(paste0(data_dir, "/DIRECTORIO"), pattern = "\\.xlsx$", full.names = TRUE)

read_one <- function(f) {
  tibble(
    read_excel(f)
  ) %>%
    mutate(
      file_name = basename(f),
      region   = as.numeric(str_extract(file_name, "^\\d{2}"))
    )
}

OTRAS_CONSULTAS <- map_dfr(files_otras, read_one) %>%
  select(dir_FOLIO, SIRSD:AsistenciaI, SeguroAgricola, region) %>%
  mutate(CreditoBancoANY = ifelse(CreditoBancoE == TRUE 
                                  | CreditoOtroB == TRUE, 
                                  TRUE, FALSE),
         CreditoANY = ifelse(CreditoBancoE == TRUE 
                             | CreditoOtroB == TRUE 
                             | CreditoIndap == TRUE 
                             | LineaCredito == TRUE, 
                             TRUE, FALSE))

DIRECTORIO <- map_dfr(files_dir, read_one) %>%
  select(dir_FOLIO, dir_folio_dv, region, dir_comuna, dir_region, dir_provincia
         #, com_2005, reg_2005, pro_2005
         )
table(OTRAS_CONSULTAS$region)
table(DIRECTORIO$region)

censo2007_credito <- DIRECTORIO %>%
  full_join(OTRAS_CONSULTAS, by = c("region", "dir_FOLIO")) %>%
  group_by(dir_comuna, dir_provincia, dir_region, region) %>%
  summarise(
    across(
      where(is.logical),
      ~ mean(.x, na.rm = TRUE)*100,
      .names = "pct_{.col}"
    )
  ) %>%
  ungroup %>%
  left_join(rpc_2007, by = c("dir_region" = "region", 
                             "dir_comuna" = "comuna",
                             "dir_provincia" = "provincia"
                             ))%>%
  mutate(comuna = tolower(accents(glosa))) %>%
  select(dir_region, dir_comuna, dir_provincia, region, comuna, everything()) 

saveRDS(censo2007_credito, paste0(output_dir, "/censo2007_credito.rds"))
