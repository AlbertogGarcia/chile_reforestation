library(readxl)
library(tidyverse)
library(ggplot2)
library(rio)
library(stringi)

#my_data_dir <- here::here("remote")
output_dir <- here::here(my_data_dir, "data", "native_forest_law", "cleaned_output")

select <- dplyr::select
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
#### Read in and combine Native Forest Law admin data
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# fcn to remove accents
accents <- function(x){
  x <- stri_trans_general(x, id = "Latin-ASCII")
}

# xls files downloaded from CONAF
#projects
noasignadas_2024 <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/concurso_2024/noasignadas_2024.xlsx"))%>%
  rename(ID = 1) %>% select(ID) %>% mutate(assigned = 0)
other_2024 <- read_xlsx(paste0(my_data_dir, "/external_data/concurso_conaf/concurso_2024/otherinterested_2024.xlsx")) %>%
  rename(ID = 1, monto_asignado = `Monto preliminar asignado (UTM)`) %>% 
  full_join(noasignadas_2024, by = "ID") %>%
  mutate(assigned = replace_na(assigned, 1),
         `Contest type` = "Other interested") %>%
  select(ID, monto_asignado, assigned, Puntaje, `Contest type`)
concurso_2024 <- read.csv(paste0(my_data_dir, "/external_data/concurso_conaf/concurso_2024/smallholders_2024.csv")) %>%
  rename(ID = 1, monto_asignado = `Monto.preliminar.asignado..UTM.`) %>% 
  mutate(assigned = 1,
         `Contest type` = "Smallholder") %>%
  select(ID, monto_asignado, assigned, Puntaje, `Contest type`) %>%
  bind_rows(other_2024)%>%
  mutate(funds = as.numeric(str_replace(monto_asignado, ",", ".")))

funding_2024 <- concurso_2024 %>%
  group_by(assigned)%>%
  summarise(funds = sum(funds, na.rm = T)) %>%
  ungroup %>%
  mutate(proportion_of_total_funding = funds/sum(funds))
