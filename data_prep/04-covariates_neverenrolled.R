library(terra)
library(parallel)
library(tidyverse)
library(here)
library(sf)
library(sjmisc)
library(rlist)
library(data.table)
library(tictoc)
library(exactextractr)
library(raster)
library(units)
library(nngeo)

if (packageVersion("exactextractr") < "0.9.1") {
  stop("Please update exactextractr: install.packages('exactextractr')")
}

#my_data_dir <- here::here("remote")
rm(list = setdiff(ls(), "my_data_dir"))

clean_data_dir <- file.path(my_data_dir, "data", "native_forest_law", "cleaned_output")
output_dir <- clean_data_dir

select <- dplyr::select

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### read in shapefile of property boundaries
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
ciren_path <- file.path(my_data_dir, "external_data", "ciren_simef", "PROPIEDADES_RURALES")
file_list <- list.files(ciren_path, pattern = "\\.shp$", full.names = TRUE)

# roi <- c("ARAUCANÍA", "MAULE", "LOS_RÍOS", "LOS_LAGOS", "O_HIGGINS", "BIOBÍO")
# 
# roi <- c(
#   "ARAUCANÍA",
#   "BIOBÍO",
#   "LOS_RÍOS",
#   "METROPOLITANA",
#   "MAULE", "LOS_LAGOS", "O_HIGGINS"
# )

# file_list_roi <- file_list[vapply(file_list, function(x) {
#   any(str_detect(
#     stringi::stri_trans_general(x, "Latin-ASCII"),
#     stringi::stri_trans_general(roi, "Latin-ASCII")
#   ))
# }, logical(1))]

file_list_roi <- file_list

stopifnot(length(file_list_roi) > 0)

my_read <- function(x){
  temp <- st_read(x, quiet = TRUE) %>% 
    st_make_valid()%>%
    mutate(ciren_region = substr(x, nchar(ciren_path)+2 , nchar(x) - 15),
           polyarea = st_area(.))
  
  return <- temp[!lengths(st_intersects(temp, enrolled_sf)), ]
  return(return)
}

enrolled_sf <- rbind(st_read(file.path(clean_data_dir, "enrolled_match_rol.shp"), quiet = TRUE),
                     st_read(file.path(clean_data_dir, "enrolled_match_spatial.shp"), quiet = TRUE) %>% select(- ROL_poly)
                     )

sf_list <- lapply(file_list_roi, my_read)

needed_cols <- c("objectid", "comudere", "regidere", "ciren_region", "desccomu", "polyarea")

sf_neverenrolled <- purrr::map_dfr(
  sf_list,
  ~ dplyr::select(.x, all_of(needed_cols))
) %>%
  sf::st_as_sf() %>%
  mutate(ID = row_number())

id_cols_ciren <- c("objectid", "comudere", "regidere", "ciren_region")


rm(sf_list)

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### Graesser et al., 2022 land uses
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
tif_file_list <- sort(list.files(paste0(my_data_dir, "/data/graesser_lc/AnnualMosaics"), 
                            pattern = "\\.tif$", 
                            full.names = TRUE))

annual_mosaic_list <- lapply(tif_file_list, terra::rast) #read in mosaic tifs as list of terra spatrast files

class_number <- c(1, 111, 124, 131, 138, 144, 152, 176, 195)
class_name <- c("Crop", "Water", "Development", "Bare", "Plantations", "Trees", "Shrubs", "Grassland", "Wetland") 

class_coverage <- function(r, sf.obj) {
  stats <- exactextractr::exact_extract(r, sf.obj, c("count", "frac"),
                                      force_df = TRUE, progress = TRUE)
  frac_cols <- grep("^frac_", names(stats), value = TRUE)
  if (!"count" %in% names(stats)) stop("Raster coverage count is missing")
  stats[frac_cols] <- lapply(stats[frac_cols], function(x) x * stats$count)
  stats[is.na(stats$count) | stats$count == 0, frac_cols] <- NA_real_
  stats
}

graesser_extract_fcn <- function(this_mosaic, sf.obj) {
  year <- substr(names(this_mosaic)[1], nchar(names(this_mosaic)[1]) - 3,
                 nchar(names(this_mosaic)[1]))
  if (!grepl("^[0-9]{4}$", year)) stop("Could not identify raster year")

  temp <- class_coverage(this_mosaic, sf.obj)
  frac_cols <- grep("^frac_", names(temp), value = TRUE)
  codes <- sub("^frac_", "", frac_cols)
  labels <- class_name[match(codes, as.character(class_number))]
  labels[is.na(labels)] <- codes[is.na(labels)]
  names(temp)[match(frac_cols, names(temp))] <- paste0(labels, "_", year)
  if (anyDuplicated(names(temp))) stop("Duplicate Graesser class names")

  if (year == "1999") temp$pixels_count <- temp$count
  temp$count <- NULL
  temp$ID <- sf.obj$ID
  temp
}


graesser_extract_helper <- function(sf.obj, annual_mosaic_list, id_cols) {
  
  sf_graesser <- st_transform(sf.obj, terra::crs(annual_mosaic_list[[1]]))
  
  results <- purrr::map(
    annual_mosaic_list,
    ~ graesser_extract_fcn(.x, sf_graesser),
    .progress = TRUE
  )
  
  results %>%
    purrr::reduce(dplyr::full_join, by = "ID") %>%
    inner_join(
      sf.obj %>%
        st_drop_geometry() %>%
        dplyr::select(ID, polyarea, all_of(id_cols)),
      by = "ID"
    )
}

options(dplyr.summarise.inform = FALSE)

extracted_graesser <- graesser_extract_helper(sf_neverenrolled, annual_mosaic_list, id_cols = id_cols_ciren)%>%
  dplyr::select(ID, pixels_count, polyarea, all_of(id_cols_ciren), everything())

library(rio)
export(extracted_graesser, paste0(output_dir, "/extracted_graesser_neverenrolled2.rds"))
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### lu2001 extraction function
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
lu2001_rast <- terra::rast(
  paste0(my_data_dir, "/data/lu_2001/lu_2001.tif")
)

library(readr)
lu2001_extract_fcn <- function(sf.obj, id_cols){
  temp <- class_coverage(lu2001_rast, st_transform(sf.obj, terra::crs(lu2001_rast)))
  frac_cols <- grep("^frac_", names(temp), value = TRUE)
  codes <- sub("^frac_", "", frac_cols)
  categories <- levels(lu2001_rast)[[1]]
  if (is.null(categories) || ncol(categories) < 2) stop("LU2001 category labels are missing")
  labels <- as.character(categories[[2]][match(codes, as.character(categories[[1]]))])
  if (anyNA(labels) || anyDuplicated(labels)) stop("Check LU2001 category labels")
  names(temp)[match(frac_cols, names(temp))] <- labels
  temp$count <- NULL
  temp$ID <- sf.obj$ID
  left_join(sf.obj %>% st_drop_geometry() %>% dplyr::select(ID, all_of(id_cols)),
            temp, by = "ID")
}
extracted_lu2001 <- lu2001_extract_fcn(sf_neverenrolled, id_cols_ciren)%>%
  dplyr::select(ID, all_of(id_cols_ciren), everything())

export(extracted_lu2001, paste0(output_dir, "/extracted_lu2001_neverenrolled2.rds"))

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### read in covariates: dist to road, industry, slope, elev, etc.
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
elevation <- geodata::elevation_30s("Chile", path = tempdir())
population <- geodata::population(year = 2005, path = tempdir())
prec_monthly <- geodata::worldclim_country("Chile", var = "prec", path = tempdir())
prec <- terra::app(prec_monthly, mean, na.rm = TRUE)
industry.sf <- st_read(
  paste0(my_data_dir, "/external_data/ciren_simef/INDUSTRIA_FORESTAL/Catastro_Industria_Forestal_Primaria_Infor_2019.shp")
) %>%
  st_transform(terra::crs(lu2001_rast))%>%
  st_cast("POINT")

native_especies <- c("Roble", "Tepa", "Raulí", "nativas", "Olivillo", "Mañío", "Ulmo", "Lingue", "Lenga", "Coihue", "Tineo", "Canelo", "Alerce", "Álamo")
pattern <- paste0(native_especies, collapse = "|")

native_industry.sf <- industry.sf %>%
  filter(grepl(pattern, especies, ignore.case = TRUE))

cities.sf <- st_read(
  paste0(my_data_dir, "/external_data/CHL_FUrbanA/CHL_core.shp")
)%>%
  st_transform(terra::crs(lu2001_rast))%>%
  st_zm()
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### extracting, calculating covariate values by polygon function
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

return_covs_fcn <- function(sf.obj, id_cols, cores){
  #pb$tick()$print()
   #sf.obj <- sf.obj[1:100,]
  
  return_covs <- st_make_valid(sf.obj) %>%
    dplyr::select(all_of(id_cols))%>%
    st_transform(terra::crs(lu2001_rast))%>%
    mutate(elev = unlist(exact_extract(elevation, ., 'mean')),
           pop = unlist(exact_extract(population, ., 'mean')),
           precip = unlist(exact_extract(prec, ., 'mean'))
    )%>%
    st_centroid()%>%
    mutate(natin_dist = st_nn(., native_industry.sf, k = 1, returnDist = T, parallel = cores)[[2]],
           ind_dist = st_nn(., industry.sf, k = 1, returnDist = T, parallel = cores)[[2]],
           city_dist = st_nn(., cities.sf, k = 1, returnDist = T, parallel = cores)[[2]])
  
  
  coords <- st_coordinates(st_transform(return_covs, 4326))
  return_covs <- return_covs %>%
    mutate(long = coords[, 1],
           lat = coords[, 2])
  
  return(return_covs)
  
}


### getting other covariates
return_covs_neverenrolled <- return_covs_fcn(
  sf_neverenrolled, c("ID", id_cols_ciren, "desccomu"), cores = 1
)

export(return_covs_neverenrolled, paste0(output_dir, "/return_covs_neverenrolled2.rds"))


covariates_neverenrolled <- readRDS(paste0(output_dir, "/extracted_lu2001_neverenrolled2.rds"))%>%
  right_join(readRDS(paste0(output_dir, "/return_covs_neverenrolled2.rds")), by = c("ID", id_cols_ciren))%>%
  left_join(readRDS(paste0(output_dir, "/extracted_graesser_neverenrolled2.rds")), by = c("ID", id_cols_ciren))

export(covariates_neverenrolled, paste0(output_dir, "/covariates_neverenrolled2.rds"))










# 
# 
# 
# # 
# "C:\Users\garci\Dropbox\chile_reforestation\data\analysis_lc\cleaned_properties\neverenrolled\extracted_graesser.rds"
# library(rio)
# export(return_covs_neverenrolled, "data/analysis_lc/cleaned_properties/neverenrolled/return_covs_neverenrolled.rds")
# 
# covariates_neverenrolled <- readRDS("data/analysis_lc/cleaned_properties/neverenrolled/extracted_lu2001.rds")%>%
#   replace(is.na(.), 0)%>%
#   right_join(readRDS("data/analysis_lc/cleaned_properties/neverenrolled/return_covs_neverenrolled.rds") , by = c(id_cols_ciren))%>%
#   left_join(readRDS("data/analysis_lc/cleaned_properties/neverenrolled/extracted_graesser.rds"), by = c("ID", id_cols_ciren))
# 
# 
# export(covariates_neverenrolled, "data/analysis_lc/cleaned_properties/neverenrolled/covariates_neverenrolled.rds")
