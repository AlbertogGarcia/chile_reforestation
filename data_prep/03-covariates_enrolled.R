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
#my_data_dir <- here::here("chile_reforestation")
rm(list = setdiff(ls(), "my_data_dir"))

output_dir <- file.path(my_data_dir, "data", "native_forest_law", "cleaned_output")

landcover_2021_dir <- "C:\\Users\\AG2964\\Dropbox (YSE)\\chile_landcover"
landcover_2021_dir <- here::here("chile_landcover")

select <- dplyr::select

#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
##### read in shapefile of property boundaries
#%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

# Load matched properies (created in ciren_matches-2.R)
enrolled_properties <- st_read(file.path(output_dir, "enrolled_match_rol.shp"), quiet = TRUE) %>%
  mutate(ID = row_number())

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

graesser_extract_fcn <- function(this_mosaic, sf.obj){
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

options(dplyr.summarise.inform = FALSE)

# run function using list of annual mosaics and enrolled property .shp
enrolled_properties_graesser <- st_transform(enrolled_properties, terra::crs(annual_mosaic_list[[1]]))
extracted_graesser <- purrr::map(annual_mosaic_list, ~graesser_extract_fcn(. , enrolled_properties_graesser),
                                 .progress = TRUE) %>%
  purrr::reduce(dplyr::full_join, by = "ID")

extracted_graesser <- extracted_graesser %>%
    right_join(
      enrolled_properties %>% st_drop_geometry()
      , by = "ID")

library(rio)
export(extracted_graesser, paste0(output_dir, "/extracted_graesser_enrolled.rds"))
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

id_cols_enrolled <- c("rptpro_id", "rptpre_id")

extracted_lu2001 <- lu2001_extract_fcn(enrolled_properties, id_cols_enrolled)%>%
  dplyr::select(ID, all_of(id_cols_enrolled), everything())


export(extracted_lu2001, paste0(output_dir, "/extracted_lu2001_enrolled.rds"))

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
  #  sf.obj <- sf.obj[1:100,]
  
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

my_cores = 1

### getting other covariates
return_covs_enrolled <- return_covs_fcn(enrolled_properties, c("ID", id_cols_enrolled), cores = my_cores)


export(return_covs_enrolled, paste0(output_dir, "/return_covs_enrolled.rds"))


covariates_enrolled <- readRDS(paste0(output_dir, "/extracted_lu2001_enrolled.rds"))%>%
  right_join(readRDS(paste0(output_dir, "/return_covs_enrolled.rds")), by = c("ID", id_cols_enrolled))%>%
  left_join(readRDS(paste0(output_dir, "/extracted_graesser_enrolled.rds")), by = c("ID", id_cols_enrolled))

export(covariates_enrolled, paste0(output_dir, "/covariates_enrolled.rds"))





# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# #### Read in 2021 landcover raster
# #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# landcover_2021_rast <- terra::rast(paste0(landcover_2021_dir, "/2021_chile_mosaic-001.tif"))
# 
# #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# #### Read in enrolled property boundaries
# #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# 
# enrolled_properties.vec <- enrolled_properties %>%
#   terra::vect()
#   
# #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# #### Get Native Forest polygons within enrolled properties
# #%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
# 
# # limit landcover raster to native forest
# nativeforest_rast <- ifel(landcover_2021_rast == 6, 6, NA)%>%
#   terra::trim() # remove NAs
# 
# # get only part of raster that intersects with property boundaries
# nativeforest_enrolled <- nativeforest_rast %>%
#   terra::project(terra::crs(enrolled_properties.vec)) %>%
#   terra::mask(enrolled_properties.vec) %>%
#   terra::as.polygons(dissolve = TRUE, na.rm = TRUE) %>%
#   terra::intersect(enrolled_properties.vec)
# 
# nativeforest2021_enrolled.sf <- nativeforest_enrolled %>%
#   st_as_sf()%>%
#   group_by(rptpre_id, pre_comuna, ROL)%>%
#   mutate(nf_poly_id = cur_group_id())%>%
#   ungroup %>%
#   mutate(nf_poly_area = st_area(.))
# 
# st_write(nativeforest2021_enrolled.sf, 
#          paste0(output_dir, "/nativeforest2021_enrolled.shp"),
#          driver = "ESRI Shapefile")
# 
# 
# 
# 
