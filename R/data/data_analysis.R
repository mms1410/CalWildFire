library(fs)
library(here)
library(sf)
library(dplyr)
library(ggplot2)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_mesh.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "analysis", "components.R"))
source(path(here(), "R", "analysis", "scalers.R"))
source(path(here(), "R", "plots", "defaults.R"))
#-------------------------------------------------------------------------------
crs_km <- calAlbersKm()
ca_mld <- readFile("ca_mld.gpkg") |>
  st_transform(crs_km)
ecoz <- readFile("ecoz_mld.gpkg")
region_idx <- readFile("adj_lookup.rds")
fires <- readFile("calfire.gpkg")
#-------------------------------------------------------------------------------
config <- readYaml("general")
years_train <- seq(config$start_train, config$end_train)
#-------------------------------------------------------------------------------
paths <- readYaml("paths")
destination_dir <- dir_create(reduceYamlPath(paths$dir_fits))
cache_dir <- dir_create(reduceYamlPath(paths$dir_cache))
mesh_dir <- dir_create(reduceYamlPath(paths$dir_mesh))
#-------------------------------------------------------------------------------
config <- readYaml("lgcp")
ips_spec <- paste0(config$mesh_temp_int, "_", config$mesh_spat_int)
field_spec <- paste0(config$mesh_temp_field, "_", config$mesh_spat_field)
saveModel <- saveModelFactory(destination_dir, paste0("lgcp_", ips_spec))
#-------------------------------------------------------------------------------
cache_name_ips <- paste0("ips_", ips_spec, "_", ".rds")
cache_name_fit <- paste0("lgcp_", ips_spec, "_ ", field_spec, "_", ".rds")
cache_name_fires <- paste0("fires", "_", ".gpkg")
#-------------------------------------------------------------------------------
if (file_exists(path(cache_dir, cache_name_fires))) {
  fires <- readFile(cache_name_fires)
} else {
  fires <- readFile("calfire.gpkg") |>
    filter(year(date) %in% years_train) |>
    addRoadDistance() |>
    addRastToSfPoint("evi.tif", "evi") |>
    addRastToSfPoint("lai.tif", "lai") |>
    addRastToSfPoint("ppt.tif", "ppt") |>
    addRastToSfPoint("tmax.tif", "tmax") |>
    addRastToSfPoint("vs.tif", "vs") |>
    addEcozToSf(ecoz) |> 
    left_join(region_idx, by = "region") |>
    impute(c("tmax", "ppt", "vs", "evi", "lai")) |>
    st_transform(crs_km) |>
    filter(!is.na(region))
      
  st_write(fires, path(cache_dir, cache_name_fires), append = FALSE)
}

