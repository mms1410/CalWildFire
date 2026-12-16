library(fs)
library(here)
library(sf)
library(terra)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
#-------------------------------------------------------------------------------
config <- readYaml("data")
settings <- readYaml("settings")

ca_crs <- st_crs(settings$crs)
checkmate::assertClass(ca_crs, "crs")

ca_mld <- readFile("ca_mld.gpkg")
checkmate::assertClass(ca_mld, "sf")

url_ca_road <- config$caltran$url
checkmate::assertString(url_ca_road)

destination_dir <- dir_create(reduceYamlPath(settings$paths$dir_prep))
#-------------------------------------------------------------------------------
roads <- st_read(url_ca_road)
roads <- st_transform(roads, ca_crs)
roads <- st_intersection(roads, ca_mld)

write_sf(roads, path(destination_dir, "roads.gpkg"), overwrite = TRUE)
