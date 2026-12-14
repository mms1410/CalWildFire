# note: ecoz and mld are from different sources (with different projections) and small precision errors
# especially at coast region can lead to slightly different geometry
library(esri2sf)
library(fs)
library(sf)
library(dplyr)
library(here)
library(readr)
library(spdep)
library(USAboundaries)
library(rnaturalearth)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
#-------------------------------------------------------------------------------
config <- readYaml("data")
settings <- readYaml("settings")

ecoz_url <- config$ecoz$url
checkmate::assertString(ecoz_url)

coastline_url <- config$coastline$url
checkmate::assertString(coastline_url)

ca_crs <- st_crs(settings$crs)
checkmate::assertClass(ca_crs, "crs")

destination_dir <- dir_create(reduceYamlPath(settings$paths$dir_aux))

getState <- function(state_name) {
  return(USAboundaries::us_states(states = state_name, resolution = "high") |>
    select(geometry) |>
    st_transform(ca_crs) |>
    st_as_sf())
}
#-------------------------------------------------------------------------------
ca <- getState("California")

ca_mld <- ca |>
  cropToLargestPoly()
st_write(ca_mld, path(destination_dir, "ca_mld.gpkg"), append = FALSE)

neigh <- rbind(cropToLargestPoly(getState("Nevada")),
               cropToLargestPoly(getState("Arizona")),
               cropToLargestPoly(getState("Oregon")),
               ne_countries(country = "Mexico", returnclass = "sf") |>
                 select(geometry) |>
                 st_transform(ca_crs))
st_write(neigh, path(destination_dir, "ca_ne.gpkg"), append = FALSE)


ecoz_mld <- readGeoZip(ecoz_url, ca_crs) |>
  mutate(region = US_L3NAME,
         region_code = US_L3CODE) |>
  select(region, region_code, geometry) |>
  st_intersection(ca_mld)

st_write(ecoz_mld, path(destination_dir, "ecoz_mld.gpkg"), append = FALSE)

spdep::nb2INLA(path(destination_dir, "ecoz_mld.adj"), spdep::poly2nb(ecoz_mld, queen = TRUE))

adj_lookup <- data.frame(region_idx = 1:nrow(ecoz_mld),
                         region = ecoz_mld$region)

saveRDS(adj_lookup, path(destination_dir, "ecoz_mld_lookup.rds"))
  
coastline <- esri2sf(coastline_url) |>
  pull(geoms) |>
  st_transform(ca_crs)
st_write(coastline, path(destination_dir, "coastline.gpkg"), append = FALSE)
