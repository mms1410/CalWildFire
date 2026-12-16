library(here)
library(fs)
library(sf)
library(fmesher)
library(data.table)
library(inlabru)
library(INLA)
library(ggplot2)
library(patchwork)
library(dplyr)
library(lubridate)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "analysis", "components.R"))
source(path(here(), "R", "plots", "defaults.R"))
#-------------------------------------------------------------------------------
set.seed(123)
bru_options_set(verbose = TRUE,
                bru_verbose = 3,
                bru_max_iter = 10,
                num.threads = "2:2",
                control.inla = list(strategy = "simplified.laplace", int.strategy = "ccd", diagonal = 1e-4, cmin = 0),
                control.compute = list(dic = TRUE, waic = TRUE, config = TRUE))
#-------------------------------------------------------------------------------
config_analyis <- readYaml("analysis")
settings <- readYaml("settings")

#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
train_years <- seq(2004, 2009)
train_and_test_years <- seq(2004, 2010)
#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

crs_km <- getCalAlbersKm()

ca_mld <- readFile("ca_mld.gpkg") |>
  st_transform(crs_km)

ecoz <- readFile("ecoz_mld.gpkg")
ecoz_adj <- getAdjGraph(select(ecoz, region_code))
ecoz_lookup <- readFile("ecoz_mld_lookup.rds") # region_idx

spec_temp <- paste0(head(train_years, 1), "-", tail(train_years, 1))
spec_int_mesh <- config_analyis$intensity$mesh_spat_int
#-------------------------------------------------------------------------------
paths <- settings$paths
destination_dir <- dir_create(reduceYamlPath(paths$dir_fits))
cache_dir <- dir_create(reduceYamlPath(paths$dir_cache))
mesh_dir <- dir_create(reduceYamlPath(paths$dir_mesh))
plots_dir <- dir_create(reduceYamlPath(paths$dir_plots))
#===============================================================================
#                                 Data
#===============================================================================
mesh_spatial <- readFile(path(mesh_dir, spec_int_mesh))
mesh_temporal_d2 <- initTempMesh(head(train_and_test_years, 1), tail(train_and_test_years, 1),
                              by = "1 week", d = 2)
mesh_temporal_d1 <- initTempMesh(head(train_and_test_years, 1), tail(train_and_test_years, 1),
                                 by = "1 week", d = 1, add_end = FALSE)

# fire locations with geometry (sfc_POINT) and date                         
fires <- readFile("calfire.gpkg") |>
  filter(lubridate::year(date) %in% train_years) |>
  mutate(time  = as.numeric(date),
         year  = lubridate::year(date),
         month = lubridate::month(date),
         doy   = lubridate::yday(date),
         woy   = lubridate::isoweek(date)) |>
  filter(year %in% train_years) |>
  addEcozToSf(ecoz) |>
  left_join(ecoz_lookup, by = "region")

ips <- fmesher::fm_int(domain = list(geometry = mesh_spatial, time = mesh_temporal_d2), samplers = ca_mld) |>
  mutate(date  = as.Date(time),
         year  = lubridate::year(date),
         month = lubridate::month(date),
         doy   = lubridate::yday(date),
         woy   = lubridate::isoweek(date)) |>
  filter(year %in% train_years) |>
  addEcozToSf(ecoz) |>
  imputeEcoz(ecoz) |>
  left_join(ecoz_lookup, by = "region")
#===============================================================================
#                           Components Intensity
#===============================================================================
spde_random_field <- inla.spde2.pcmatern(mesh_spatial,
                                         prior.range = unlist(config_analyis$intensity$prior_range), 
                                         prior.sigma = unlist(config_analyis$intensity$prior_sigma))

cmp_intercept <- initCmpIntercept()
cmp_year <- initCmpRW2("year", cyclic = FALSE)
cmp_month <- initCmpRW2("month", cyclic = TRUE)
cmp_ecoz <- initCmpBYM("ecoz", ecoz_adj, "region_idx")
cmp_st_field <- initCmpKroneckerField(spde_random_field, "woy")

components <-  c(cmp_intercept, cmp_year, cmp_month, cmp_st_field)
formula <- as.formula(paste("geometry + time ~", paste(names(components), collapse = " + ")))
fit <- bru(components = components,
           bru_obs(formula = formula,
                   family  = "cp",
                   data    = fires,
                   ips     = ips))

saveRDS(fit, path(destination_dir, paste0("fit_m0_", spec_temp, "_" , spec_int_mesh)))