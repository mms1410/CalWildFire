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
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "analysis", "components.R"))
#-------------------------------------------------------------------------------
set.seed(123)
bru_options_set(verbose = TRUE,
                bru_verbose = 3,
                bru_max_iter = 10,
                num.threads = "2:2",
                control.inla = list(strategy = "simplified.laplace", int.strategy = "ccd", diagonal = 1e-4, cmin = 0),
                control.compute = list(dic = TRUE, waic = TRUE, config = TRUE))
#-------------------------------------------------------------------------------
config <- readYaml("analysis")
settings <- readYaml("settings")

#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
train_years <- seq(2004, 2009)
train_and_test_years <- seq(2004, 2010)
#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!


crs_km <- getCalAlbersKm()
checkmate::assertClass(crs_km, "crs")

ca_mld <- readFile("ca_mld.gpkg") |>
  st_transform(crs_km)

ecoz <- readFile("ecoz_mld.gpkg")
ecoz_adj <- getAdjGraph(select(ecoz, region_code))

spec_temp <- paste0(head(train_years, 1), "-", tail(train_years, 1))
spec_int_mesh <- config$intensity$mesh_spat_int
#-------------------------------------------------------------------------------
paths <- settings$paths
destination_dir <- dir_create(reduceYamlPath(paths$dir_fits))
cache_dir <- dir_create(reduceYamlPath(paths$dir_cache))
mesh_dir <- dir_create(reduceYamlPath(paths$dir_mesh))
plots_dir <- dir_create(reduceYamlPath(paths$dir_plots))
#-------------------------------------------------------------------------------
mesh_spatial <- readFile(path(reduceYamlPath(paths$dir_mesh), spec_int_mesh))
mesh_temporal <- initTempMesh(head(train_and_test_years, 1),
                              tail(train_and_test_years, 1),
                              config$intensity$mesh_temporal$by)
#===============================================================================
#                              Data Wildfires
#===============================================================================
fires_file_cache <- path(cache_dir, config$data_cache$fires)
fires_file_lags <- path(cache_dir, config$data_cache$fires_lags)

fires <- assembleFires(fires_file_cache,
                       fires_file_lags) |>
  filter(year %in% train_years)
#===============================================================================
#                              Integration Points
#===============================================================================
ips_file_cache <- path(cache_dir, config$data_cache$ips)
ips_file_lags <- path(cache_dir, config$data_cache$ips_lags)

ips <- assembleIps(ips_file_cache,
                   ips_file_lags) |>
  filter(year %in% train_years)
#===============================================================================
#                           Components Intensity
#===============================================================================
cmp_intercept <- initCmpIntercept()
cmp_lai <- initCmpLinear("lai")
cmp_evi <- initCmpLinear("evi")
cmp_tmax <- initCmpLinear("tmax")
cmp_ppt <- initCmpLinear("ppt")
cmp_vs <- initCmpLinear("vs")

cmp_lags <- colnames(st_drop_geometry(select(ips, contains("_lag_")))) |>
  initCmpLags()

cmp_year <- initCmpRW2("year", cyclic = FALSE)
cmp_ecoz <- initCmpBYM("ecoz", ecoz_adj, "region_idx")

spde_random_field <- inla.spde2.pcmatern(mesh_spatial,
                                         prior.range = unlist(config$intensity$prior_range),
                                         prior.sigma = unlist(config$intensity$prior_sigma))

cmp_st_field <- initCmpKroneckerField("", spde_random_field, "woy") # weekly AR-1 structure

cmp_lgcp <- c(cmp_intercept, cmp_lai, cmp_evi, cmp_ppt, cmp_vs, cmp_tmax, cmp_lags, cmp_year, cmp_ecoz, cmp_st_field)
form_lgcp <- as.formula(paste("geometry + time ~", paste(names(cmp_lgcp), collapse = " + ")))

obs_model_lgcp <-  bru_obs(formula = form_lgcp,
                           family  = "cp",
                           data    = fires,
                           ips     = ips)

fit_lgcp <- bru(cmp_lgcp,
                obs_model_lgcp)

saveRDS(fit_lgcp, file = path(destination_dir, paste0("lgcp_", spec_temp, ".rds")),
        compress = FALSE)