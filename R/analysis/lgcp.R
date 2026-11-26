#' SN CA diam 1220 Km
#' WE CA diam 400km
#' area CA 423km^2
#' 3300 stations
#' prior range appprox 3-5 edge length
#'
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
source(path(here(), "R", "utils", "utils_mesh.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "analysis", "components.R"))
source(path(here(), "R", "plots", "defaults.R"))
#-------------------------------------------------------------------------------
set.seed(123)
bru_options_set(verbose = TRUE,
                bru_verbose = 3,
                bru_max_iter = 5,
                num.threads = "2:2",
                control.inla = list(strategy = "simplified.laplace", int.strategy = "ccd", diagonal = 1e-4, cmin = 0),
                control.compute = list(dic = TRUE, waic = TRUE, config = TRUE),
                bru_int_args = list(method = "stable", nsub1 = 5, nsub2 = 3))
#-------------------------------------------------------------------------------
crs_km <- calAlbersKm()
ca_mld <- readFile("ca_mld.gpkg") |>
  st_transform(crs_km)
ecoz <- readFile("ecoz_mld.gpkg")
region_lookup <- readFile("ecoz_mld_lookup.rds")
n_region <- nrow(region_lookup)
graph_ecoz <- readFile("ecoz_mld.adj")
#-------------------------------------------------------------------------------
config <- readYaml("config")

start_year <- as.integer(config$start_year)
end_year <- as.integer(2009)

paths <- config$paths
destination_dir <- dir_create(reduceYamlPath(paths$dir_fits))
cache_dir <- dir_create(reduceYamlPath(paths$dir_cache))
mesh_dir <- dir_create(reduceYamlPath(paths$dir_mesh))
plots_dir <- dir_create(reduceYamlPath(paths$dir_plots))
#-------------------------------------------------------------------------------
config <- readYaml("analysis")
ips_spec <- paste0(sub(" ", "", config$lgcp$mesh_temp_by), "_", sub("int_", "", config$lgcp$mesh_spat_int), "_", end_year)
saveModel <- saveModelFactory(destination_dir, paste0("lgcp_", ips_spec))
#-------------------------------------------------------------------------------
cache_name_ips <- paste0("ips_", ips_spec, ".rds")
cache_name_fit <- paste0("lgcp_", ips_spec, "_ ", "_", end_year, ".rds")
cache_name_fires <- paste0("fires", "_", end_year, ".gpkg")
#===============================================================================
#                              Data
#===============================================================================
if (file_exists(path(cache_dir, cache_name_fires))) {
  fires <- readFile(cache_name_fires)
} else {
  fires <- readFile("calfire.gpkg") |>
    filter(year(date) <= end_year) |>
    addRastToSfPoint("evi.tif", "evi") |>
    addRastToSfPoint("lai.tif", "lai") |>
    addRastToSfPoint("ppt.tif", "ppt") |>
    addRastToSfPoint("tmax.tif", "tmax") |>
    addRastToSfPoint("vs.tif", "vs") |>
    addEcozToSf(ecoz) |> 
    left_join(region_lookup, by = "region") |>
    imputeRaster(c("tmax", "ppt", "vs", "evi", "lai")) |>
    addRoadDistance() |>
    st_transform(crs_km) |>
    filter(!is.na(region)) |>
    mutate(time = as.numeric(date),
           month = lubridate::month(date),
           vs_scaled  = sqrt(vs) + 1,
           distance_road_scaled = log1p(distance_road),
           lai_scaled = log1p(lai),
           evi_scaled = log1p(evi),
           area_scaled = log1p(area))
  
  st_write(fires, path(cache_dir, cache_name_fires), append = FALSE)
}
#===============================================================================
#                              Integration Points
#===============================================================================
mesh_temp <- initTempMesh(start_year,
                          end_year,
                          by = config$lgcp$mesh_temp_by)
mesh_spat_int <- readFile(path("mesh", paste0(config$lgcp$mesh_spat_int, ".rds")))

if (file_exists(path(cache_dir, cache_name_ips))) {
  ips <- readFile(cache_name_ips)
} else {
  checkmate::assert(fm_crs(mesh_spat_int) == st_crs(ca_mld))
  integration_mesh <- fmesher::fm_int(domain   = list(geometry = mesh_spat_int,
                                                    time     = mesh_temp),
                                      samplers = ca_mld)
  # integration points assumed to have covariate values
  ips <- integration_mesh |>
    mutate(date = as.Date(time)) |>
    filter(year(date) <= end_year) |>
    addRastToSfPoint("evi.tif", "evi") |> 
    addRastToSfPoint("lai.tif", "lai") |> 
    addRastToSfPoint("ppt.tif", "ppt") |>
    addRastToSfPoint("tmax.tif", "tmax") |>
    addRastToSfPoint("vs.tif", "vs") |>
    addRoadDistance() |>
    addEcozToSf(ecoz) |>
    mutate(month = month(date))

  ips <- ips |>
    imputeEcoz(ecoz) |>
    left_join(region_lookup, by = "region")

  ips <- ips |>
    imputeRaster(c("tmax", "vs", "ppt", "lai", "evi"))
  
  ips <- ips |>
    mutate(vs_scaled  = sqrt(vs) + 1,
           distance_road_scaled = log1p(distance_road),
           lai_scaled = log1p(lai),
           evi_scaled = log1p(evi))

  saveRDS(ips, path(cache_dir, cache_name_ips))
}

colSums(is.na(ips))
colSums(is.na(fires))

tmax_total_mean <- mean(c(fires$tmax, ips$tmax))
tmax_total_sd <- sd(c(fires$tmax, ips$tmax))
fires$tmax_scaled <- (fires$tmax - tmax_total_mean) / tmax_total_sd
ips$tmax_scaled <- (ips$tmax  - tmax_total_mean) / tmax_total_sd
#-------------------------------------------------------------------------------
doPlot <- function(values_list, variable_name) {
  n_obs <- length(unlist(values_list))
  
  plt_all <- ggplot() +
    geom_histogram(aes(x = unlist(values_list)), bins = ceiling(sqrt(n_obs))) +
    labs(subtitle = "integration points & fire locations", x = "")
  
  plt_ips <- ggplot() +
    geom_histogram(aes(x = values_list$ips), bins = ceiling(sqrt(length(values_list$ips)))) +
    labs(subtitle = "integration points", x = "")
  
  plt_fires <- ggplot() +
    geom_histogram(aes(x = values_list$fires), bins = ceiling(sqrt(length(values_list$fires)))) +
    labs(subtitle = "fire locations", x = "")
  plts <- plt_all + plt_ips + plt_fires
  
  ggsave(path(plots_dir, paste0("hist_", variable_name, "_fit.png")), plot = plts)
  plts
}

list(ips = ips$tmax_scaled, fires = fires$tmax_scaled) |> doPlot("tmax")
#===============================================================================
knots <- mesh_temp$loc
fires$time_idx <- apply(abs(outer(fires$time, knots, "-")),1, which.min)
ips$time_idx <- apply(abs(outer(ips$time, knots, "-")),1, which.min)
n_time <- length(knots)
#===============================================================================
#                           Components Intensity
#===============================================================================
cmp_intercept <- initCmpIntercept()
cmp_lai <- bru_comp_list(~ -1 + effect_lai(lai_scaled, model = "linear"))
cmp_evi <- bru_comp_list(~ -1 + effect_evi(evi_scaled, model = "linear"))
cmp_tmax <- bru_comp_list(~ -1 + effect_tmax(tmax_scaled, model = "linear"))
cmp_ppt <- bru_comp_list(~ -1 + effect_ppt(ppt, model = "linear")) 
cmp_vs <- bru_comp_list(~ -1 + effect_vs(vs_scaled, model = "linear"))

cmp_spatial <- bru_comp_list(~ -1 + effect_spatial(region_idx,
                                                 model = "besag",
                                                 graph = graph_ecoz,
                                                 constr = TRUE,
                                                 scale.model = TRUE))

cmp_temporal <- bru_comp_list(~ -1 + effect_temporal(main = month,
                                                 model = "seasonal",
                                                 season.length = 12,
                                                 values = 1:12,
                                                 constr = TRUE,
                                                 hyper = list(prec = list(prior = "pc.prec", param = c(1, 0.05)))))

fires$woy <- lubridate::isoweek(fires$date)
ips$woy <- lubridate::isoweek(ips$date)
spde_random_field <- inla.spde2.pcmatern(mesh_spat_int,
                                         prior.range = c(10, 0.05),
                                         prior.sigma = c(1, 0.05))
cmp_sptmp <- bru_comp_list(~ -1 + effect_sptmp(geometry,
                                               model = spde_random_field,
                                               group = woy,
                                               control.group = list(model = "ar1", cyclic = TRUE)))

cmp_lgcp <- c(cmp_intercept, cmp_lai, cmp_evi, cmp_ppt, cmp_vs, cmp_tmax, cmp_spatial, cmp_temporal, cmp_sptmp)
obs_model_lgcp <-  bru_obs(formula = geometry + time ~ Intercept + effect_evi + effect_lai + effect_ppt + effect_vs + effect_tmax +
                                     effect_spatial + effect_temporal + effect_sptmp,
                           family  = "cp",
                           data    = fires,
                           ips     = ips)

gc();
fit_lgcp <- bru(cmp_lgcp,
                obs_model_lgcp,
                options = list(safe = TRUE))
saveModel(fit_lgcp, "lgcp")