library(here)
library(fs)
library(sf)
library(fmesher)
library(data.table)
library(dplyr)
library(inlabru)
library(INLA)
library(dplyr)
library(INLAspacetime)
library(fs)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "analysis", "components.R"))
#-------------------------------------------------------------------------------
set.seed(123)

args_commandline <- commandArgs(trailingOnly = TRUE)
variablename <- args_commandline[1] <- "ppt"
checkmate::assertChoice(variablename, c("ppt", "tmax", "vs"))

config_analysis <- readYaml("analysis")
config_field <- readYaml("analysis")[["fields"]]
mesh_spat_spec <- config_field$mesh_spatial
assertString(mesh_spat_spec)

mesh_temp_spec <- config_field$mesh_temporal
assertList(mesh_temp_spec)
assertSubset("by", names(mesh_temp_spec))

bru_spec <- config_field[[variablename]]

settings <- readYaml("settings")
train_years <- seq(settings$start_train, settings$end_train)
#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
train_and_test_years <- seq(2004, 2010)
train_years <- seq(2004, 2009)
#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
graph_ecoz <- readFile("ecoz_mld.adj")
crs_km <- getCalAlbersKm()

paths <- settings$paths
destination_dir <- reduceYamlPath(paths$dir_fits)
cache_dir <- reduceYamlPath(paths$dir_cache)
data_dir <- reduceYamlPath(paths$dir_grid)

printMsg <- function(msg){
  message(paste0(paste(rep("=", 75), collapse = ""),"\n", msg,"\n", paste(rep("=", 75), collapse = "")))
}
#-------------------------------------------------------------------------------
bru_options_set(verbose = TRUE,
                bru_verbose = 3,
                num.threads = "1:1",
                control.inla = list(strategy = "simplified.laplace", int.strategy = "ccd", diagonal = 1e-4),
                control.compute = list(dic = TRUE, waic = TRUE, mlik = TRUE, config = TRUE))



mesh_temporal_d2 <- initTempMesh(head(train_and_test_years, 1), tail(train_and_test_years, 1),  mesh_temp_spec$by , 2)
mesh_temporal_d1 <- initTempMesh(head(train_and_test_years, 1), tail(train_and_test_years, 1),  mesh_temp_spec$by , 1, add_end =  FALSE)

mesh_spat_path <- path(reduceYamlPath(paths$dir_mesh), paste0(mesh_spat_spec, ".rds"))
assertFileExists(mesh_spat_path)

mesh_spatial <- readFile(mesh_spat_path)

spec_temp <- paste0(head(train_and_test_years, 1), "-", tail(train_and_test_years, 1),
                    "-", gsub("\\s+", "", gsub("\\bweeks?\\b", "w", gsub("\\bdays?\\b", "d", config_field$mesh_temporal$by))))
config_spec <- paste0(variablename, "_",spec_temp, "_", mesh_spat_spec)
saveModel <- function(fit_object, fit_spec){
  saveRDS(fit_object, path(destination_dir, paste0(config_spec, "_", fit_spec, ".rds")))
}
#===============================================================================
#                           Assemble training data (ips + fires)
#===============================================================================
## fires
cache_fire <- path(cache_dir, paste0("fires_", head(train_years, 1), "-",  tail(train_and_test_years, 1), ".gpkg"))
if (!file.exists(cache_fire)) {
  msg <- sprintf("Expected to find '%s' to fit covariable-field", cache_fire)
  stop(msg)
}

train_fires <- readFile(cache_fire) |>
  filter(lubridate::year(date) %in% train_years) |>
  select(date, region ,region_idx, all_of(variablename))
  
#-------------------------------------------------------------------------------
## ips
cache_ips <- path(cache_dir, paste0("ips_", spec_temp, "_", mesh_spat_spec, ".rds"))
if (!file.exists(cache_ips)) {
  msg <- sprintf("Expected to find '%s' to fit covariable-field", cache_ips)
  stop(msg)
}

train_ips <- readFile(cache_ips) |>
  filter(lubridate::year(date) %in% train_years) |>
  select(date, region ,region_idx, all_of(variablename))
#-------------------------------------------------------------------------------
data_train <- dplyr::bind_rows(train_fires, train_ips) |>
  mutate(woy = lubridate::isoweek(date),
         time = as.numeric(date))
#===============================================================================
#                                 Field Model
#===============================================================================
cmp_intercept <- initCmpIntercept(variablename)
cmp_base <- c(cmp_intercept)
form_base <- as.formula(sprintf("%s ~ Intercept_%s", variablename, variablename))
#-------------------------------------------------------------------------------
# separable kronecker model
spde_kron <- inla.spde2.pcmatern(mesh_spatial,
                                prior.sigma = unlist(bru_spec$prior_sigma),
                                prior.range = unlist(bru_spec$prior_range))

cmp_field_kron <- initCmpKroneckerField(variablename,spde_kron, "woy")

form <- update(form_base, as.formula(sprintf("~. + effect_field_kron_%s", variablename)))


printMsg("fit model kronecker")
fit_kron <- bru(components = c(cmp_base, cmp_field_kron),
                bru_obs(formula = form,
                        family = bru_spec$family,
                        data = data_train))
message("save model...")
saveModel(fit_kron, "kron")
#-------------------------------------------------------------------------------
priors_spacetime <- list(prs = unlist(bru_spec$prior_range),
                         prt = unlist(bru_spec$prior_time),
                         psigma = unlist(bru_spec$prior_sigma))
#-------------------------------------------------------------------------------
# separable diffusion 102

spde_102 <- initSeperableDiffusionSPDE(mesh_spatial,
                                       mesh_temporal_d1,
                                       priors_spacetime)

cmp_field_102 <- initCmpDiffusionField(variablename, "102", spde_102)

printMsg("fit model Diffusion 102")
fit_102 <- bru(components = c(cmp_base, cmp_field_102), 
               bru_obs(formula = update(form_base, as.formula(sprintf("~. + effect_field_102_%s", variablename))),
                       family = bru_spec$family,
                       data = data_train))
  
message("save model sDiff...")
saveModel(fit_102, "sDiff")
#-------------------------------------------------------------------------------
# critical diffusion 121

spde_121 <- initSeperableDiffusionSPDE(mesh_spatial,
                                       mesh_temporal_d1,
                                       priors_spacetime)

cmp_field_121 <- initCmpDiffusionField(variablename, "121", spde_121)

printMsg("fit model Diffusion 121")
fit_121 <- bru(components = c(cmp_base, cmp_field_121), 
               bru_obs(formula = update(form_base, as.formula(sprintf("~. + effect_field_121_%s", variablename))),
                       family = bru_spec$family,
                       data = data_train))

message("save model cDiff...")
saveModel(fit_121, "cDiff")
#-------------------------------------------------------------------------------
# separable diffusion order2 202

spde_202 <- initSeperableDiffusionSPDE(mesh_spatial,
                                       mesh_temporal_d1,
                                       priors_spacetime)

cmp_field_202 <- initCmpDiffusionField(variablename, "202", spde_202)

printMsg("fit model Diffusion 202")
fit_202 <- bru(components = c(cmp_base, cmp_field_202), 
               bru_obs(formula = update(form_base, as.formula(sprintf("~. + effect_field_202_%s", variablename))),
                       family = bru_spec$family,
                       data = data_train))

message("save model s2Diff...")
saveModel(fit_202, "s2Diff")
#-------------------------------------------------------------------------------
# iterated diffusion 220

spde_220 <- initSeperableDiffusionSPDE(mesh_spatial,
                                       mesh_temporal_d1,
                                       priors_spacetime)

cmp_field_220 <- initCmpDiffusionField(variablename, "220", spde_220)

printMsg("fit model Diffusion 220")
fit_220 <- bru(components = c(cmp_base, cmp_field_220), 
               bru_obs(formula = update(form_base, as.formula(sprintf("~. + effect_field_220_%s", variablename))),
                       family = bru_spec$family,
                       data = data_train))

message("save model iDiff...")
saveModel(fit_220, "iDiff")