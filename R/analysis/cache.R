library(here)
library(fs)
library(fmesher)
library(lubridate)
library(optparse)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
#-------------------------------------------------------------------------------
option_list <- list(
  make_option(c("-w", "--what"),
              type = "character",
              default = NULL,
              help = "For which part of training data (fires or ips) create data cache.",
              metavar = "CHARACTER"),
  make_option(c("-l", "--lag"),
              type = "character",
              default = NULL,
              help = "Set this flag if lagged values for fires/ips location of covarates should be computed.",
              metavar = "CHARACTER"),
  make_option(c("--lag-length"),
              type = "integer",
              default = NULL,
              help = "Lag length (positive integer). Required when --lag is set. Defaults to 7.",
              metavar = "INTEGER")
)
opt_parser <- OptionParser(option_list = option_list)
opt <- parse_args(opt_parser)

what <- opt$what
lag_var <- opt$lag
lag_length <- opt$`lag-length`

if (is.null(what)) stop(sprintf("Argument --what is mandatory and should be one of %s", c("ips, fires")))
checkmate::assertChoice(what, c("ips", "fires"))
checkmate::assertChoice(lag_var, c("tmax", "vs", "ppt", "all"), null.ok = TRUE)

if (!is.null(lag_var)) {
  if (is.null(lag_length)) {
    lag_length <- 7L
    message("Default lags to 7...")
  }
  checkmate::assertIntegerish(lag_length)
}
#-------------------------------------------------------------------------------
config <- readYaml("analysis")
settings <- readYaml("settings")
paths <- settings[["paths"]]
train_years <- seq(readYaml("settings")[["start_train"]], readYaml("settings")[["end_train"]])
dir_cache <- dir_create(reduceYamlPath(paths$dir_cache))
ca_mld <- readFile("ca_mld.gpkg")
all_vars <- c("vs", "ppt", "tmax")
#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
cache_years <- seq(2004, 2024) # TODO: complete training period
#!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
spec_temp <- paste0(head(cache_years, 1), "-", tail(cache_years, 1))
message(sprintf("Time window: %d-%d...", head(cache_years, 1), tail(cache_years, 1)))
#===============================================================================
#                                 Integration Points
#===============================================================================
if (what == "ips") {
  
  by <- config$intensity$mesh_temporal$by
  
  spec_temp <- paste0(spec_temp,"-", gsub("\\s+", "", gsub("\\bweeks?\\b", "w", gsub("\\bdays?\\b", "d", by))))
  
  checkmate::assertString(by, pattern = "^\\d+ (days|weeks)$")
  spec_mesh_spat_int <- config$intensity$mesh_spat_int
  
  spec_file_ips <- paste0(spec_temp, "_", spec_mesh_spat_int)

  mesh_temporal <- initTempMesh(head(cache_years, 1),
                              tail(cache_years, 1),
                              by) # degree B spline irrelevant for locations

  ips <- fmesher::fm_int(domain = list(geometry = readFile(path("mesh", spec_mesh_spat_int)),
                                           time = mesh_temporal), samplers = ca_mld)
  ips_query <- ips |>
    mutate(date = as.Date(time)) |>
    select(geometry, date)

  if (is.null(lag_var)) {
  
    cache <- createDataCache(ips)
    saveRDS(cache, path(dir_cache, paste0("ips_", spec_file_ips)))

  } else {
  
    if (lag_var != "all") {
      
      raster <- readFile(paste0(lag_var, ".tif"))
      lag_frame <- queryLaggedValues(ips_query, raster, lag_length, lag_var)
      
      result <- dplyr::bind_cols(ips, lag_frame)
      
      saveRDS(result, path(dir_cache, paste0("ips_lags_", lag_var, "_", spec_file_ips)))
    
    } else {
      
      message("Query lags for all variables (tmax, ppt, vs)")
      
      result <- NULL
      for (varname in all_vars) {
        
        message(sprintf("Query lags for %s...", varname))
        raster <- readFile(paste0(varname, ".tif"))
        lag_frame <- queryLaggedValues(ips_query, raster, lag_length, varname)

        result <- dplyr::bind_cols(result, lag_frame)
      }
      result <- dplyr::bind_cols(ips, lag_frame)
      
      saveRDS(result, path(dir_cache, paste0("ips_lags_all_", spec_file_ips)))
    }
  }
}
#===============================================================================
#                                 Fire Locations
#===============================================================================
if (what == "fires") {
  
  spec_file_fires <- spec_temp
  
  fires <- readFile("calfire.gpkg") |>
    filter(lubridate::year(date) %in% cache_years)
  
  if (is.null(lag_var)) {
    
    cache <- createDataCache(fires)
    saveRDS(cache, path(dir_cache, paste0("fires_", spec_file_fires)))
    
  } else {
    
    if (lag_var != "all") {
      
      raster <- readFile(paste0(lag_var, ".tif"))
      lag_frame <- queryLaggedValues(fires, raster, lag_length, lag_var)
      
      lag_frame$date <- fires$date
      lag_frame$geometry <- fires$geometry
      st_geometry(lag_frame) <- "geometry"
      
      saveRDS(lag_frame, path(dir_cache, paste0("fires_lags_", lag_var, "_", spec_file_fires)))
      
    } else {
      
      message("Query lags for all variables (tmax, ppt, vs)")
      
      result <- NULL
      for (varname in all_vars) {
        
        message(sprintf("Query lags for %s...", varname))
        raster <- readFile(paste0(varname, ".tif"))
        lag_frame <- queryLaggedValues(fires, raster, lag_length, varname)
        result <- dplyr::bind_cols(lag_frame, result)
      }
      
      result$date <- fires$date
      result$geometry <- fires$geometry
      st_geometry(result) <- "geometry"
      
      saveRDS(result, path(dir_cache, paste0("fires_lags_all_", spec_file_fires)))
    }
  }
}