library(fs)
library(sf)
library(fmesher)
library(dplyr)
library(lubridate)
library(checkmate)
#-------------------------------------------------------------------------------
source(path(getwd(), "R", "utils", "utils_io.R"))
source(path(getwd(), "R", "utils", "utils_geocomp.R"))
#-------------------------------------------------------------------------------
#===============================================================================
#                             Data Handling
#===============================================================================


assembleIps <- function(file_cache, file_lags) {
  
  checkmate::assertFileExists(file_cache)
  checkmate::assertFileExists(file_lags)
  
  ips_cache <- readFile(file_cache) |>
    mutate(year = lubridate::year(date))
  
  ips_lags <- readFile(file_lags)
  
  checkmate::assert(nrow(ips_cache) == nrow(ips_lags))
  checkmate::assert(all(ips_cache$time == ips_lags$time))
  
  ips <- bind_cols(ips_cache,
                   st_drop_geometry(select(ips_lags, contains("_lag_"))))
  
  # TODO: integrate this step into cache.R
  ips_plain <- fmesher::fm_int(domain = list(geometry = mesh_spatial,
                                             time = mesh_temporal),
                               samplers = ca_mld)
  
  checkmate::assert(nrow(ips_plain) == nrow(ips))
  ips <- bind_cols(st_drop_geometry(select(ips_plain, setdiff(colnames(ips_plain), colnames(ips)))),
                   ips)
  
  return(ips)
}


assembleFires <- function(file_cache, file_lags) {
  
  checkmate::assertFileExists(file_cache)
  checkmate::assertFileExists(file_lags)
  
  fires_cache <- readFile(file_cache) |>
    filter(lubridate::year(date) %in% train_years) |>
    mutate(year = lubridate::year(date),
           doy = lubridate::yday(date),
           time = as.numeric(date))
  
  fires_lags <- readFile(file_lags) |>
    filter(lubridate::year(date) %in% train_years)
  
  checkmate::assert(nrow(fires_cache) == nrow(fires_lags))
  checkmate::assert(all(fires_cache$time == fires_lags$time))
  
  fires <- bind_cols(fires_cache,
                     st_drop_geometry(select(fires_lags, contains("_lag_"))))
  return(fires)
}

imputePredictionVariable <- function(sf_frame,varname, model) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertChoice(varname, c("tmax", "vs", "ppt"))
  checkmate::assertSubset(c("date", "geometry", varname), colnames(sf_frame))
  
  sf_frame <- readFile(file.choose())
  model_file <- "/home/mms1410/Documents/02_gl/calwildfire/assets/fits/tmax_2009-1w_mesh_mld_3_kron.rds"
  model <- readFile(model_file)
  
}


#'
#' @apram lag_files_list names list of lag frames. Names should correspond to variables
#'
#'
addLags <- function(sf_frame, lag_files_list) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertList(lag_files_list)
  checkmate::asserChoice()
  
  sf_frame <- readFile("ips_masked_2004-2006_mesh_mld_3.rds")
  
  sample_checks_row <- sample(seq(1, nrow(sf_frame)), 100)
  result <- sf_frame
  
  for (variable_name in names(lag_files_list)) {
    
    lags <- readFile(lag_files_list[[variable_name]])
    checkmate::assertSubset(c("geometry", "date"), colnames(lags))
    
    if (nrow(sf_frame) != nrow(lags)) {
      stop(sprintf("Cannot add lags %s since the number of rows differ from frame to append to\n
                   lag frame has %d rows and sf_frame has %d rows", lag_files_list[[variable_name]], nrow(lags), nrow(sf_frame)))
    }
    smpl1 <- sf_frame[sample_checks_row, c("geometry", "date")]
    smpl2 <- lags[sample_checks_row, c("geometry", "date")]
    if (!all(smpl1 == smpl2)) {
      stop(sprintf("Cannot add lags %s since dates and/or geometries do not match. Expected same order and values.", lag_files_list[[variable_name]]))
    }
    result <- bind_cols(result, st_drop_geometry(select(lags, -date)))
  }
  return(result)
}


createDataCache <- function(sf_frame) {
  
  checkmate::assertClass(sf_frame , "sf")
  checkmate::assert("geometry" %in% colnames(sf_frame))
  checkmate::assert(any(c("date", "time") %in% colnames(sf_frame)))
  
  if ("date" %in% colnames(sf_frame)) {
    sf_frame <- mutate(sf_frame, time = as.numeric(date))
  } else {
    sf_frame <- mutate(sf_frame, date = as.Date(time))
  }
  
  
  ecoz <- readFile("ecoz_mld.gpkg")
  region_lookup <- readFile("ecoz_mld_lookup.rds")
  crs_km <- getCalAlbersKm()
  
  message("Query covariates (this can take some time...)")
  sf_frame <- sf_frame |>
    mutate(month = lubridate::month(date),
           woy = lubridate::isoweek(date)) |>
    addEcozToSf(ecoz) |> 
    imputeEcoz(ecoz) |>
    left_join(region_lookup, by = "region") |>
    addRastToSfPoint("evi.tif", "evi") |> 
    addRastToSfPoint("lai.tif", "lai") |> 
    addRastToSfPoint("ppt.tif", "ppt") |>
    addRastToSfPoint("tmax.tif", "tmax") |>
    addRastToSfPoint("vs.tif", "vs") |>
    imputeRaster(c("tmax", "vs", "ppt", "lai", "evi")) |>
    addRoadDistance()
  message("Finished covariates query")
  
  return(sf_frame)
}

#===============================================================================
#                             Mesh
#===============================================================================
meshInfoPriorRange <- function(spatial_mesh) {
  
  checkmate::assertClass(spatial_mesh, "fm_mesh_2d")
  
  el <- getMeshEdgeLengths(spatial_mesh)
  
  info <- c(min(el), mean(el), median(el), max(el))
  
  info_string <- paste(c("min", "mean", "median", "max"), round(info, 2), collapse = "\n", sep = ": ")
  
  lower <- round(info, 2) * 3
  upper <- round(info, 2) * 5
  range_recommended <- paste(c("min", "mean", "median", "max"), paste(lower, "--", upper, sep = ""), sep = ": ", collapse = "\n")
  msg <- paste0("Suggested prior Range should be at least 3-5 times as large as 'typical edge length'. Edge info(in mesh units):\n", info_string,
                "\nThe recommended range should be >= than:\n", range_recommended)
  message(msg)
}


getMeshEdgeLengths <- function(mesh_spatial) {
  
  checkmate::assertClass(mesh_spatial, "fm_mesh_2d")
  
  triangles <- mesh_spatial$graph$tv
  edges <- rbind(triangles[, c(1, 2)],
                 triangles[, c(2, 3)],
                 triangles[, c(3, 1)])
  
  p1 <- mesh_spatial$loc[edges[, 1], 1:2]
  p2 <- mesh_spatial$loc[edges[, 2], 1:2]
  edge_lengths <- sqrt(rowSums((p1 - p2)^2))
  
  return(edge_lengths)
}


getMeshNodes <- function(spat_mesh) {
  
  checkmate::assertClass(spat_mesh, "fm_mesh_2d")
  
  locs <- as.data.frame(spat_mesh$loc)[c("V1", "V2")]
  crs <- fm_crs(spat_mesh)
  pts <- st_as_sf(x = locs,
                  coords = colnames(locs)[1:2],
                  crs  = fm_crs(spat_mesh))
  
  return(pts)
}

getMeshEdgeInfo <- function(mesh_spatial) {
  
  el <- getMeshEdgeLengths(mesh_spatial)
  
  edge_stats <- data.frame(Metric = c("Minimum", "Mean", "Median", "Maximum"),
                           Length = c(min(el), mean(el), median(el), max(el)))
}


maskMesh <- function(spat_mesh, mask) {
  
  checkmate::assertClass(spat_mesh, "fm_mesh_2d")
  checkmate::assert(inherits(mask, "sfc_POLYGON") || inherits(mask, "sf"))
  checkmate::assert(fm_crs(spat_mesh) == st_crs(mask))
  
  nodes <- getMeshNodes(spat_mesh)
  
  idx <- st_within(nodes, mask, sparse = FALSE) 
  
  return(list(masked = nodes[idx, ],
              non_masked  = nodes[!idx,],
              idx = idx))
}


getMeshConfig <- function(spat_mesh_name) {
  config <- readYaml("mesh")
  if (!spat_mesh_name %in% names(config))
    return(list())
  return(config[[spat_mesh_name]])
}

getMeshInfo <- function(spat_mesh, infoString = TRUE) {
  
  checkmate::assertClass(spat_mesh, "fm_mesh_2d")
  
  edges <- rbind(spat_mesh$graph$tv[, c(1, 2)],
                 spat_mesh$graph$tv[, c(2, 3)],
                 spat_mesh$graph$tv[, c(3, 1)])
  e <- nrow(unique(t(apply(edges, 1, sort))))
  v <- spat_mesh$n
  t <- nrow(spat_mesh$graph$tv)
  
  result <- c(v = v, e = e, t = t)
  if (!infoString)
    return(result)
  
  return(paste(c("verices", "edges", "triangles"), result, sep = ":", collapse = ", "))
}


getDateSeq <- function(year_start, year_end, by, add_end = TRUE) {
  
  checkmate::assertInteger(year_start)
  checkmate::assertInteger(year_end)
  checkmate::assert(year_start <= year_end)
  
  date_start <- lubridate::make_date(year_start, 1,1)
  date_end <- lubridate::make_date(year_end, 12, 31)
  
  dates_seq <- seq.Date(from = date_start, to = date_end, by = by)
  if (add_end) {
    if (dates_seq[length(dates_seq)] != date_end) {
      dates_seq <- c(dates_seq, date_end)
    }
  }
  return(dates_seq)
}



initTempMesh <- function(year_start, year_end, by, d = 2, add_end = TRUE) {
  
  checkmate::assertIntegerish(year_start)
  checkmate::assertIntegerish(year_end)
  checkmate::assert(year_start <= year_end)
  checkmate::assert(d %in% c(1,2))

  date_seq <- getDateSeq(year_start, year_end, by, add_end)
  return(fm_mesh_1d(as.numeric(date_seq), d = d))
}

getMeshDual <- function(mesh_spatial) {
  
  checkmate::assertClass(mesh_spatial, "fm_mesh_2d")
  
  return(INLAspacetime::mesh.dual(mesh_spatial, returnclass = "sf"))
}

getMeshTemporal <- function(by, start_year, end_year, d = 2) {
  
  checkmate::assertString(by)
  checkmate::assertIntegerish(start_year)
  checkmate::assertIntegerish(end_year)
  checkmate::assertChoice(d, c(1, 2))
  
  dates <- getDateSeq(start_year, end_year, by)
  return(fm_mesh_1d(loc = as.numeric(seq.Date(from = start_date, to = end_date, by = by, degree = d))))
}
#===============================================================================
# FROM  https://github.com/Koroxal/EMbru-code/blob/main/code_em_stage1.R



# gamma copula transformation
gamma.t <- function(x, a, b) {
  bru_forward_transformation(qgamma, x, a, b)
}
# uniform copula transformation
unif.t <- function(x, a, b) {
  bru_forward_transformation(qunif, x, min = a, max = b)
}
# log-gaussian copula transformation
loggaus.t <- function(x, m, s) {
  bru_forward_transformation(qlnorm, x, meanlog = m, sdlog = s)
}

# exponential copula transformation
exp.t <- function(x, e) {
  bru_forward_transformation(qexp, x, rate = e)
}

# inversions

# gamma copula transformation
gamma.t.inv <- function(x, a, b) {
  bru_inverse_transformation(pgamma, x, a, b)
}
# uniform copula transformation
unif.t.inv <- function(x, a, b) {
  bru_inverse_transformation(punif, x, min = a, max = b)
}
# log-gaussian copula transformation
loggaus.t.inv <- function(x, m, s) {
  bru_inverse_transformation(plnorm, x, meanlog = m, sdlog = s)
}

# exponential copula transformation
exp.t.inv <- function(x, e) {
  bru_inverse_transformation(pexp, x, rate = e)
}
##  Scale change

internal_to_natural <- function(param, link.functions, inverse = FALSE) {
  if (inverse) {
    values <- c(
      link.functions$mu.inv(param[1]),
      link.functions$K0.inv(param[2]),
      link.functions$w.inv(param[3]),
      link.functions$sig.inv(param[4])
    )
  } else {
    values <- c(
      link.functions$mu(param[1]),
      link.functions$K0(param[2]),
      link.functions$w(param[3]),
      link.functions$sig(param[4])
    )
  }
  if (inverse) {
    names(values) <- c("theta_mu", "theta_k0", "theta_w", "theta_sigma")
  } else {
    names(values) <- c("mu", "k0", "w", "sigma")
  }
  values
}
#===============================================================================



