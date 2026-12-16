library(fs)
library(here)
library(checkmate)
library(sf)
library(terra)
library(dplyr)
library(tidyr)
library(data.table)
library(rnaturalearth)
library(future.apply)
library(progressr)
library(purrr)
library(FNN)
library(lubridate)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
#-------------------------------------------------------------------------------


findDates <- function(query_dates, reference_dates, backward_only = FALSE,  ties = c("earlier", "later")) {
  
  checkmate::assertClass(query_dates, "Date")
  checkmate::assertClass(reference_dates, "Date")
  
  ies <- match.arg(ties)
  
  query_dates <- lubridate::as_date(query_dates)
  ref_dates_sorted <- sort(unique(as_date(reference_dates)))
  
  if (backward_only) {
    idx <- findInterval(query_dates, ref_dates_sorted)
    result <- as_date(rep(NA, length(query_dates)))
    valid <- idx > 0L
    result[valid] <- ref_dates_sorted[idx[valid]]
    return(result)
  }
  
  # bidirectional nearest date
  idx <- findInterval(query_dates, ref_dates_sorted)
  
  idx_lo <- pmax(idx, 1L)
  idx_hi <- pmin(idx + 1L, length(ref_dates_sorted))
  
  d_lo <- abs(query_dates - ref_dates_sorted[idx_lo])
  d_hi <- abs(query_dates - ref_dates_sorted[idx_hi])
  
  take_hi <- d_hi < d_lo | (d_hi == d_lo & ties == "later")
  
  result_idx <- ifelse(take_hi, idx_hi, idx_lo)
  return(ref_dates_sorted[result_idx])
}



queryNearestRasterValue <- function(sf_frame, raster, max_dist = Inf, temporal_match_strict = TRUE, threads = 4L) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertClass(raster, "SpatRaster")
  checkmate::assertSubset(c("geometry", "date"), colnames(sf_frame))
  checkmate::assertClass(sf_frame$date, "Date")
  checkmate::assertFlag(temporal_match_strict)
  
  r_crs <- terra::crs(raster)
  if (sf::st_crs(sf_frame) != sf::st_crs(r_crs)) {
    sf_frame <- sf::st_transform(sf_frame, r_crs)
  }
  
  xy   <- sf::st_coordinates(sf_frame)[, 1:2, drop = FALSE]
  n    <- nrow(xy)
  nlyr <- terra::nlyr(raster)
  
  layer_dates <- terra::time(raster)
  if (is.null(layer_dates)) {
    stop("Raster has no time attribute (terra::time(raster) is NULL).")
  }
  layer_dates <- as.Date(layer_dates)
  
  # temporal matching: latest layer on or before each date
  lyr_date <- findDates(sf_frame$date, layer_dates, backward_only = TRUE)
  if (anyNA(lyr_date)) {
    if (temporal_match_strict) {
      stop(sum(is.na(lyr_date)), " points precede the first raster layer (",
           format(min(layer_dates)), "); set temporal_match_strict = FALSE to use the first layer.")
    }
    lyr_date[is.na(lyr_date)] <- min(layer_dates)
  }
  lyr_idx <- match(lyr_date, layer_dates)
  groups  <- split(seq_len(n), factor(lyr_idx, levels = seq_len(nlyr)))
  
  old_opt <- terra::terraOptions(threads = threads)
  on.exit(terra::terraOptions(threads = old_opt$threads), add = TRUE)
  
  ref      <- raster[[1L]]                      # all layers share one grid
  cell_own <- terra::cellFromXY(ref, xy)        # NA outside extent
  result   <- rep(NA_real_, n)
  
  pb <- txtProgressBar(min = 0, max = nlyr, style = 3, file = stderr())
  on.exit(close(pb), add = TRUE)
  
  
  # fallback map: nearest valid cell for every point, for one valid-cell set
  cache_valid <- NULL
  cache_cell  <- NULL
  cache_dist  <- NULL
  
  for (r in seq_len(nlyr)) {
    idx <- groups[[r]]
    if (length(idx)) {
      vals <- terra::values(raster[[r]], mat = FALSE)
      v    <- vals[cell_own[idx]]
      miss <- which(is.na(v))
      
      if (length(miss)) {
        valid_r <- which(!is.na(vals))
        if (length(valid_r)) {
          if (!identical(valid_r, cache_valid)) {
            nn <- FNN::get.knnx(terra::xyFromCell(ref, valid_r), xy, k = 1L)
            cache_valid <- valid_r
            cache_cell  <- valid_r[nn$nn.index[, 1L]]
            cache_dist  <- nn$nn.dist[, 1L]
          }
          pts <- idx[miss]
          ok  <- cache_dist[pts] <= max_dist
          v[miss[ok]] <- vals[cache_cell[pts[ok]]]
        }
      }
      result[idx] <- v
    }
    setTxtProgressBar(pb, r)
  }
  return(result)
}
#===============================================================================

#' California Albers Projection with units in km
#'
#'
getCalAlbersKm <- function() {
  return(sf::st_crs("+proj=aea +lat_0=0 +lon_0=-120 +lat_1=34 +lat_2=40.5 +x_0=0 +y_0=-4000000 +datum=NAD83 +units=km +no_defs"))
}


#' Wrap st_within to logical vector instead of indices
#'
#' @param x: sf object
#' @param y: sf obje
#'
#'
stWithinLogical <- function(x, y) {
  
  checkmate::assert(any(inherits(x, c("sf", "sfc"))))
  checkmate::assert(any(inherits(y, c("sf", "sfc"))))
  
  return(lengths(st_within(x, y)) > 0)
}




#' Query raster values at given locations
#'
#' Read coordinates of point geometries from raster and if date column exists,
#' extract values only for those specific dates.
queryRaster <- function(sf_frame, raster, threads = 4L) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertClass(raster, "SpatRaster")
  checkmate::assertSubset(c("geometry", "date"), colnames(sf_frame))
  checkmate::assertClass(sf_frame$date, "Date")
  
  message(sprintf("Query raster %s...", basename(terra::sources(raster))))
  
  if (st_crs(sf_frame) != st_crs(crs(raster))) {
    message("Adjust crs...")
    sf_frame <- st_transform(sf_frame, st_crs(crs(raster)))
  }
  
  pts <- st_geometry(sf_frame)
  pts_vect <- vect(pts)
  
  layer_dates <- matchRasterDates(sf_frame$date, as.Date(names(raster)))
  checkmate::assertClass(layer_dates, "Date")
  stopifnot(length(layer_dates) == nrow(sf_frame), !anyNA(layer_dates))
  
  old_opt <- terraOptions(threads = threads)
  on.exit(terraOptions(threads = old_opt$threads), add = TRUE)
  
  unique_layers <- unique(layer_dates)
  n_lyr <- length(unique_layers)
  
  message("Query ", n_lyr, " layers in ", basename(sources(raster)), " (terra threads = ", threads, ")...")
  
  pb <- txtProgressBar(min = 0, max = n_lyr, style = 3, file = stderr())
  on.exit(close(pb), add = TRUE)
  
  # chunked multi-layer extract so we can update the progress bar
  chunk_size <- max(1L, ceiling(n_lyr / 20L))   # ~20 progress updates
  chunks <- split(unique_layers, ceiling(seq_along(unique_layers) / chunk_size))
  
  result_queries <- rep(NA_real_, length(pts))
  col_map <- match(layer_dates, unique_layers)
  
  done <- 0L
  for (ch in chunks) {
    r_sub <- raster[[as.character(ch)]]
    extracted <- terra::extract(r_sub, pts_vect, ID = FALSE)
    
    for (j in seq_along(ch)) {
      global_j <- match(ch[j], unique_layers)
      rows <- which(col_map == global_j)
      result_queries[rows] <- extracted[rows, j]
    }
    
    done <- done + length(ch)
    setTxtProgressBar(pb, done)
  }
  
  message("Queried ", basename(sources(raster)))
  return(result_queries)
}



#' Get a Data.Frame with lagged values for each row in input frame
#'
#' @param sf_frame Simple Feature data frame
#' @param raster Spat raster with values to query. Time and name should be dates.
#' @param lag_days Number of days for lags to query
#' @param colname_prefix A string of an optional prefix to add, say tmax_lag_1 instead of lag_1 for prefix 'tmax_' ('_' explicit)
#'
queryLaggedValues <- function(sf_frame, raster, lag_days = 7L, varname) {
  
  checkmate::assert(all(c("geometry", "date") %in% colnames(sf_frame)))
  
  pts_vect <- vect(st_transform(sf_frame, crs(raster)))
  dates_query <- sf_frame$date
  raster_dates <- terra::time(raster)
  
  lag_cols <- paste0("lag_", seq(from = lag_days, to = 1L))
  result <- matrix(NA_real_, nrow = nrow(sf_frame), ncol = lag_days, dimnames = list(NULL, lag_cols))
  valid_rows <- which(!is.na(dates_query)) # some lags may past data window
  groups <- split(valid_rows, as.character(dates_query[valid_rows]))
  
  message(sprintf("Query lags (%d days), for %d observations in %s with %d groups",
                  lag_days, nrow(sf_frame), basename(terra::sources(raster)), length(groups)))
  
  pb <- txtProgressBar(min = 0, max = length(groups), style = 3)
  on.exit(close(pb), add = TRUE)
  
  for (step in seq_along(groups)) {
    date_string <- names(groups)[[step]]
    idx <- groups[[step]]
    date_query <- as.Date(date_string)
    target_dates <- seq.Date(from = date_query - lag_days, to = date_query - 1L, by = "day")
    
    col_idx <- match(target_dates, raster_dates)
    has_col <- !is.na(col_idx)
    if (any(has_col)) {
      vals <- terra::extract(raster[[col_idx[has_col]]], pts_vect[idx], ID = FALSE)
      result[idx, has_col] <- as.matrix(vals)
    }
    
    setTxtProgressBar(pb, step)
  }
  result <- as.data.frame(result)
  colnames(result) <-  paste0(varname, "_", colnames(result))

  return(result)
}



imputeRaster <- function(data, vars) {
  
  for (var in vars) {
    na_idx <- which(is.na(data[[var]]))
    if (length(na_idx) == 0) next
    
    vals <- queryNearestRasterValue(data[na_idx, c("date", "geometry")], readFile(paste0(var, ".tif")))
    data[[var]][na_idx] <- vals
  }
  return(data)
}


imputeEcoz <- function(sf_frame, ecoz) {
  
  checkmate::assertClass(sf_frame ,"sf")
  checkmate::assertClass(ecoz, "sf")
  checkmate::assert(all(c("region", "geometry") %in% colnames(sf_frame)))
  
  na_frame <- filter(sf_frame, is.na(region))
  message(sprintf("Impute %d NA values for Ecozones (%d distinct locations)...",
                  nrow(na_frame), nrow(distinct(na_frame, geometry, .keep.all = TRUE))))
  query_points <- na_frame |>
    pull(geometry)
  
  idx_nearest <- st_nearest_feature(st_transform(query_points, st_crs(ecoz)), ecoz)
  to_impute <- ecoz$region[idx_nearest]
  
  return(mutate(sf_frame, region = replace(region, is.na(region), to_impute)))
}

#' Add raster values to sf frame of point locations
#'
#' Read coordinates of point geometries and add values from raster.
#' If there is a date column in sf_frame only raster values for specific dates are added.
#'
#' @param sf_frame sf frame with point geometry and optionally a date column
#' @param raster_name the name of raster file that will be loaded
#' @param colname the new columnname of raster values 
#'
addRastToSfPoint <- function(sf_frame, raster_name, colname) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assert("date" %in% colnames(sf_frame))
  checkmate::assertCharacter(colname)
  checkmate::assert(all(st_geometry_type(sf_frame) == "POINT"))
  
  raster <- readFile(raster_name)
  
  if (st_crs(sf_frame) != st_crs(raster)) {
    query_frame <- st_transform(sf_frame, st_crs(raster))
    values <- queryRaster(query_frame, raster)
  } else {
    values <- queryRaster(sf_frame, raster)
  }
  checkmate::assert(length(values) == nrow(sf_frame))
  return(dplyr::mutate(sf_frame, !!colname := values))
}




#' return raster resolution in km
#'
#' @param raster SpatRaster
#'
.getResKm <- function(raster) {
  checkmate::assertClass(raster, "SpatRaster")
  
  st_crs <- sf::st_crs(raster)
  crs_units <- st_crs$units
  res_raster <- res(raster)[1]
  if (sf::st_is_longlat(st_crs)) {
    res_km <- res_raster * 111.32
  } else{
    if (crs_units == "metre" || crs_units == "m") {
      ## m to km
      res_km <- res_raster / 1000
    } else {
      stop(paste0("Unknown/not implemented crs units ", crs_units))
    }
  }
  return(res_km)
}


#' Downsample a raster in spatial or temporal dimension 
#'
#' @param raster Raster (SpatRaster)
#' @param tmp_res temporal resolution (unit in days)
#' @param spat_res spatial resolution (unit in km)
#' @param func_tmp aggregation function applied to rasters between consecutive dates to maintain . If NULL
#' no aggregation is performed (intermediate rasters are dropped).
#' @param func_spat aggregation function applied to pixels within spat_res. Defaults to mean when a spatial resolution
#' is given.
#'
aggSpatTemp <- function(raster, tmp_res = NULL, spat_res = NULL, func_tmp = NULL, func_spat = NULL) {
  
  ## checks
  checkmate::assertClass(raster, "SpatRaster", null.ok = TRUE)
  checkmate::assertIntegerish(tmp_res, null.ok = TRUE)
  checkmate::assertNumeric(spat_res, null.ok = TRUE)
  checkmate::assertFunction(func_tmp, null.ok = TRUE)
  checkmate::assertFunction(func_spat, null.ok = TRUE)
  
  raster_agg <- raster
  if (!is.null(tmp_res)) {
    checkmate::assert(has.time(raster))
    source_dates <- time(raster)
    source_dates <- sort(source_dates)
    checkmate::assertDate(source_dates)
  }
  
  ## defaults
  if (!is.null(spat_res)) {
    if (is.null(func_spat))
      func_spat <- "mean"
  }
  if (!is.null(tmp_res)) {
    if (is.null(func_tmp))
      func_tmp <- "mean"
  }
  
  ## spatial aggregation
  spat_res_source <- .getResKm(raster)
  if (!is.null(spat_res) && (spat_res_source < spat_res)) {
    agg_fact <- round(spat_res / spat_res_source) # number of cells in each direction
    if (agg_fact == 1) {
      warning(sprintf("Source grid has %s spatial resolution and target resolution is %s yielding aggregation factor of 1,
                      skipped spatial aggregation.", spat_res_source, spat_res))
    } else {
      raster_agg <- terra::aggregate(raster_agg, fact = agg_fact, fun = func_spat, na.rm = TRUE) 
    }
  }
  
  ## temporal aggregation
  tmp_res_source <- as.numeric(min(diff(time(raster))))
  if ((!is.null(tmp_res)) && (tmp_res_source < tmp_res)) {
    chunk_breaks <- seq(min(source_dates), max(source_dates) + tmp_res,
                        by = paste(tmp_res, "days"))
    chunk_idx <- as.numeric(cut(source_dates, breaks = chunk_breaks))
    raster_agg <- terra::tapp(raster_agg, index = chunk_idx, fun = func_tmp)
    
    dates_agg <- seq(min(source_dates), by = paste(tmp_res, "days"), 
                     length.out = terra::nlyr(raster_agg))
    terra::time(raster_agg) <- dates_agg
    names(raster_agg) <- dates_agg
  }
  return(raster_agg)
}



#' Compute nearest euclidean distance between sf points and sf features
#'
#' @param points Spatial Points for distance computation
#' @param feature The feature to which distance is computed
#'
#'
getNearestDistance <- function(points, feature) {
  
  checkmate::assertClass(points, "sfc_POINT")
  checkmate::assertClass(feature, "sf")
  
  nearest_feature <- st_nearest_feature(points, feature)
  
  checkmate::assert(length(nearest_feature) == length(points))
  nearest_distance <- as.numeric(st_distance(points, feature[nearest_feature, ], by_element = TRUE))
  
  return(nearest_distance)
}


#' Compute euclidean distance to roads dataset
#'
#'
getRoadDistance <- function(sf_frame) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertClass(st_geometry(sf_frame), "sfc_POINT")
  
  roads <- readFile("roads.gpkg") |>
    st_make_valid()
  
  if (st_crs(roads) != st_crs(sf_frame)) {
    roads <- st_transform(roads, st_crs(sf_frame))
  }
  
  distance <- getNearestDistance(st_geometry(sf_frame), roads)

  return(distance)
}


addRoadDistance <- function(sf_frame) {
  
  message("Compute road distance...")
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertClass(st_geometry(sf_frame), "sfc_POINT")
  
  distance <- getRoadDistance(sf_frame) / 1000 # km
  
  message("Finished road distance computation")
  return(dplyr::mutate(sf_frame, distance_road = distance))
}


getCoastDistance <- function(sf_frame) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertClass(st_geometry(sf_frame), "sfc_POINT")
  
  coastline <- readFile("coastline.gpkg")
  if (st_crs(sf_frame) != st_crs(coastline)) {
    coastline <- st_transform(coastline, st_crs(sf_frame))
  }
  
  distance <- getNearestDistance(st_geometry(sf_frame), coastline)
  message("Queried coast distance")
  return(distance)
}

addCoastDistance <- function(sf_frame) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertClass(st_geometry(sf_frame), "sfc_POINT")
  
  
  distance <- getCoastDistance(sf_frame) / 1000 # Km
  return(dplyr::mutate(sf_frame, distance_coast = distance ))
}




cropToLargestPoly <- function(sf_frame, n_largest = 1) {
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assert("geometry" %in% colnames(sf_frame))
  
  return(sf_frame |>
    st_cast("POLYGON", warn = FALSE) |>
    mutate(area = st_area(geometry)) |>
    slice_max(area, n = n_largest, with_ties = FALSE) |>
    st_set_geometry("geometry") |>
    select(geometry))
}


addEcozToSf <- function(sf_frame, ecoz) {
  
  checkmate::assertClass(sf_frame, "sf")
  message("Add Ecozones to data...")
  
  ecoz <- ecoz |>
    st_transform(st_crs(sf_frame)) 
  
  result <- st_join(sf_frame, ecoz["region"], join = st_intersects, left = TRUE)

  message("joined ecoz to data")
  return(result)
}


getMainlandMask <- function() {
  mex <- rnaturalearth::ne_countries(type = "countries", country = "Mexico", scale = 110) |>
    select(geometry) |>
    cropToLargestPoly()
  usa <- rnaturalearth::ne_countries(type = "countries", country = "United States of America", scale = 110) |>
    select(geometry) |>
    cropToLargestPoly()
  
  return(st_union(rbind(mex, usa)))
}

#' Match the raster dates to the nearest query date
#'
#' If there is no exact match of query date in raster dates select the date
#' that is nearest in absolute value.
#' 
#' @param query_dates vector of Dates to be queried
#' @param raster_dates vector of raster dates (by construction the name of layers typically)
#' @param return_idx if TRUE return index in of raster_dates, otw. return date. By default TRUE
#'
matchRasterDates <- function(query_dates, raster_dates, return_idx = FALSE) {
  
  checkmate::assertClass(query_dates, "Date")
  checkmate::assertClass(raster_dates, "Date")
  
  idx <- sapply(query_dates, function(dt) which.min(abs(raster_dates - dt)))
  if (return_idx) {
    return(idx)
  } else {
    return(raster_dates[idx])
  }
}

getAdjGraph <- function(sf_poly) {
  
  checkmate::assertClass(sf_poly, "sf")
  checkmate::assertClass(st_geometry(sf_poly), "sfc_MULTIPOLYGON")
  checkmate::assert(ncol(sf_poly) == 2)
  
  neighbourhood <- spdep::poly2nb(sf_poly, queen = TRUE)
  adj_graph <- as(spdep::nb2mat(neighbourhood, style = "B", zero.policy = TRUE), "dgCMatrix")
  
  return(adj_graph)
}
