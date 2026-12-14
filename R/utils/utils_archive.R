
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




queryLaggedPoints <- function(sf_frame, varname, lag_days, threads = 4L, batch_size = 64L) {
  
  sf_frame <- readFile("calfire.gpkg")
  varname <- "tmax"
  threads <- 4
  batch_size <- 64
  lag_days <- 7
  
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assertChoice(varname, c("tmax", "vpdmax", "vs", "ppt"))
  checkmate::assertIntegerish(lag_days, lower = 1L)
  checkmate::assertSubset(c("geometry", "date"), colnames(sf_frame))
  
  raster <- readFile(paste0(varname, ".tif"))
  
  dates_current <- as.Date(sf_frame$date)
  n <- nrow(sf_frame)
  
  
  long <- data.table(id  = rep(seq_len(n), each = lag_days),
                     lag = rep(seq_len(lag_days), times = n))
  long[, lag_date := dates_current[id] - lag]
  long[, lag_name := paste0(varname, "_lag_", lag)]
  
  raster_dates <- as.Date(names(raster))
  long[, layer_idx := match(lag_date, raster_dates)]
  
  checkmate::assert(!any(is.na(long$layer_idx)))
  
  pts_vect <- vect(st_geometry(sf_frame))
  
  old_opt <- terraOptions(threads = threads)
  on.exit(terraOptions(threads = old_opt$threads), add = TRUE)
  
  needed <- sort(unique(long$layer_idx[!is.na(long$layer_idx)]))
  long[, value := NA_real_]
  
  batches <- split(needed, ceiling(seq_along(needed) / batch_size))
  n_batches <- length(batches)
  
  message("Extracting ", length(needed), " layers in ", n_batches, " batch(es) for ", varname, "...")
  pb <- txtProgressBar(min = 0, max = n_batches, style = 3, file = stderr())
  on.exit(close(pb), add = TRUE)
  
  idx_batch_na <- integer(0)
  for (idx_batch in seq_len(n_batches)) {
    
    lyrs <- batches[[idx_batch]]
    pts_needed <- long[layer_idx %chin% lyrs, unique(id)]
    pts_query <- pts_vect[pts_needed]
    raster_query <- raster[[lyrs]]
    
    # col = date, ncol = batch size
    mat <- terra::extract(raster_query, pts_query, ID = FALSE)
    na_idx <- which(is.na(as.matrix(mat)), arr.ind = TRUE)
    
    if (any(is.na(mat))) {
      message(sprintf("Batch %d contains %d NA values, impute nearest values...", idx_batch, sum(is.na(mat))))
      idx_batch_na <- c(idx_batch_na, idx_batch)
      
      na_rows <- which(is.na(mat), arr.ind = TRUE)
      sf_impute <- st_sf(id_row       = pts_needed[na_rows[, "row"]],
                         date         = as.Date(names(raster)[lyrs[na_rows[, "col"]]]),
                         geometry     = st_geometry(st_as_sf(pts_query[na_rows[, "row"]])),
                         crs          = st_crs(pts_query))
      
      imputed_values <- queryNearestRasterValue(sf_impute, raster_query)
      message("Finished Imputation....")
      mat[na_idx] <- imputed_values
    }
    
    lyr_dt <- data.table(layer_idx = lyrs, local_col = seq_along(lyrs))
    
    rows <- long[id %in% pts_needed & layer_idx %in% lyrs, .(rowid = .I, id, layer_idx)]
    rows[lyr_dt, local_col := i.local_col, on = "layer_idx"]
    rows[, pt_local := match(id, pts_needed)]
    
    set(long, i = rows$rowid, j = "value", value = mat[cbind(rows$pt_local, rows$local_col)])
    setTxtProgressBar(pb, idx_batch)
  }
  message("Finished Batch-extraction...")
  
  result <- dcast(long, id ~ lag_name, value.var = "value")
  setorder(result, id)
  result[, id := NULL]
  setcolorder(result, paste0("lag_", seq_len(lag_days)))
  
  return(as.data.frame(result))
}



getNearestDate <- function(query_dates, raster_dates, time_distance) {
  
  checkmate::assertChoice(time_distance, c("absolute", "look_behind"))
  checkmate::assertClass(query_dates, "Date")
  checkmate::assertClass(raster_dates, "Date")
  
  raster_dates_sorted <- sort(unique(raster_dates))
  
  if (time_distance == "absolute") {
    # get the date which is closest in either past or future
    idx <- findInterval(query_dates, raster_dates_sorted)
    
    idx_lo <- pmax(idx, 1L)
    idx_hi <- pmin(idx + 1L, length(raster_dates_sorted))
    
    d_lo <- abs(query_dates - raster_dates_sorted[idx_lo])
    d_hi <- abs(query_dates - raster_dates_sorted[idx_hi])
    
    return(raster_dates_sorted[result_idx])
    
  } else if (time_distance == "look_behind") {
    # get the date which is closest in past
    
    idx <- findInterval(query_dates, raster_dates_sorted)
    result <- as.Date(rep(NA, length(query_dates)))
    valid <- idx > 0L
    result[valid] <- raster_dates_sorted[idx[valid]]
    return(result)
  }
}

extractSpatNearest <- function(points, raster, max_dist = 5000) {
  
  checkmate::assertClass(points, "sfc_POINT")
  checkmate::assertClass(raster, "SpatRaster")
  stopifnot(nlyr(raster) == 1L)
  
  xy <- st_coordinates(points)[, 1:2, drop = FALSE]
  n <- nrow(xy)
  
  # read values once
  all_vals <- values(raster, mat = FALSE)
  
  cells <- cellFromXY(raster, xy)
  vals  <- all_vals[cells]
  
  na_idx <- which(is.na(vals))
  if (length(na_idx) == 0L) return(vals)
  
  valid_cells <- which(!is.na(all_vals))
  if (length(valid_cells) == 0L) return(rep(NA_real_, n))
  
  valid_xy <- xyFromCell(raster, valid_cells)
  
  # nearest neighbour only for the NA points
  nn <- FNN::get.knnx(valid_xy, xy[na_idx, , drop = FALSE], k = 1L)
  
  out <- vals
  ok  <- nn$nn.dist[, 1L] <= max_dist
  if (any(ok)) {
    nearest_cells <- valid_cells[nn$nn.index[ok, 1L]]
    out[na_idx[ok]] <- all_vals[nearest_cells]
  }
  return(out)
}



addRastToTbl <- function(dtbl, crs_dtbl, raster_name, colname) {
  
  
  if ("date" %in% colnames(dtbl)) {
    sf_frame <- st_as_sf(dtbl[, .(x,y, date)], coords = c("x", "y"), crs = crs_dtbl)
  } else{
    sf_frame <- st_as_sf(dtbl[, .(x,y)], coords = c("x", "y"), crs = crs_dtbl)
  }
  
  raster <- readFile(raster_name)
  values <- queryRaster(sf_frame, raster)
  
  checkmate::assert(length(values) == nrow(dtbl))
  dtbl[, (colname) := values]
  
  return(dtbl)
}

addCoastDistanceTbl <- function(dtbl, crs_dtbl, colname = "distance_coast") {
  
  checkmate::assertDataTable(dtbl)
  checkmate::assert(all(c("x", "y") %in% colnames(dtbl)))
  
  sf_frame <- st_as_sf(dtbl[, .(x, y)], coords = c("x", "y"), crs = crs_dtbl)
  values <- getCoastDistance(sf_frame) / 1000
  
  checkmate::assert(length(values) == nrow(dtbl))
  data.table::set(dtbl, j = colname, value = values)
  return(dtbl)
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



addEcozTbl <- function(dtbl, crs_dtbl, ecoz) {
  
  checkmate::assertClass(dtbl, "data.table")
  checkmate::assert(all(c("x", "y") %in% colnames(dtbl)))
  checkmate::assertClass(crs_dtbl, "crs")
  
  sf_frame <- st_as_sf(dtbl[, .(x, y)], coords = c("x", "y"), crs = crs_dtbl)
  sf_frame <- addEcozToSf(sf_frame, ecoz) |>
    filter(!is.na(region))
  
  checkmate::assert(nrow(dtbl) == nrow(sf_frame))
  dtbl[, region := sf_frame$region]
  
  return(dtbl)
}




#'
#'
#'
#'
queryLaggedFires <- function(fires, spat_rad, lag_days) {
  
  checkmate::assertClass(fires, "sf")
  checkmate::assertNumeric(spat_rad)
  checkmate::assertIntegerish(lag_days)
  
  fires <- mutate(fires, id = row_number()) |>
    arrange(date)
  
  dates <- fires$date
  
  inside_radius <- st_is_within_distance(fires, fires, dist = spat_rad, sparse = TRUE)
  
  neighbour_counts <- integer(nrow(fires))
  
  for (idx_obs in seq_len(nrow(fires))) {
    
    cand <- inside_radius[[idx_obs]]
    cand <- cand[cand != idx_obs]
    
    if (length(cand) == 0) next # leave at zero count
    
    in_window <- dates[cand] > (dates[idx_obs] - days(lag_days)) &
      dates[cand] <  dates[idx_obs]
    neighbour_counts[idx_obs] <- sum(in_window)
  }
  
  return(neighbour_counts)
}



cacheData <- function(dir_cache, what, sf_frame, custom_suffix = NULL, train = TRUE, filename = NULL) {
  
  checkmate::assertDirectoryExists(dir_cache)
  
  if (!is.null(filename)) {
    checkmate::assertFileExists(path(dir_cache, filename))  
    return(readFile(path(dir_cache, filename)))
  } 
  
  checkmate::assertChoice(what, c("fires", "ips"))
  checkmate::assertClass(sf_frame, "sf")
  checkmate::assert("geometry" %in% colnames(sf_frame))
  checkmate::assert(any(c("date", "time") %in% colnames(sf_frame)))
  checkmate::assertString(custom_suffix, null.ok = TRUE)
  checkmate::assertLogical(train)
  
  if ("date" %in% colnames(sf_frame)) {
    sf_frame <- mutate(sf_frame, time = as.numeric(date))
  } else {
    sf_frame <- mutate(sf_frame, date = as.Date(time))
  }
  
  filename <- path(dir_cache, paste0(what, "_",
                                     ifelse(train, "train", "test"),
                                     ifelse(!is.null(custom_suffix), paste0("_", custom_suffix), ""),
                                     ".gpkg"))
  
  message(sprintf("\n*********************************\nCreate data cache at:\n%s \n*********************************", filename))
  
  ecoz <- readFile("ecoz_mld.gpkg")
  region_lookup <- readFile("ecoz_mld_lookup.rds")
  crs_km <- getCalAlbersKm()
  
  sf_frame <- sf_frame |>
    mutate(month = lubridate::month(date),
           woy = lubridate::isoweek(date)) |>
    addEcozToSf(ecoz) |> 
    imputeEcoz(ecoz) |>
    left_join(region_lookup, by = "region")
  
  message("**** Add covariates (this may take some time)... ****")
  
  sf_frame <- sf_frame |>
    addRastToSfPoint("evi.tif", "evi") |> 
    addRastToSfPoint("lai.tif", "lai") |> 
    addRastToSfPoint("ppt.tif", "ppt") |>
    addRastToSfPoint("tmax.tif", "tmax") |>
    addRastToSfPoint("vs.tif", "vs") |>
    imputeRaster(c("tmax", "vs", "ppt", "lai", "evi")) |>
    addRoadDistance()
  
  st_write(sf_frame, filename, append = FALSE)
  return(sf_frame)
}
