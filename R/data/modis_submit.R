#-------------------------------------------------------------------------------
#                 APPEEARS CREDENTIALS NECESSARY
# For information on NASA appeears see for example:
#          https://appeears.earthdatacloud.nasa.gov/api/?r#introduction
#
# 
# This script submits a task to appeears where the data is first collected and then
# assembled for downloading. Depending on size this can take some time.
# After login one can check the submitted task and its id in the browser gui.
# Task id will be logged so data can be downloaded in a seperate scrip
# as soon as the data is available on server.
#-------------------------------------------------------------------------------
library(fs)
library(here)
library(logger)
library(dotenv)
library(appeears)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
#-------------------------------------------------------------------------------
settings <- readYaml("settings")
config <- readYaml("data")
paths <- settings$paths

ca_mld <- readFile("ca_mld.gpkg")
destination_dir <- reduceYamlPath(paths$dir_raw)
log_file <- reduceYamlPath(paths$file_appeears_log)
#-------------------------------------------------------------------------------
dotenv::load_dot_env()
checkmate::assert("APPEEARS_USERNAME" %in% names(Sys.getenv()),
                  "Expected to find 'APPEEARS_USER' in environment to login at appeears api")
checkmate::assert("APPEEARS_PWD" %in% names(Sys.getenv()),
                  "Expected to find 'APPEEARS_PWD' in environment to login at appeears")
user <- Sys.getenv()[["APPEEARS_USERNAME"]]
user_pwd <- Sys.getenv()[["APPEEARS_PWD"]]
if (user == "" || user_pwd == "") {
  stop("APPEEARS_USERNAME or APPEEARS_PWD not found in .env")
}
appeears::rs_set_key(user = user, password = user_pwd)
query_start <- paste0(settings$start_year, "-01", "-01")
query_end <- paste0(settings$end_year, "-12", "-31")
available_products <- rs_products()
#-------------------------------------------------------------------------------
write_task_log <- function(task_id, item, config_item, query_start, query_end, logfile) {
  entry <- data.frame(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    task_id   = task_id,
    task      = item,
    subtask   = paste0(item, "_", config_item$product),
    product   = config_item$product,
    layer     = config_item$layer,
    start     = query_start,
    end       = query_end,
    stringsAsFactors = FALSE
  )
  
  if (!file.exists(logfile)) {
    write.table(entry, logfile, sep = "|", row.names = FALSE, quote = FALSE)
  } else {
    write.table(entry, logfile, sep = "|", row.names = FALSE, quote = FALSE,
                append = TRUE, col.names = FALSE)
  }
}

for (item in names(config$modis)) {
  message("Setup Query for Item '", item, "' ...")
  
  config_item <- config$modis[[item]]
  checkmate::assert(all(c("product", "layer") %in% names(config_item)))
  
  available_layers <- rs_layers(config_item$product)
  checkmate::assert(config_item$layer %in% unlist(available_layers$Layer))
  
  query_frame <- data.frame(task = item,
                            subtask = paste0(item, "_", config_item$product),
                            product = config_item$product,
                            layer = config_item$layer,
                            start = query_start,
                            end = query_end)
  
  task <- rs_build_task(df = query_frame,
                        roi = ca_mld,
                        format = "geotiff")
  
  query_request <- rs_request(request = task,
                              user = user,
                              transfer = FALSE, ## ONLY SUBMIT JOB
                              verbose = TRUE)
  
  task_id <- query_request$get_task_id()
  timestamp <- Sys.Date()
 
  write_task_log(task_id, item, config_item, query_start, query_end, log_file)
  
  message("Logged ", item)
}
