library(fs)
library(here)
library(dplyr)
library(appeears)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
#-------------------------------------------------------------------------------
config <- readYaml("data")
settings <- readYaml("settings")

paths <- settings$paths
destination_dir <- dir_create(reduceYamlPath(paths$dir_raw))

log_file <- reduceYamlPath(paths$file_appeears_log)
checkmate::assertFileExists(log_file)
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
#-------------------------------------------------------------------------------
submitted <- read.table(log_file,
                    sep = "|",
                    header = TRUE,
                    strip.white = TRUE,
                    stringsAsFactors = FALSE) |>
  mutate(key = paste0(task, "_", subtask, "_", product, "_", layer))


if (length(unique(submitted$key)) < nrow(submitted)) {
  message("Found multiple submitted tasks with same key. Filter for newest versions...")
  submitted <- submitted |>
    group_by(key) |>
    slice_max(timestamp, n = 1) |>
    ungroup()
}

for (row in seq_along(submitted$key)) {
  
  task_frame <- submitted[row, ]
  id <- task_frame$task_id
  
  message("Check request ", id, "...")
  task_info <- appeears::rs_list_task(id, user)
  status <- task_info$status
  
  if (status == "pending") {
    message("  -Task ", id, " is still pending, check next log entry...")
  } else if (status == "processing") {
    message("  -Task ", id, "is being processed right now, check next log entry...")
  } else if (status == "done") {
    destination <- dir_create(path(destination_dir, task_frame$task))
    appeears::rs_transfer(task_id = id,
                  user = user,
                  path = destination,
                  verbose = TRUE)
  } else {
    message("  -For task ", id, " some unhandled status '", status, "' is encountered, go to next log entry...")
  }
}