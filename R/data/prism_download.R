library(rvest)
library(httr2)
library(stringr)
library(checkmate)
library(fs)
library(here)
library(terra)
library(sf)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
#-------------------------------------------------------------------------------
config <- readYaml("data")
settings <- readYaml("settings")
years <- settings$start_year:settings$end_year

prism_url <- config$prism$url
checkmate::assertString(prism_url)

prism_variables <- config$prism$variables
checkmate::assertSubset(prism_variables, c("tmax", "ppt", "vpdmax"))

ca_mld <- readFile("ca_mld.gpkg")
checkmate::assertClass(ca_mld, "sf")

destination_dir <- dir_create(reduceYamlPath(settings$paths$dir_raw))
#-------------------------------------------------------------------------------
page <-  read_html(prism_url)
folders_server <- page |>
  html_elements("a") |>
  html_attr("href")  |>
  str_subset("^[^/]+/$") |>
  str_subset(regex(paste0("^", prism_variables, collapse = "|")))

checkmate::assertTRUE(all(paste0(prism_variables, "/") %in% folders_server))

for (folder_variable in folders_server) {
  message("Query PRSIM folder for ", folder_variable, "...")
  url_prism_variable <- paste0(prism_url, folder_variable, "daily")
  page_prism_variable <- read_html(url_prism_variable)
  for (yr in years) {
    message("  - process year ", yr, "...")
    # download zip file (complete usa), crop to ca, save tif and delete zip
    url_prism_variable_year <- paste0(url_prism_variable,"/", yr)
    folder_prism_var_year <- path(destination_dir, folder_variable, yr)
    dir_create(folder_prism_var_year, recurse = TRUE)
    
    # get all zip files of geodata for this year
    names_zip_files <- read_html(url_prism_variable_year) |>
      html_elements("a") |>
      html_attr("href") |>
      str_subset(regex("\\.zip$", ignore_case = TRUE))
    
    for (zip_file_name in names_zip_files) {
      url_zip_file <- paste0(url_prism_variable_year, "/", zip_file_name)
      
      tmp_zip_file <- path(folder_prism_var_year, zip_file_name)
      
      # download
      request(url_zip_file) |>
        req_retry(max_tries = 3, max_seconds = 60, retry_on_failure = TRUE) |>
        req_perform(tmp_zip_file) 
      
      checkmate::assertFile(tmp_zip_file)
      name_tif_file <-  sub("zip", "tif", basename(tmp_zip_file))
      raster_file <- paste0("/vsizip/", # virtual filesystem to read zip
                           tmp_zip_file,   # zip file full path
                              "/",
                              name_tif_file)    # tif inside zip
      
      # prism source for complete usa only
      # transform crs of ca temporarily to that of usa raster
      # then crop and transform to desired crs
      raster_usa <- rast(raster_file)
      raster_ca_mld <- raster_usa |>
        crop(st_transform(ca_mld, crs(raster_usa))) |>
        mask(st_transform(ca_mld, crs(raster_usa))) |>
        project(st_crs(ca_mld)$wkt)
      
      writeRaster(raster_ca_mld, path(folder_prism_var_year, name_tif_file), overwrite = TRUE)
      file_delete(tmp_zip_file)
      message("    - completed raster ", name_tif_file)
    }
    message("  - finished processing for year ", yr)
  }
  message("**** Finished downloading ", folder_variable, " ****")
}