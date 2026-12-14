library(here)
library(sf)
library(lubridate)
library(fmesher)
library(dplyr)
library(ggplot2)
library(fs)
#-------------------------------------------------------------------------------
source(path(here(), "R", "utils", "utils_io.R"))
source(path(here(), "R", "utils", "utils_analysis.R"))
source(path(here(), "R", "utils", "utils_geocomp.R"))
source(path(here(), "R", "plots", "defaults.R"))
#-------------------------------------------------------------------------------
set.seed(123)

crs_km <- getCalAlbersKm()
ca_mld <- readFile("ca_mld.gpkg") |>
  st_transform(crs_km)

settings <- readYaml("settings")
paths <- settings[["paths"]]

fires <- readFile("calfire.gpkg") |>
  filter(year(date) %in% seq(from = settings$start_train, to = settings$end_train)) |>
  st_transform(crs_km)

destination_dir_mesh <- dir_create(reduceYamlPath(paths$dir_mesh))
destination_dir_plot <- dir_create(reduceYamlPath(paths$dir_plots))
saveMesh <- function(mesh, name)  saveRDS(mesh, path(destination_dir_mesh, paste0(name, ".rds")))
savePlot <- function(filename) ggsave(filename = path(destination_dir_plot, filename), plot = get_last_plot())
#===============================================================================
#                             Buffered Meshes
#===============================================================================
ca_simple <- ca_mld |> 
  st_simplify(dTolerance = 5, preserveTopology = TRUE) 

bndry_buffer <- fm_extensions(ca_simple,
                     convex = c(80, 200),
                     resolution = c(40, 55),
                     crs  = crs_km)
#-------------------------------------------------------------------------------
mesh_bfr_1 <- fm_mesh_2d(boundary = bndry_buffer[[1]],
                         ext = bndry_buffer[[2]],
                         crs = crs_km,
                         max.edge = c(150, 200),
                         offset  = c(100, 400),
                         max.n.strict = 200)
plot(mesh_bfr_1)
savePlot("mesh_bfr_1.png")
saveMesh(mesh_bfr_1, "mesh_brf_1")
#-------------------------------------------------------------------------------
mesh_bfr_2 <- fm_mesh_2d(boundary = bndry_buffer[[1]],
                         ext = bndry_buffer[[2]],
                         crs = crs_km,
                         max.edge = c(100, 150),
                         offset  = c(100, 400))
plot(mesh_bfr_2)
savePlot("mesh_bfr_2.png")
saveMesh(mesh_bfr_2, "mesh_brf_2")
#-------------------------------------------------------------------------------
mesh_bfr_3 <- fm_mesh_2d(boundary = bndry_buffer[[1]],
                         ext = bndry_buffer[[2]],
                         crs = crs_km,
                         max.edge = c(80, 130),
                         offset  = c(100, 400))
plot(mesh_bfr_3)
savePlot("mesh_bfr_3.png")
saveMesh(mesh_bfr_3, "mesh_brf_3")
#-------------------------------------------------------------------------------
mesh_bfr_4 <- fm_mesh_2d(boundary = bndry_buffer[[1]],
                         ext = bndry_buffer[[2]],
                         crs = crs_km,
                         max.edge = c(50, 100),
                         offset  = c(100, 400))
plot(mesh_bfr_4)
savePlot("mesh_bfr_3.png")
saveMesh(mesh_bfr_4, "mesh_brf_4")
#-------------------------------------------------------------------------------
mesh_bfr_5 <- fm_mesh_2d(boundary = bndry_buffer[[1]],
                         ext = bndry_buffer[[2]],
                         crs = crs_km,
                         max.edge = c(30, 80),
                         offset  = c(100, 400))
plot(mesh_bfr_5)
savePlot("mesh_bfr_5.png")
saveMesh(mesh_bfr_5, "mesh_brf_5")
#===============================================================================
#                    Non-buffered Meshes (mainland only)
#===============================================================================
plot_mesh <- function(mesh){
  ggplot() +
    geom_sf(data = ca_mld, color = "red", fill = NA) +
    geom_sf(data = fires, color = "brown", size = 0.1, alpha  = 0.1) +
    geom_fm(data = mesh, fill = NA, color = "blue", linewidth = 0.1,
            defs = list(bnd = list(linewidth = 0.1)))
}

plot_mesh_dual <- function(mesh) {
  
  mesh_dual <- getMeshDual(mesh)
  ggplot() +
    geom_sf(data = ca_mld, color = "red", fill = NA) +
    geom_sf(data = fires, color = "brown", size = 0.1, alpha = 0.1) +
    geom_sf(data = mesh_dual, fill = "grey90", alpha = 0.2)
  
}
mesh_mld_1 <- fm_mesh_2d(boundary = st_buffer(ca_mld, dist = -0.2),
                         crs = crs_km,
                         loc = slice_sample(fires, n = 100),
                         max.edge = 80,
                         cutoff = 40)

plot_mesh(mesh_mld_1)
savePlot("mesh_mld_1.png")
plot_mesh_dual(mesh_mld_1)
savePlot("mesh_mld_1_dual.png")
saveMesh(mesh_mld_1, "mesh_mld_1")
#-------------------------------------------------------------------------------
mesh_mld_2 <- fm_mesh_2d(boundary = fm_as_segm(st_buffer(ca_mld, dist = -0.2)),
                         crs = crs_km,
                         loc = fires,
                         max.edge = 50,
                         cutoff = 50)
plot_mesh(mesh_mld_2)
savePlot("mesh_mld_2.png")
plot_mesh_dual(mesh_mld_2)
savePlot("mesh_mld_2_dual.png")
saveMesh(mesh_mld_2, "mesh_mld_2")
#-------------------------------------------------------------------------------
mesh_mld_3 <- fm_mesh_2d(boundary = fm_as_segm(st_buffer(ca_mld, dist = -2)),
                         crs = crs_km,
                         loc = fires,
                         cutoff = 15)
plot_mesh(mesh_mld_3)
savePlot("mesh_mld_3.png")
plot_mesh_dual(mesh_mld_3)
savePlot("mesh_mld_3_dual.png")
saveMesh(mesh_mld_3, "mesh_mld_3")