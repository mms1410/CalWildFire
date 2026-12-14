library(checkmate)
library(INLA)
library(inlabru)
library(INLAspacetime)
#-------------------------------------------------------------------------------

#' Wrap 'Intercept' component into component list
#'
#' @param name This name will be added to the component to be able to differentiate between, say, 'Intercept_tmax' vs. 'Intercep_vpdmax'
#' @param precn Small prior precision to be added. Defaults to 1e-3
#'
initCmpIntercept <- function(variable_name = "", prec = 1e-3) {
  
  checkmate::assertString(variable_name)
  
  suffix <- if (nzchar(variable_name)) paste0("_", variable_name) else ""
  
  form <- as.formula(sprintf("~ -1 + Intercept%s(1, prec.linear = %f)", suffix, prec))
  return(bru_comp_list(form))
}

#  Elevation RW2 Component

#' Wrap 'effect_elevation' into component list
#'
#' @param variable_name This name will be added to the component to be able to differentiate between, say, 'effect_elevation_tmax' vs. 'effect_elevation_vpdmax'
#'
initCmpElevation <- function(variable_name = "") {
  
  suffix <- if (nzchar(variable_name)) paste0("_", variable_name) else ""
  
  form <- as.formula(sprintf("~ -1 + effect_elevation%s(elevation, replicate = region, model = 'rw2', scale.model = TRUE, constr = TRUE)", suffix))
  return(bru_comp_list(form))
}

#' Wrap 'effect_coast_distance' into component list
#'
#' @param variable_name This name will be added to the component to be able to differentiate between, say, 'effect_coast_distance_tmax' vs. 'effect_coast_distance_vpdmax'
#'
initCmpCoastDistance <- function(variable_name = "") {
  
  suffix <- if (nzchar(variable_name)) paste0("_", variable_name) else ""
  
  form <- as.formula(sprintf("~ -1 + effect_coast_distance%s(distance_coast, replicate = region, model = 'rw2', scale.model = TRUE, constr = TRUE)", suffix))
  return(bru_comp_list(form))
}

#' Component List for (discrete) Besag model.
#'
#' @param variable_name This name will be added to the component to be able to differentiate between, say, 'effect_besag_tmax' vs. 'effect_besag_vpdmax'
#' @param adj_graph Adjacency Graph of regions describing the neigbourhood structure.
#'
initCmpBesag <- function(variable_name = "", adj_graph) {
  
  adj_name <- deparse(substitute(adj_graph))
  
  suffix <- if (nzchar(variable_name)) paste0("_", variable_name) else ""
  
  form <- as.formula(sprintf("~ -1 + effect_besag%s(main = region_idx,
                                                    model = 'besag',
                                                    graph = %s,
                                                    constr = TRUE,
                                                    scale.model = TRUE)",
                             suffix, adj_name))
  
  return(bru_comp_list(form))
}
#-------------------------------------------------------------------------------

#' Create a  INLA-SPDE field with AR1-Kronecker specification
#'
#' @param mesh_spatial spatial mesh over which the spde is defined
#' @param prior_sigma Prior on marginal variance of matern covariance
#' @param prior_range Prior on range parameter for matern covariance
#'
initKroneckerSPDE <- function(mesh_spatial, prior_sigma, prior_range) {
  
  checkmate::assertNumeric(prior_range)
  checkmate::assertNumeric(prior_sigma)
  checkmate::assertClass(mesh_spatial, "fm_mesh_2d")
  
  return(inla.spde2.pcmatern(mesh_spatial,
                             prior.sigma = prior_sigma,
                             prior.range = prior_range))
}


#' Create Seperable Diffusion SPDE model
#'
#' @param mesh_spatial The spatial mesh as for Kronecker SPDE specification
#' @param mesh_temporal The temporal mesh. Note that knot differences need to be interger valued and Bspline degree 1 is supprted only.
#' @param priors_lis A list with temporal, spatial and range priors
#'
initSeperableDiffusionSPDE <- function(mesh_spatial, mesh_temporal, priors_list) {
  
  spde_102 <- stModel.define(smesh = mesh_spatial,
                             tmesh = mesh_temporal,
                             model = "102", 
                             control.priors = priors_list)
  return(spde_102)
}

#' Create Critical Diffusion SPDE model
#'
#' @param mesh_spatial The spatial mesh as for Kronecker SPDE specification
#' @param mesh_temporal The temporal mesh. Note that knot differences need to be interger valued and Bspline degree 1 is supprted only.
#' @param priors_lis A list with temporal, spatial and range priors
#' 
initCriticalDiffusionSPDE <- function(mesh_spatial, mesh_temporal, priors_list) {
  
  spde_121 <- stModel.define(smesh = mesh_spatial,
                             tmesh = mesh_temporal,
                             model = "121", 
                             control.priors = priors_list)
  return(spde_121)
}


#' Create Seperable Diffusion type 2 SPDE model
#'
#' @param mesh_spatial The spatial mesh as for Kronecker SPDE specification
#' @param mesh_temporal The temporal mesh. Note that knot differences need to be interger valued and Bspline degree 1 is supprted only.
#' @param priors_lis A list with temporal, spatial and range priors
#' 
initSperable2DiffusionSPDE <- function(mesh_spatial, mesh_temporal, priors_list) {
  
  spde_202 <- stModel.define(smesh = mesh_spatial,
                             tmesh = mesh_temporal,
                             model = "202", 
                             control.priors = priors_list)
  return(spde_202)
}

#' Create Iterated Diffusion SPDE model
#'
#' @param mesh_spatial The spatial mesh as for Kronecker SPDE specification
#' @param mesh_temporal The temporal mesh. Note that knot differences need to be interger valued and Bspline degree 1 is supprted only.
#' @param priors_lis A list with temporal, spatial and range priors
initInteratedDiffusionSPDE <- function(mesh_spatial, mesh_temporal, priors_list) {
  
  spde_220 <- stModel.define(smesh = mesh_spatial,
                             tmesh = mesh_temporal,
                             model = "220",
                             control.priors = priors_list)
  return(spde_220)
}
#-------------------------------------------------------------------------------

#' Create bru component list for the field effect of a Kronecker SPDE
#'
#' @param variable_name
#' @param spde
#' @param group_name
#'
initCmpKroneckerField <- function(variable_name, spde, group_name) {
  
  checkmate::assertString(variable_name)
  checkmate::assertClass(spde, "inla.spde2")
  
  suffix <- if (nzchar(variable_name)) paste0("_", variable_name) else ""
  
  var_name_spde <- deparse(substitute(spde))

  form <- as.formula(sprintf("~ -1 + effect_field_kron%s(main = geometry,
                                                  model = %s,
                                                  group = %s,
                                                  control.group = list(model = 'ar1', cyclic = TRUE))",
                             suffix, var_name_spde, group_name))
  return(bru_comp_list(form))
}



#' Create a bru component list for the field effect of a Diffusion SPDE
#'
#' @param variable_name The variabe name to be added to specify the effect
#' @param model One of 102, 202, etc. as in https://doi.org/10.57645/20.8080.02.13
#' @param spde The spde specification generated with INLAspacetime stModel.define
#'
initCmpDiffusionField <- function(variable_name = "", model, spde){
  
  
  checkmate::assertString(variable_name)
  checkmate::assertChoice(model, c("102", "121","202", "220"))
  checkmate::assertClass(spde, "stModel_cgeneric")
  
  spde_spec <- deparse(substitute(spde))
  suffix <- if (nzchar(variable_name)) paste0("_", variable_name) else ""
  field_spec <- paste0(model,suffix)
  
  
  form <- as.formula(sprintf("~ -1 + effect_field_%s(main = list(space = geometry, time = time),
                                                         model = %s)", field_spec, spde_spec))  
  
  return(bru_comp_list(form))
}
