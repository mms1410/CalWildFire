library(checkmate)
library(INLA)
library(inlabru)
library(INLAspacetime)
#-------------------------------------------------------------------------------
initCmpLags <- function(lag_names) {
  
  checkmate::assertCharacter(lag_names)
  
  terms <- paste0("effect_", lag_names, "(", lag_names, " , model = 'linear')")
  terms <- c("-1", terms)
  
  form <- reformulate(terms, response = NULL)
  
  return(bru_comp_list(form))
}


initCmpBYM <- function(what, adj_graph, colname = "idx_region") {
  
  checkmate::assertString(what)
  checkmate::assertClass(adj_graph, "dgCMatrix")
  checkmate::assertString(colname)
  
  adj_name <- deparse(substitute(adj_graph))
  
  form <- as.formula(sprintf("~ -1 + effect_%s(%s,
                             model = 'bym2',
                             graph = %s,
                             constr = TRUE)",
                             what, colname, adj_name))
  
  return(bru_comp_list(form))
}

initCmpLinear <- function(variable_name) {
 
  checkmate::assertString(variable_name)
   
  form <- as.formula(sprintf("~ -1 + effect_%s(%s, model = 'linear')", variable_name, variable_name))
  
  return(bru_comp_list(form))
}


#' Wrap 'Intercept' component into component list
#'
#' @param name This name will be added to the component to be able to differentiate between, say, 'Intercept_tmax' vs. 'Intercep_vpdmax'
#' @param precn Small prior precision to be added. Defaults to 1e-3
#'
initCmpIntercept <- function(prec = 1e-3) {
  
  form <- as.formula(sprintf("~ -1 + Intercept(1, prec.linear = %f)", prec))
  
  return(bru_comp_list(form))
}

#  Elevation RW2 Component

#' Wrap 'effect_elevation' into component list
#'
initCmpElevation <- function() {
  
  form <- as.formula(~ -1 + effect_elevation(elevation,
                             replicate = region, model = 'rw2', scale.model = TRUE, constr = TRUE))
  return(bru_comp_list(form))
}

initCmpRW2 <- function(what, cyclic) {
  
  checkmate::assertString(what)
  checkmate::assertFlag(cyclic)
  

  form <- as.formula(sprintf("~ -1 + effect_%s(main = %s,
                                           model = 'rw2',
                                           scale.model = TRUE,
                                           constr = TRUE,
                                           cyclic = %s)",
                      what, what, ifelse(cyclic, "TRUE", "FALSE")))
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
#' @param spde
#' @param group_name
#'
initCmpKroneckerField <- function(spde, group_name, cyclic = TRUE) {
  
  checkmate::assertClass(spde, "inla.spde2")
  checkmate::assertFlag(cyclic)
  

  var_name_spde <- deparse(substitute(spde))

  form <- as.formula(sprintf("~ -1 + effect_field_kron(main = geometry,
                                                  model = %s,
                                                  group = %s,
                                                  control.group = list(model = 'ar1', cyclic = %s))",
                             var_name_spde, group_name, ifelse(cyclic, "TRUE", "FALSE")))
  return(bru_comp_list(form))
}



#' Create a bru component list for the field effect of a Diffusion SPDE
#'
#' @param model One of 102, 202, etc. as in https://doi.org/10.57645/20.8080.02.13
#' @param spde The spde specification generated with INLAspacetime stModel.define
#'
initCmpDiffusionField <- function(model, spde){
  
  checkmate::assertChoice(model, c("102", "121","202", "220"))
  checkmate::assertClass(spde, "stModel_cgeneric")
  
  spde_spec <- deparse(substitute(spde))

  
  form <- as.formula(sprintf("~ -1 + effect_field(main = list(space = geometry, time = time),
                                                         model = %s)", model, spde_spec))  
  
  return(bru_comp_list(form))
}