# Creates the state object of a single stand (called serially or from parallel workers)
.f_initialize <- function(xi, SpParams, local_control, model,
                          merge_trees = FALSE, merge_shrubs = FALSE, reduce_to_dominant = FALSE) {
  if(xi$land_cover_type %in% c("rock", "artificial", "water")) {
    return(medfate:::.nswbInput(xi$land_cover_type, xi$snowpack))
  }
  local_control_i <- xi$local_control
  if(is.null(local_control_i)) local_control_i <- local_control
  s <- xi$soil
  if(inherits(s, "data.frame")) {
    s <- medfate::soil(s, VG_PTF = local_control$VG_PTF)
  }
  if(xi$land_cover_type == "agriculture") {
    return(medfate::aspwbInput(crop_factor = xi$crop_factor, control = local_control_i, soil = s))
  }
  f <- xi$forest
  tryCatch({
    if(!xi$result_cell) { # Result cells are not simplified
      if(merge_trees) f <- medfate::forest_mergeTrees(f)
      if(merge_shrubs) f <- medfate::forest_mergeShrubs(f)
      if(reduce_to_dominant) f <- medfate::forest_reduceToDominant(f, SpParams)
    }
    if(model == "spwb") medfate::spwbInput(f, s, SpParams, local_control_i)
    else medfate::growthInput(f, s, SpParams, local_control_i)
  }, error = function(e) {
    msg <- conditionMessage(e)
    # Errors of medfate input and merging functions caused by the values in forest objects (others are left unchanged)
    if(!grepl("^Missing (or non-positive )?values in (forest object|DBH|N|Cover|Height)", msg)) stop(e)
    cli::cli_abort(c("Wrong values in the 'forest' object of row #{xi$row}.",
                     "x" = "{msg}",
                     "i" = "Run {.fn check_forests} to find (and optionally filter) missing, zero or negative values in all 'forest' objects."),
                   call = NULL)
  })
}

# Creates the state objects of a list of stands, using cluster 'cl' if supplied
.create_states <- function(XI, cl = NULL, chunk_size = NULL,
                           SpParams, local_control, model,
                           merge_trees = FALSE, merge_shrubs = FALSE, reduce_to_dominant = FALSE,
                           progress_update = NULL) {
  if(!is.null(cl) && length(XI) > 1) {
    # Several chunks per process, because cost depends on the number of plant cohorts
    if(is.null(chunk_size)) chunk_size <- max(1, floor(length(XI)/(4*length(cl))))
    return(parallel::parLapplyLB(cl, XI, .f_initialize,
                                 SpParams = SpParams, local_control = local_control, model = model,
                                 merge_trees = merge_trees, merge_shrubs = merge_shrubs,
                                 reduce_to_dominant = reduce_to_dominant,
                                 chunk.size = chunk_size))
  }
  states <- vector("list", length(XI))
  for(w in seq_along(XI)) {
    states[[w]] <- .f_initialize(XI[[w]],
                                 SpParams = SpParams, local_control = local_control, model = model,
                                 merge_trees = merge_trees, merge_shrubs = merge_shrubs,
                                 reduce_to_dominant = reduce_to_dominant)
    if(!is.null(progress_update)) progress_update()
  }
  return(states)
}

#' Initialization of model inputs for spatially-distributed forest stands
#' 
#' Initializes state for local models \code{\link[medfate]{spwb}} or \code{\link[medfate]{growth}}. 
#' 
#' @param x An object of class \code{\link[sf]{sf}} with the following columns:
#'   \itemize{
#'     \item{\code{geometry}: Spatial geometry.}
#'     \item{\code{forest}: Objects of class \code{\link[medfate]{forest}}.}
#'     \item{\code{soil}: Objects of class \code{\link[medfate]{soil}} or data frames of physical properties.}
#'     \item{\code{land_cover_type}: Land cover type of each grid cell (values should be 'wildland' or 'agriculture').}
#'     \item{\code{crop_factor}: Crop evapo-transpiration factor. Only required for 'agriculture' land cover type.}
#'     \item{\code{local_control}: A list of control parameters (optional). Used to override function parameter \code{local_control} for specific cells (values can be \code{NULL} for the remaining ones).}
#'   }
#' @param SpParams A data frame with species parameters (see \code{\link[medfate]{SpParamsMED}}).
#' @param local_control A list of control parameters (see \code{\link[medfate]{defaultControl}}).
#' @param model A string to indicate the model, either \code{"spwb"} or \code{"growth"}.
#' @param merge_trees A logical flag to simplify tree cohorts by merging tree records in DBH classes (see \code{\link[medfate]{forest_mergeTrees}}).
#' @param merge_shrubs A logical flag to simplify shrub cohorts by merging shrub records in height classes (see \code{\link[medfate]{forest_mergeShrubs}}).
#' @param reduce_to_dominant Boolean flag to simplify forest to the tree and shrub cohorts with largest leaf area index. The leaf area index of the whole tree (respectively, shrub) layer will be attributed to the selected cohort.
#'                 See function \code{\link[medfate]{forest_reduceToDominant}}. 
#' @param replace Boolean flag to replace existing initialized states
#' @param parallelize Boolean flag to try parallelization of the creation of state objects (see details).
#' @param num_cores Integer with the number of cores to be used for parallel computation (by default it will use all cores minus one).
#' @param chunk_size Integer indicating the size of chunks to be sent to different processes (by default, chunks are defined so that each core processes around four of them).
#' @param progress Boolean flag to display progress information.
#' 
#' @returns Replaces or adds column 'state' whose elements are \code{\link[medfate]{spwbInput}} or \code{\link[medfate]{growthInput}} objects 
#' and returns the modified object of class 'sf'.
#' 
#' @details
#' Initialization is normally dealt automatically when calling simulation functions \code{\link{spwb_spatial}},  \code{\link{growth_spatial}},
#' \code{\link{spwb_spatial_day}} or \code{\link{growth_spatial_day}}. However, function \code{initialize_landscape}  allows separating initialization from model simulations.
#' 
#' Initialization stops with an error if a \code{\link[medfate]{forest}} object contains missing, zero or negative values in the attributes of plant cohorts. The error message
#' indicates the row of \code{x} where the problem was found. Function \code{\link{check_forests}} can be used to detect, and optionally filter, these values in all rows.
#' 
#' Options \code{merge_shrubs}, \code{merge_trees} and \code{reduce_to_dominant} have been implemented to allow simplification of forests during watershed simulations 
#' where focus is on runoff (e.g. calibration of watershed parameters or burnin periods). Elements identified as \code{result_cell} will not be simplified.
#' 
#' Parallelization is only advantageous when a large number of state objects (e.g. several hundreds) has to be created, because launching the parallel processes 
#' takes some seconds. Results are the same with or without parallelization.
#' 
#' IMPORTANT: the control options in \code{local_control} will have a strong effect on computation time for watershed simulations  (e.g. \code{\link{spwb_land}})
#' 
#' @author Miquel De \enc{Cáceres}{Caceres} Ainsa, CREAF
#' 
#' @seealso 
#' \code{\link{spwb_spatial}}, \code{\link{spwb_spatial_day}}, 
#' \code{\link{update_landscape}}, \code{\link{check_forests}}
#' 
#' @examples
#' # Load example landscape data
#' data("example_ifn")
#'   
#' # Load example meteo data frame from package meteoland
#' data("examplemeteo")
#'   
#' # Load default medfate parameters
#' data("SpParamsMED")
#' 
#' # Define local control parameters using function in medfate
#' local_control <- defaultControl()
#' 
#' # If necessary, change defaults
#' 
#' # Initialize state for 'spwb' simulations
#' example_ifn_init <- initialize_landscape(example_ifn, SpParamsMED, 
#'                                          local_control = local_control, 
#'                                          model = "spwb")
#' 
#' @name initialize_landscape
#' @export
initialize_landscape<- function(x, SpParams, local_control, model = "spwb", 
                                merge_trees = FALSE,
                                merge_shrubs = FALSE,
                                reduce_to_dominant = FALSE, 
                                replace = FALSE,
                                parallelize = FALSE, num_cores = detectCores()-1, chunk_size = NULL,
                                progress = TRUE) {
  match.arg(model, c("spwb", "growth"))
  if(!inherits(x, "sf")) cli::cli_abort("'x' has to be an object of class 'sf'.")
  if(!("forest" %in% names(x))) cli::cli_abort("Column 'forest' must be defined.")
  if(!("soil" %in% names(x))) cli::cli_abort("Column 'soil' must be defined.")
  forestlist <- x$forest
  soillist <- x$soil
  # Set local control verbose to FALSE
  local_control$verbose = FALSE
  n <- length(forestlist)
  medfate_ver <- as.character(packageVersion("medfate"))
  if("state" %in% names(x)) {
    xlist  = x$state
  } else {
    xlist = vector("list",n)
  }
  if("land_cover_type" %in% names(x)) {
    landcover <- x$land_cover_type
  } else {
    landcover <- rep("wildland", n)
  }
  if("crop_factor" %in% names(x)) {
    cropfactor <- x$crop_factor
  } else {
    cropfactor <- rep(NA, n)
  }
  if("snowpack" %in% names(x)) {
    snowpack <- x$snowpack
  } else {
    snowpack <- rep(NA, n)
  }
  if("result_cell" %in% names(x)) {
    result_cell <- x$result_cell
  } else {
    result_cell <- rep(FALSE, n)
  }
  n <- length(forestlist)
  transp_mode <- rep(NA, n)
  soil_domains <- rep(NA, n)
  rhizo_overlap <- rep(NA, n)
  if(model %in% c("spwb", "growth")) {
    init<-rep(FALSE, n)
    for(i in 1:n) {
      if(landcover[i] == "wildland") {
        f <- forestlist[[i]]
        s <- soillist[[i]]
        if(inherits(f, "forest") && inherits(s, c("soil", "data.frame"))) {
          init[i] <- TRUE
          x_i = xlist[[i]]
          if(!replace) {
            if(inherits(x_i,"spwbInput") && model=="spwb") {
              init[i] = FALSE
              if(compareVersion(medfate_ver, "4.8.5") >= 0) {
                if("version" %in% names(x_i)) {
                  if(compareVersion(x_i[["version"]],medfate_ver)<0) medfate:::.spwbInputVersionUpdate(x_i)
                } else {
                  medfate:::.spwbInputVersionUpdate(x_i)                
                  x_i[["version"]] <- medfate_ver
                  xlist[[i]] <- x_i
                }
              }
              soil_domains[i] <- x_i$control$soilDomains
              transp_mode[i] <- x_i$control$transpirationMode
              rhizo_overlap[i] <- x_i$control$rhizosphereOverlap
            }
            if(inherits(x_i,"growthInput") && model=="growth") {
              init[i] <- FALSE
              if(compareVersion(medfate_ver, "4.8.5") >= 0) {
                if("version" %in% names(x_i)) {
                  if(compareVersion(x_i[["version"]],medfate_ver)<0) medfate:::.growthInputVersionUpdate(x_i)
                } else {
                  medfate:::.growthInputVersionUpdate(x_i)
                  x_i[["version"]] <- medfate_ver
                  xlist[[i]] <- x_i
                }
              }
              soil_domains[i] <- x_i$control$soilDomains
              transp_mode[i] <- x_i$control$transpirationMode
              rhizo_overlap[i] <- x_i$control$rhizosphereOverlap
            }
          }
        }
      } else if(landcover[i] == "agriculture") {
        s <- soillist[[i]]
        if(inherits(s, c("soil","data.frame"))) {
          init[i] <- TRUE
          x_i <- xlist[[i]]
          if(!replace) {
            if(inherits(x_i,"aspwbInput")) {
              init[i] = FALSE
              soil_domains[i] <- x_i$control$soilDomains
              transp_mode[i] <- x_i$control$transpirationMode
              rhizo_overlap[i] <- x_i$control$rhizosphereOverlap
            }
          }
        }
      } else if(landcover[i] %in% c("rock", "artificial", "water")) {
        init[i] <- TRUE
        x_i <- xlist[[i]]
        if(inherits(x_i,"nswbInput")) {
          init[i] = FALSE
        }
      } 
    }
    w_init = which(init)
    if(length(w_init)>0) {
      # Check soils and assemble the information needed for each stand
      XI <- vector("list", length(w_init))
      for(w in 1:length(w_init)) {
        i <- w_init[w]
        s <- soillist[[i]]
        if(any(is.na(s$clay))) cli::cli_abort(paste0("Missing 'clay' values in soil #", i, ". Please correct."))
        if(any(is.na(s$sand))) cli::cli_abort(paste0("Missing 'sand' values in soil #", i, ". Please correct."))
        if(any(is.na(s$bd))) cli::cli_abort(paste0("Missing 'bd' values in soil #", i, ". Please correct."))
        if(any(is.na(s$rfc))) cli::cli_abort(paste0("Missing 'rfc' values in soil #", i, ". Please correct."))
        local_control_i <- NULL
        if("local_control" %in% names(x)) {
          if(inherits(x$local_control[[i]], "list")) local_control_i <- x$local_control[[i]]
        }
        XI[[w]] <- list(row = i, land_cover_type = landcover[i],
                        forest = forestlist[[i]], soil = s,
                        crop_factor = cropfactor[i], snowpack = snowpack[i],
                        result_cell = result_cell[i],
                        local_control = local_control_i)
        if(landcover[i] %in% c("wildland", "agriculture")) {
          if(is.null(local_control_i)) local_control_i <- local_control
          soil_domains[i] <- local_control_i$soilDomains
          transp_mode[i] <- local_control_i$transpirationMode
          rhizo_overlap[i] <- local_control_i$rhizosphereOverlap
        }
      }
      # Only cells with soil are worth processing in parallel
      w_parallel <- integer(0)
      if(parallelize) {
        w_parallel <- which(landcover[w_init] %in% c("wildland", "agriculture"))
        num_cores <- min(num_cores, length(w_parallel))
        if(num_cores < 2) w_parallel <- integer(0)
      }
      if(length(w_parallel)>0) {
        if(progress) cli::cli_progress_step(paste0("Creating ", length(w_init), " state objects for model '", model, "' (cores = ", num_cores, ")."))
        cl <- parallel::makeCluster(num_cores)
        tryCatch({
          xlist[w_init[w_parallel]] <- .create_states(XI[w_parallel], cl = cl, chunk_size = chunk_size,
                                                      SpParams = SpParams, local_control = local_control, model = model,
                                                      merge_trees = merge_trees, merge_shrubs = merge_shrubs,
                                                      reduce_to_dominant = reduce_to_dominant)
        },
        finally = {
          parallel::stopCluster(cl)
        })
      } 
      w_serial <- setdiff(seq_along(w_init), w_parallel)
      if(length(w_serial)>0) {
        progress_update <- NULL
        if(progress && length(w_parallel)==0) {
          cli::cli_progress_step(paste0("Creating ", length(w_init), " state objects for model '", model, "'."))
          pb <- cli::cli_progress_bar(name = "Stands", total = n)
          progress_update <- function() cli::cli_progress_update(id = pb)
        }
        xlist[w_init[w_serial]] <- .create_states(XI[w_serial],
                                                  SpParams = SpParams, local_control = local_control, model = model,
                                                  merge_trees = merge_trees, merge_shrubs = merge_shrubs,
                                                  reduce_to_dominant = reduce_to_dominant,
                                                  progress_update = progress_update)
      }
      if(progress) cli::cli_progress_done()
    } else {
      if(progress) cli::cli_alert_info(paste0("All state objects are already available for '", model, "'."))
    }
    if(progress) {
      cli::cli_li(paste0("Transpiration mode [Granier: ", sum(transp_mode=="Granier", na.rm=TRUE), 
                         ", Sperry: ", sum(transp_mode=="Sperry", na.rm=TRUE), 
                         ", Sureau: " , sum(transp_mode=="Sureau", na.rm=TRUE),"]"))
      cli::cli_li(paste0("Soil domains [buckets: ", sum(soil_domains=="buckets", na.rm=TRUE), 
                         ", single: ", sum(soil_domains=="single", na.rm=TRUE), 
                         ", dual: " , sum(soil_domains=="dual", na.rm=TRUE),"]"))
      cli::cli_li(paste0("Rhizosphere overlap [total: ", sum(rhizo_overlap=="total", na.rm=TRUE), 
                         ", partial: ", sum(rhizo_overlap=="partial", na.rm=TRUE), 
                         ", none: " , sum(rhizo_overlap=="none", na.rm=TRUE),"]"))
    }
  } 
  x[["state"]] <- xlist
  return(x)
}