# Proportion of seeds falling within distance r of the source, for the kernel of Clark et al. (1999):
# closed-form integral of c*exp(-(r/alpha)^c)/(2*pi*alpha^2*gamma(2/c)) over a circle of radius r
.dispersal_kernel_cdf <- function(r, alpha, c) {
  pgamma((r/alpha)^c, shape = 2/c)
}

# Weights (unnormalized) of all stands (columns) for each distance of 'dist_vec' (rows), given the 
# distances 'di_vec' from the target stand. Weights are the inverse of the difference between distances, 
# unless there are stands at exactly the required distance, which then share all the weight.
.dispersal_weights <- function(dist_vec, di_vec) {
  d <- abs(outer(dist_vec, di_vec, "-"))
  w <- 1/d
  exact <- which(rowSums(d == 0) > 0)
  if(length(exact) > 0) w[exact, ] <- as.numeric(d[exact, ] == 0)
  return(w)
}

# Vectorized equivalent of medfate::regeneration_seedrefill() ('species' should not have duplicates)
.refill_seedbank <- function(seedBank, species, percent = rep(100, length(species))) {
  percent[is.na(percent)] <- 100
  bank_species <- as.character(seedBank$Species)
  bank_percent <- seedBank$Percent
  m <- match(species, bank_species)
  present <- !is.na(m)
  bank_percent[m[present]] <- pmin(100, bank_percent[m[present]] + percent[present])
  return(data.frame(Species = c(bank_species, species[!present]), 
                    Percent = c(bank_percent, percent[!present])))
}

#' Seed production, dispersal and seed bank dynamics
#' 
#' Simulates seed bank mortality, seed production and dispersal among stands
#'
#' @param sf An object of class \code{\link[sf]{sf}} using a UTM projection (to measure distances in m) and with the following columns:
#'   \itemize{
#'     \item{\code{geometry}: Spatial geometry.}
#'     \item{\code{forest}: Objects of class \code{\link[medfate]{forest}}.}
#'   }
#' @param SpParams A data frame with species parameters (see \code{\link[medfate]{SpParamsMED}}).
#' @param local_control A list of control parameters (see \code{\link[medfate]{defaultControl}})
#' @param distance_step Distance step in meters.
#' @param maximum_dispersal_distance Maximum dispersal distance in meters.
#' @param min_percent A minimum percent of seed bank to retain entry in \code{seedBank} element of \code{forest}.
#' @param stochastic_resampling A flag to indicate that stochastic resampling of stands is performed.
#' @param progress Boolean flag to display progress information.
#' 
#' @details
#' The input 'sf' object has to be in a Universal Transverse Mercator (UTM) coordinate system (or any other projection using meters as length unit)
#' for appropriate function behavior.
#'
#' Dispersal kernel follows Clark et al. (1999) and potential seed donors (neighbors) are defined up to a given grid distance order. 
#' A maximum value of 100% seed bank refill is attained for species with seed production in all seed donors and the local cell.
#' 
#' @return A list with forest objects (for wildland cover type) containing a modified seed bank
#' 
#' @author 
#' Miquel De \enc{Cáceres}{Caceres} Ainsa, CREAF.
#' 
#' Roberto Molowny-Horas, CREAF.
#' 
#' @references 
#' Clark et al. (1999). Seed dispersal near and far: Patterns across temperate and tropical forests. Ecology 80(5):1475-1494
#' 
#' @seealso \code{\link{fordyn_land}}
#' 
#' @export
#'
#' @examples
#' \donttest{
#' data(example_watershed)
#' data(SpParamsMED)
#' 
#' # Transform to UTM31
#' example_watershed_utm31 <- sf::st_transform(example_watershed, crs = 32631)
#'
#' # Estimate seed production and dispersal over the watershed
#' seedbank_list <- dispersal(example_watershed_utm31, SpParamsMED)
#' 
#' seedbank_list[[1]]
#' 
#' # Transform to UTM31
#' example_ifn_utm31 <- sf::st_transform(example_ifn, crs = 32631)
#' 
#' # Estimate seed production and dispersal over the set of forest inventory plots
#' seedbank_list <- dispersal(example_ifn_utm31, SpParamsMED)
#' 
#' seedbank_list[[1]]
#' }
dispersal <- function(sf, SpParams, 
                      local_control = medfate::defaultControl(), 
                      distance_step = 25, maximum_dispersal_distance = 3000, min_percent = 1, 
                      stochastic_resampling = FALSE, progress = TRUE) {

  if(!inherits(sf, "sf")) stop("'sf' has to be of class 'sf'.")
  if(!("forest" %in% names(sf))) stop("Column 'forest' must be defined.")

  n <- nrow(sf)
  
  seedbank_list <- vector("list", n)
  seed_production <- vector("list", n)
  
  # Reduce seed bank according to longevity
  if(progress) cli::cli_progress_step(paste0("Seed bank mortality"))
  for(i in 1:n) { 
    forest <- sf$forest[[i]]
    if(!is.null(forest) && inherits(forest, "forest"))  {
      seedBank <- forest$seedBank
      seedBank <- medfate::regeneration_seedmortality(seedBank, SpParams, min_percent)
      seedbank_list[[i]] <- seedBank
    }
  }
  # Seed local production
  if(progress) cli::cli_progress_step(paste0("Seed production"))
  for(i in 1:n) { 
    forest <- sf$forest[[i]]
    if(!is.null(forest) && inherits(forest, "forest"))  {
      seed_production[[i]] <- medfate::regeneration_seedproduction(forest, SpParams, local_control)
    } else {
      seed_production[[i]] <- character(0)
    }
  }
  
  spp <- sort(unique(as.character(unlist(seed_production))))
  
  if(length(spp) > 0) {
    # Kernel: proportion of seeds in each distance ring (rows) for each species (columns)
    if(progress) cli::cli_progress_step(paste0("Kernel estimation"))
    dist_vec <- seq(distance_step, maximum_dispersal_distance, by = distance_step)
    alpha <- species_parameter(spp, SpParams, "DispersalDistance")
    shape <- species_parameter(spp, SpParams, "DispersalShape")
    if(anyNA(alpha) || anyNA(shape)) stop("Missing 'DispersalDistance' or 'DispersalShape' values in 'SpParams'.")
    kernel_inc <- matrix(nrow = length(dist_vec), ncol = length(spp))
    for(k in seq_along(spp)) {
      kernel_inc[, k] <- diff(c(0, .dispersal_kernel_cdf(dist_vec, alpha[k], shape[k])))
    }
    # Distances that do not receive seeds of any species can be skipped
    reached <- rowSums(kernel_inc) > 0
    dist_vec <- dist_vec[reached]
    kernel_inc <- kernel_inc[reached, , drop = FALSE]
    
    # Seed production of stands (rows) by species (columns)
    production <- matrix(0, nrow = n, ncol = length(spp))
    production[cbind(rep(seq_len(n), lengths(seed_production)), 
                     match(unlist(seed_production), spp))] <- 1
    
    coords <- sf::st_coordinates(sf)
  }
    
  # Dispersal and seed bank dynamics
  if(progress) cli::cli_progress_step(paste0("Seed dispersal"))
  for(i in 1:n) { 
    seedBank <- seedbank_list[[i]]
    if(!is.null(seedBank)) {
      if(length(spp) > 0) {
        di_vec <- sqrt((coords[i,1] - coords[,1])^2 + (coords[i,2] - coords[,2])^2)
        weights <- .dispersal_weights(dist_vec, di_vec)
        if(stochastic_resampling) {
          # One seed donor is drawn for each distance
          donors <- integer(length(dist_vec))
          for(j in seq_along(dist_vec)) {
            cum_weights <- cumsum(weights[j, ])
            donors[j] <- min(n, findInterval(runif(1)*cum_weights[n], cum_weights) + 1L)
          }
          donor_production <- production[donors, , drop = FALSE]
        } else {
          # Weighted average of all stands for each distance
          donor_production <- (weights %*% production)/rowSums(weights)
        }
        # Add dispersed seeds to seed bank
        seeds_perc <- 100*colSums(donor_production*kernel_inc)
        seedBank <- .refill_seedbank(seedBank, spp, seeds_perc)
      }
      
      # Add seed rain from control
      if(!is.null(local_control$seedRain)) {
        seedBank <- .refill_seedbank(seedBank, unique(as.character(local_control$seedRain)))
      }
      
      # Filter species not reaching minimum percent
      seedBank <- seedBank[seedBank$Percent >= min_percent, , drop = FALSE]
      
      # Sort by alphabetical species order
      if(nrow(seedBank) > 0) seedBank <- seedBank[order(seedBank$Species),]
      row.names(seedBank) <- NULL
      
      # Store updated seed bank
      seedbank_list[[i]] <- seedBank
    }
  }
  if(progress) cli::cli_progress_done()
  return(seedbank_list)
}
