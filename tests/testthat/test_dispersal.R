library(medfateland)

data("SpParamsMED", package = "medfate")
data("example_watershed")

# Regular 25-m spacing along a line, so that some stands are at exactly the distances evaluated
ws <- sf::st_transform(example_watershed, 32631)[1:12, ]
sf::st_geometry(ws) <- sf::st_sfc(lapply(1:12, function(i) sf::st_point(c(400000 + 25*i, 4600000))), crs = 32631)
ws_irregular <- sf::st_transform(example_watershed, 32631)[1:12, ]
is_forest <- sapply(ws$forest, inherits, "forest")
control <- medfate::defaultControl()

# Plain implementation of deterministic dispersal, used as reference
dispersal_reference <- function(x, min_percent = 1, step = 25, max_dist = 3000) {
  prod <- lapply(x$forest, function(f) {
    if(inherits(f, "forest")) medfate::regeneration_seedproduction(f, SpParamsMED, control) else character(0)
  })
  spp <- sort(unique(unlist(prod)))
  alpha <- medfate::species_parameter(spp, SpParamsMED, "DispersalDistance")
  shape <- medfate::species_parameter(spp, SpParamsMED, "DispersalShape")
  xy <- sf::st_coordinates(x)
  lapply(seq_len(nrow(x)), function(i) {
    if(!inherits(x$forest[[i]], "forest")) return(NULL)
    perc <- rep(0, length(spp))
    di <- sqrt((xy[i,1] - xy[,1])^2 + (xy[i,2] - xy[,2])^2)
    for(d in seq(step, max_dist, by = step)) {
      delta <- abs(d - di)
      p <- if(any(delta == 0)) as.numeric(delta == 0) else 1/delta
      p <- p/sum(p)
      for(s in seq_along(spp)) {
        inc <- pgamma((d/alpha[s])^shape[s], 2/shape[s]) - pgamma(((d - step)/alpha[s])^shape[s], 2/shape[s])
        for(k in seq_along(prod)) if(spp[s] %in% prod[[k]]) perc[s] <- perc[s] + 100*p[k]*inc
      }
    }
    sb <- medfate::regeneration_seedmortality(x$forest[[i]]$seedBank, SpParamsMED, min_percent)
    sb <- medfate::regeneration_seedrefill(sb, spp, perc)
    sb <- sb[sb$Percent >= min_percent, , drop = FALSE]
    sb <- sb[order(sb$Species), ]
    row.names(sb) <- NULL
    sb
  })
}

remove_plants <- function(x) {
  for(i in which(is_forest)) {
    x$forest[[i]]$treeData <- x$forest[[i]]$treeData[0, ]
    x$forest[[i]]$shrubData <- x$forest[[i]]$shrubData[0, ]
  }
  x
}

test_that("Dispersal matches a plain implementation", {
  expect_equal(dispersal(ws, SpParamsMED, progress = FALSE), 
               dispersal_reference(ws), tolerance = 1e-8)
  expect_equal(dispersal(ws_irregular, SpParamsMED, progress = FALSE), 
               dispersal_reference(ws_irregular), tolerance = 1e-8)
  # Existing seed banks
  ws2 <- ws
  for(i in which(is_forest)) {
    ws2$forest[[i]]$seedBank <- data.frame(Species = c("Quercus ilex", "Pinus halepensis", "Abies alba"), 
                                           Percent = c(100, 40, 1.1))
  }
  expect_equal(dispersal(ws2, SpParamsMED, progress = FALSE), 
               dispersal_reference(ws2), tolerance = 1e-8)
})

test_that("Dispersal works for a single distance", {
  expect_equal(dispersal(ws, SpParamsMED, distance_step = 25, maximum_dispersal_distance = 25, progress = FALSE), 
               dispersal_reference(ws, max_dist = 25), tolerance = 1e-8)
})

test_that("Dispersal skips elements without forest", {
  ws2 <- ws
  ws2$forest[2] <- list(NULL)
  sb <- dispersal(ws2, SpParamsMED, progress = FALSE)
  expect_length(sb, nrow(ws2))
  expect_null(sb[[2]])
})

test_that("Dispersal works without seed production", {
  ws2 <- remove_plants(ws)
  i <- which(is_forest)[1]
  ws2$forest[[i]]$seedBank <- data.frame(Species = "Quercus ilex", Percent = 50)
  sb <- dispersal(ws2, SpParamsMED, progress = FALSE)
  expect_equal(sb[[i]], medfate::regeneration_seedmortality(ws2$forest[[i]]$seedBank, SpParamsMED))
  expect_equal(nrow(sb[[which(is_forest)[2]]]), 0)
  # Seed rain
  rain_control <- control
  rain_control$seedRain <- c("Quercus ilex", "Pinus halepensis")
  sb <- dispersal(ws2, SpParamsMED, rain_control, progress = FALSE)
  for(j in which(is_forest)) {
    expect_equal(sb[[j]], data.frame(Species = c("Pinus halepensis", "Quercus ilex"), Percent = c(100, 100)))
  }
})

test_that("Stochastic dispersal is reproducible and averages to the deterministic result", {
  run <- function(min_percent = 1) {
    dispersal(ws_irregular, SpParamsMED, min_percent = min_percent, stochastic_resampling = TRUE, progress = FALSE)
  }
  set.seed(1)
  sb1 <- run()
  set.seed(1)
  sb2 <- run()
  expect_identical(sb1, sb2)
  i <- which(is_forest)[1]
  perc <- replicate(400, run(0)[[i]]$Percent)
  expect_true(all(perc >= 0 & perc <= 100))
  det <- dispersal(ws_irregular, SpParamsMED, min_percent = 0, progress = FALSE)[[i]]$Percent
  se <- apply(perc, 1, sd)/sqrt(ncol(perc))
  expect_true(all(abs(rowMeans(perc) - det) <= 5*se + 1e-8))
})
