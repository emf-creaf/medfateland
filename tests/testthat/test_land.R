library(medfateland)
library(meteoland)

data("example_watershed")

r <-terra::rast(xmin = 401380, ymin = 4671820, xmax = 402880, ymax = 4672620, 
                nrow = 8, ncol = 15, crs = "epsg:32631")
 
example_watershed$crop_factor = NA
example_watershed$crop_factor[example_watershed$land_cover_type=="agriculture"] = 0.75
example_watershed$result_cell <- FALSE
example_watershed$result_cell[c(3,6,9)] <- TRUE

yws_swpb <- initialize_landscape(example_watershed, SpParams = SpParamsMED, local_control = defaultControl(),
                                 model = "spwb", progress = FALSE)
yws_growth <- initialize_landscape(example_watershed, SpParams = SpParamsMED, local_control = defaultControl(),
                                 model = "growth", progress = FALSE)
data("examplemeteo")
examplemeteo2 <- examplemeteo
row.names(examplemeteo2) <- as.character(examplemeteo2$dates)
examplemeteo2$dates <- NULL

interpolator <- meteoland::with_meteo(meteoland_meteo_example, verbose = FALSE) |>
  meteoland::create_meteo_interpolator(params = defaultInterpolationParams(), verbose = FALSE)


yws_agric <- example_watershed
yws_agric$forest[yws_agric$land_cover_type=="wildland"] <- list(NULL)
yws_agric$land_cover_type[yws_agric$land_cover_type=="wildland"] <- "agriculture"
yws_agric$crop_factor[yws_agric$land_cover_type=="agriculture"] <- 0.75

yws_rock <- example_watershed
yws_rock$forest[yws_rock$land_cover_type=="wildland"] <- list(NULL)
yws_rock$forest[yws_rock$land_cover_type=="agriculture"] <- list(NULL)
yws_rock$soil[yws_rock$land_cover_type=="wildland"] <- list(NULL)
yws_rock$soil[yws_rock$land_cover_type=="agriculture"] <- list(NULL)
yws_rock$land_cover_type[yws_rock$land_cover_type=="wildland"] <- "rock"
yws_rock$land_cover_type[yws_rock$land_cover_type=="agriculture"] <- "rock"

yws_nocohorts <- example_watershed
for(i in 1:nrow(yws_nocohorts)) {
  if(yws_nocohorts$land_cover_type[i]=="wildland")  yws_nocohorts$forest[[i]] <- emptyforest()
}
data("SpParamsMED")
dates = seq(as.Date("2001-03-01"), as.Date("2001-03-01"), by="day")

test_that("Overland routing can be estimated",{
  expect_s3_class(overland_routing(r, yws_swpb[1:10,]), "sf")
})
test_that("Can simulate three days over landscape and watershed-level plots can be obtained",{
  s1 <- spwb_land(r, yws_swpb[1:10,], meteo = examplemeteo, dates = dates, summary_frequency = "month", 
                  SpParams = SpParamsMED, progress = FALSE)
  g1 <- growth_land(r, yws_growth[1:10,], meteo = examplemeteo, dates = dates, summary_frequency = "month", 
                    SpParams = SpParamsMED, progress = FALSE)
  expect_s3_class(s1, "spwb_land")
  expect_s3_class(g1, "growth_land")
  types <- medfateland:::.getWatershedWaterBalancePlotTypes()
  for(type in types) {
    expect_s3_class(plot(s1, type), "ggplot")
    expect_s3_class(plot(g1, type), "ggplot")
  }
  expect_s3_class(unnest_summary(g1), "sf")
})

test_that("Can simulate three days over agricultural landscape and watershed-level plots can be obtained",{
  s1 <- spwb_land(r, yws_agric[1:10,], meteo = examplemeteo, dates = dates, summary_frequency = "month", 
                  SpParams = SpParamsMED, progress = FALSE)
  g1 <- growth_land(r, yws_agric[1:10,], meteo = examplemeteo, dates = dates, summary_frequency = "month", 
                    SpParams = SpParamsMED, progress = FALSE)
  expect_s3_class(s1, "spwb_land")
  expect_s3_class(g1, "growth_land")
  types <- medfateland:::.getWatershedWaterBalancePlotTypes()
  for(type in types) {
    expect_s3_class(plot(s1, type), "ggplot")
    expect_s3_class(plot(g1, type), "ggplot")
  }
  expect_s3_class(unnest_summary(g1), "sf")
})

test_that("Can simulate three days over rocky landscape and watershed-level plots can be obtained",{
  s1 <- spwb_land(r, yws_rock[1:10,], meteo = examplemeteo, dates = dates, summary_frequency = "month", 
                  SpParams = SpParamsMED, progress = FALSE)
  g1 <- growth_land(r, yws_rock[1:10,], meteo = examplemeteo, dates = dates, summary_frequency = "month", 
                    SpParams = SpParamsMED, progress = FALSE)
  expect_s3_class(s1, "spwb_land")
  expect_s3_class(g1, "growth_land")
  types <- medfateland:::.getWatershedWaterBalancePlotTypes()
  for(type in types) {
    expect_s3_class(plot(s1, type), "ggplot")
    expect_s3_class(plot(g1, type), "ggplot")
  }
})
test_that("Can simulate three days over landscape with dates in column",{
  expect_s3_class(spwb_land(r, yws_swpb[1:10,], meteo = examplemeteo2, dates = dates, summary_frequency = "month", 
                            SpParams = SpParamsMED, progress = FALSE), "spwb_land")
  expect_s3_class(growth_land(r, yws_growth[1:10,], meteo = examplemeteo2, dates = dates, summary_frequency = "month", 
                              SpParams = SpParamsMED, progress = FALSE), "growth_land")
})

test_that("Can simulate three days with additional summaries",{
  local_control = defaultControl()
  local_control$fireHazardResults = TRUE
  yws_swpb_fh <- initialize_landscape(example_watershed, SpParams = SpParamsMED, local_control = local_control,
                                   model = "spwb", progress = FALSE)
  yws_growth_fh <- initialize_landscape(example_watershed, SpParams = SpParamsMED, local_control = local_control,
                                     model = "growth", progress = FALSE)
  
  expect_s3_class(spwb_land(r, yws_swpb_fh[1:10,], meteo = examplemeteo2, dates = dates, summary_frequency = "month", 
                            summary_blocks = c("FireHazard", "Stand","WaterBalance"),
                            SpParams = SpParamsMED, progress = FALSE), "spwb_land")
  expect_s3_class(growth_land(r, yws_growth_fh[1:10,], meteo = examplemeteo2, dates = dates, summary_frequency = "month", 
                              summary_blocks = c("Stand","WaterBalance", "CarbonBalance"),
                              SpParams = SpParamsMED, progress = FALSE), "growth_land") # FireHazard does not work with medfate 4.8.3
})

yws = example_watershed
yws$crop_factor = NA
yws$crop_factor[yws$land_cover_type=="agriculture"] = 0.75

# Translate to numeric codes
f <- yws$forest[[4]]
for(i in 1:nrow(f$treeData)) {
  f$treeData$Species[i] <- SpParamsMED$SpIndex[SpParamsMED$Name==f$treeData$Species[i]]
}
f$treeData$Species <- as.numeric(f$treeData$Species)
for(i in 1:nrow(f$shrubData)) {
  f$shrubData$Species[i] <- SpParamsMED$SpIndex[SpParamsMED$Name==f$shrubData$Species[i]]
}
f$shrubData$Species <- as.numeric(f$shrubData$Species)
yws$forest[[4]] <- f

test_that("Can simulate one year of fordyn over landscape using new interpolator",{
  skip_on_cran()
  g1 <- fordyn_land(r, yws[1:10,], meteo = interpolator,
                    SpParams = SpParamsMED, progress = FALSE)
  expect_s3_class(g1, "fordyn_land")
  expect_s3_class(unnest_summary(g1), "sf")
  
})

test_that("Can simulate with fordyn over landscape when wildland cells have no cohorts",{
  skip_on_cran()
  meteo2001 <- examplemeteo
  meteo2002 <- examplemeteo
  meteo2002$Precipitation <- meteo2002$Precipitation/2
  meteo2002$dates <- seq(as.Date("2002-01-01"), 
                         as.Date("2002-12-31"), by="day")
  meteo_01_02 <- rbind(meteo2001, meteo2002)
  
  g1 <- fordyn_land(r, yws_nocohorts[1:10,], meteo = meteo_01_02,
                    dispersal_control = NULL,
                    SpParams = SpParamsMED, progress = TRUE)
  expect_s3_class(g1, "fordyn_land")
  expect_s3_class(unnest_summary(g1), "sf")
  
})

# The following test is too long for CRAN
# test_that("Can simulate three days over landscape using new interpolator",{
#   expect_s3_class(spwb_land(r, yws_swpb, meteo = interpolator, summary_frequency = "month",
#                             SpParams = SpParamsMED, progress = FALSE), "spwb_land")
#   expect_s3_class(growth_land(r, yws_growth, meteo = interpolator, summary_frequency = "month",
#                               SpParams = SpParamsMED, progress = FALSE), "growth_land")
# })

test_that("Leaf area of cut trees and shrub density are reduced by management in fordyn_land",{
  skip_on_cran()
  f <- emptyforest(ntree = 2, nshrub = 1)
  f$treeData$Species <- "Quercus ilex"
  f$treeData$DBH <- c(10, 20)
  f$treeData$Height <- c(600, 850)
  f$treeData$N <- c(600, 200)
  f$shrubData$Species <- "Erica multiflora"
  f$shrubData$Cover <- 30
  f$shrubData$Height <- 80
  f$treeData$Z50 <- f$shrubData$Z50 <- 300
  f$treeData$Z95 <- f$shrubData$Z95 <- 1500
  yws_man <- yws[1:3,]
  cell <- which(yws_man$land_cover_type=="wildland")
  yws_man$management_arguments <- vector("list", nrow(yws_man))
  for(i in cell) {
    yws_man$forest[[i]] <- f
    # Single intervention at the end of the first year
    args <- defaultManagementArguments()
    args$type <- "irregular"
    args$targetTreeSpecies <- "all"
    args$thinning <- "systematic"
    args$thinningMetric <- "BA"
    args$thinningThreshold <- 1
    args$thinningPerc <- 50
    args$minThinningInterval <- 1000
    args$yearsSinceThinning <- 1000
    args$understoryMaximumCover <- 5
    yws_man$management_arguments[[i]] <- args
  }
  # Last days of one year and first days of the following one
  meteo <- rbind(examplemeteo[356:365,], examplemeteo[1:10,])
  meteo$dates <- seq(as.Date("2001-12-22"), as.Date("2002-01-10"), by = "day")
  control <- defaultControl()
  control$allowRecruitment <- FALSE
  control$allowResprouting <- FALSE
  above <- function(days, management_function) {
    g <- fordyn_land(r, yws_man, meteo = meteo[days,], SpParams = SpParamsMED, local_control = control,
                     dispersal_control = NULL, management_function = management_function, progress = FALSE)
    g$sf$state[[cell[1]]]$above
  }
  uncut <- above(1:10, NULL)
  cut <- above(1:10, defaultManagementFunction)
  isTree <- is.na(uncut$Cover)
  expect_equal(sum(isTree), 2)
  prop <- cut$N/uncut$N
  expect_equal(prop[isTree], c(0.5, 0.5), tolerance = 0.01)
  expect_equal(prop[!isTree], cut$Cover[!isTree]/uncut$Cover[!isTree])
  expect_equal(cut$Cover[!isTree], 5)
  # Leaf area per individual does not change
  expect_equal(cut$LAI_live, uncut$LAI_live*prop)
  expect_equal(cut$LAI_expanded, uncut$LAI_expanded*prop)
  # Shrub cover is not recovered, and tree leaf area remains lower, at the beginning of next year
  cut_next <- above(1:20, defaultManagementFunction)
  expect_lt(cut_next$Cover[!isTree], 5.5)
  expect_lt(sum(cut_next$LAI_expanded[isTree]), 0.6*sum(uncut$LAI_expanded[isTree]))
})
