library(medfateland)
library(meteoland)

data("example_ifn")
ypts_swpb <- initialize_landscape(example_ifn[1:2,], SpParams = SpParamsMED, local_control = defaultControl(),
                                 model = "spwb", progress = FALSE)
ypts_growth <- initialize_landscape(example_ifn[1:2,], SpParams = SpParamsMED, local_control = defaultControl(),
                                   model = "growth", progress = FALSE)

data("examplemeteo")
data("SpParamsMED")
dates = seq(as.Date("2001-03-01"), as.Date("2001-03-01"), by="day")

ypts_swpb_meteo <- ypts_swpb[1:2,]
ypts_swpb_meteo$meteo <- list(examplemeteo, examplemeteo)

ypts_growth_meteo <- ypts_growth[1:2,]
ypts_growth_meteo$meteo <- list(examplemeteo, examplemeteo)

test_that("Can simulate one day over landscape",{
  expect_s3_class(spwb_spatial(ypts_swpb[1:2,], meteo = examplemeteo, dates = dates, 
                             SpParams = SpParamsMED, progress = FALSE), "sf")
  expect_s3_class(spwb_spatial(ypts_swpb_meteo, meteo = NULL, dates = dates, 
                               SpParams = SpParamsMED, progress = FALSE), "sf")
  expect_s3_class(growth_spatial(ypts_growth[1:2,],, meteo = examplemeteo, dates = dates, 
                             SpParams = SpParamsMED, progress = FALSE), "sf")
  expect_s3_class(growth_spatial(ypts_growth_meteo, meteo = NULL, dates = dates, 
                                 SpParams = SpParamsMED, progress = FALSE), "sf")
})


test_that("Can simulate one year forest dynamics with management",{
  expect_s3_class(fordyn_spatial(example_ifn[1,], meteo = examplemeteo, 
                               SpParams = SpParamsMED, progress = FALSE), "sf")
})

test_that("Can simulate 3 days over landscape using new meteoland interpolator",{
  interpolator = meteoland::with_meteo(meteoland_meteo_example, verbose = FALSE) |>
    meteoland::create_meteo_interpolator(params = defaultInterpolationParams(), verbose = FALSE)
  datesMeteo <- as.Date(stars::st_get_dimension_values(interpolator, "date"))
  expect_s3_class(spwb_spatial(ypts_swpb[1,], meteo = interpolator, dates = datesMeteo[1:3],
                               SpParams = SpParamsMED, progress = FALSE), "sf")
  expect_s3_class(growth_spatial(ypts_growth[1,], meteo = interpolator, dates = datesMeteo[1:3],
                               SpParams = SpParamsMED, progress = FALSE), "sf")
})

test_that("Uninitialized stands give the same result with and without parallelization",{
  skip_on_cran()
  data("example_watershed")
  x <- example_watershed[c(which(example_watershed$land_cover_type=="wildland")[1:3],
                           which(example_watershed$land_cover_type=="agriculture")[1],
                           which(example_watershed$land_cover_type=="rock")[1]),]
  x$crop_factor <- 0.75
  x$local_control <- vector("list", nrow(x))
  x$local_control[[2]] <- defaultControl(soilDomains = "single")
  for(fun in list(spwb_spatial, growth_spatial)) {
    serial <- fun(x, meteo = examplemeteo, dates = dates, SpParams = SpParamsMED, progress = FALSE)
    parallel <- fun(x, meteo = examplemeteo, dates = dates, SpParams = SpParamsMED, progress = FALSE,
                    parallelize = TRUE, num_cores = 2)
    expect_equal(parallel$state, serial$state)
    expect_equal(parallel$result, serial$result)
  }
})

test_that("Pedotransfer function is taken from control when initializing",{
  control <- defaultControl()
  control$VG_PTF <- "Carsel"
  x_init <- initialize_landscape(example_ifn[1:2,], SpParams = SpParamsMED, local_control = control, progress = FALSE)
  s1 <- spwb_spatial(example_ifn[1:2,], meteo = examplemeteo, dates = dates, SpParams = SpParamsMED,
                     local_control = control, progress = FALSE)
  s2 <- spwb_spatial(x_init, meteo = examplemeteo, dates = dates, SpParams = SpParamsMED,
                     local_control = control, progress = FALSE)
  expect_equal(s1$state, s2$state)
})
