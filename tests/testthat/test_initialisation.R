library(medfateland)

test_that("Can build from forestables",{
  testthat::skip_on_ci()
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("mdbtools")
  testthat::skip_if_not_installed("forestables")
  require(forestables, quietly = TRUE)
  ifn4_example <- forestables::ifn_output_example|>
    dplyr::filter(version == "ifn4")
  expect_s3_class(parse_forestable(ifn4_example[1:4,]), "sf")
  expect_s3_class(parse_forestable(ifn4_example[1:4,], keepUnfilteredCopy = TRUE), "sf")
  ifn4_deadwood <- readRDS("~/mcaceres_work/model_development/medfate_evaluation/DeadWoodEvaluation/Rdata/IFN4_deadwood_volume_carbon.rds")
  ifn4_example_deadwood <- ifn4_example |>
    dplyr::left_join(ifn4_deadwood, by = c("id_unique_code", "plot", "country", "version", 
                                           "class", "subclass", "province_code")) |>
    dplyr::filter(version == "ifn4")
  expect_s3_class(parse_forestable(ifn4_example_deadwood[1:4,]), "sf")
  expect_s3_class(parse_forestable(ifn4_example_deadwood[1:4,], keepUnfilteredCopy = TRUE), "sf")
})
test_that("Can build from forestables",{
  testthat::skip_on_ci()
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("mdbtools")
  testthat::skip_if_not_installed("forestables")
  ifn4_example <- forestables::ifn_output_example|>
    dplyr::filter(version == "ifn4")
  expect_s3_class(parse_forestable(ifn4_example[1:4,]), "sf")
  expect_s3_class(parse_forestable(ifn4_example[1:4,], keepUnfilteredCopy = TRUE), "sf")
  ifn4_deadwood <- readRDS("~/mcaceres_work/model_development/medfate_evaluation/DeadWoodEvaluation/Rdata/IFN4_deadwood_volume_carbon.rds")
  ifn4_example_deadwood <- ifn4_example |>
    dplyr::left_join(ifn4_deadwood, by = c("id_unique_code", "plot", "country", "version", 
                                           "class", "subclass", "province_code")) |>
    dplyr::filter(version == "ifn4")
  expect_s3_class(parse_forestable(ifn4_example_deadwood[1:4,]), "sf")
  expect_s3_class(parse_forestable(ifn4_example_deadwood[1:4,], keepUnfilteredCopy = TRUE), "sf")
})


test_that("Parallel and serial initialization give the same result",{
  testthat::skip_on_cran()
  data("example_watershed")
  data("SpParamsMED")
  x <- example_watershed
  x$crop_factor <- NA
  x$crop_factor[x$land_cover_type=="agriculture"] <- 0.75
  x$result_cell <- FALSE
  x$result_cell[c(3,6,9)] <- TRUE
  for(model in c("spwb", "growth")) {
    for(reduce in c(FALSE, TRUE)) {
      serial <- initialize_landscape(x, SpParams = SpParamsMED, local_control = defaultControl(),
                                     model = model, reduce_to_dominant = reduce, progress = FALSE)
      parallel <- initialize_landscape(x, SpParams = SpParamsMED, local_control = defaultControl(),
                                       model = model, reduce_to_dominant = reduce, progress = FALSE,
                                       parallelize = TRUE, num_cores = 2)
      expect_identical(parallel$state, serial$state)
    }
  }
})

test_that("Missing soil values are reported when initializing",{
  data("example_watershed")
  data("SpParamsMED")
  x <- example_watershed
  x$crop_factor <- 0.75
  i <- which(x$land_cover_type=="wildland")[2]
  x$soil[[i]]$clay[1] <- NA
  for(parallelize in c(FALSE, TRUE)) {
    expect_error(initialize_landscape(x, SpParams = SpParamsMED, local_control = defaultControl(), progress = FALSE,
                                      parallelize = parallelize, num_cores = 2),
                 paste0("soil #", i))
  }
})
