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

test_that("Missing or zero forest values are reported when initializing",{
  # Earlier versions of medfate do not check forest values
  testthat::skip_if_not_installed("medfate", "5.3.0")
  data("example_ifn")
  data("examplemeteo")
  data("SpParamsMED")
  has_trees <- sapply(example_ifn$forest, function(f) nrow(f$treeData)>0)
  i <- which(has_trees)[3]
  for(value in c(0, NA)) {
    x <- example_ifn
    x$forest[[i]]$treeData$DBH[1] <- value
    for(model in c("spwb", "growth")) {
      err <- expect_error(initialize_landscape(x, SpParams = SpParamsMED, local_control = defaultControl(), 
                                               model = model, progress = FALSE),
                          paste0("row #", i, "\\."))
      expect_match(conditionMessage(err), "treeData$DBH", fixed = TRUE)
      expect_match(conditionMessage(err), "check_forests")
    }
  }
  # Error raised when merging trees (x has a missing value)
  expect_error(initialize_landscape(x, SpParams = SpParamsMED, local_control = defaultControl(), 
                                    merge_trees = TRUE, progress = FALSE),
               paste0("row #", i, "\\."))
  # Error raised in parallel processes
  expect_error(initialize_landscape(x, SpParams = SpParamsMED, local_control = defaultControl(), 
                                    parallelize = TRUE, num_cores = 2, progress = FALSE),
               paste0("row #", i, "\\..*check_forests"))
  # Initialization within simulation functions
  expect_error(spwb_spatial(x, SpParamsMED, examplemeteo, local_control = defaultControl(), progress = FALSE),
               paste0("row #", i, "\\."))
  expect_error(spwb_spatial_day(x, examplemeteo, date = "2001-01-01", SpParams = SpParamsMED, 
                                local_control = defaultControl(), progress = FALSE),
               paste0("row #", i, "\\."))
  # Other errors are left unchanged
  control <- defaultControl()
  control$transpirationMode <- "wrong"
  err <- expect_error(initialize_landscape(example_ifn, SpParams = SpParamsMED, local_control = control, progress = FALSE),
                      "transpirationMode")
  expect_no_match(conditionMessage(err), "check_forests")
})
