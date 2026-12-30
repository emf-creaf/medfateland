library(medfateland)

data("example_ifn")
data("SpParamsMED")

test_that("no action checks return data frames", {
  expect_s3_class(check_topography(example_ifn, verbose = FALSE), "data.frame")
  expect_s3_class(check_land_cover(example_ifn, verbose = FALSE), "data.frame")
  expect_s3_class(check_forests(example_ifn, verbose = FALSE), "data.frame")
  expect_s3_class(check_forests(example_ifn, SpParams = SpParamsMED, verbose = FALSE), "data.frame")
  expect_s3_class(check_soils(example_ifn, verbose = FALSE), "data.frame")
})
test_that("filter action checks return sf", {
  expect_s3_class(check_topography(example_ifn, missing_action = "filter", verbose = FALSE), "sf")
  expect_s3_class(check_land_cover(example_ifn, missing_action = "filter", verbose = FALSE), "sf")
  expect_s3_class(check_forests(example_ifn, missing_action = "filter", verbose = FALSE), "sf")
  expect_s3_class(check_forests(example_ifn, SpParams = SpParamsMED, missing_action = "filter", verbose = FALSE), "sf")
})
test_that("default action checks return sf", {
  expect_s3_class(check_topography(example_ifn, missing_action = "default", verbose = FALSE), "sf")
  expect_s3_class(check_land_cover(example_ifn, missing_action = "default", verbose = FALSE), "sf")
  expect_s3_class(check_soils(example_ifn, missing_action = "default", verbose = FALSE), "sf")
})

example_wrong <- example_ifn
example_wrong$forest[[1]]$treeData$Species[2] <- "kk"
example_corrected <- check_forests(example_wrong, SpParams = SpParamsMED, missing_action = "filter")
example_wrong_2 <- example_ifn
example_wrong_2$forest[1] <- list(NULL)
example_corrected_2 <- check_forests(example_wrong_2, SpParams = SpParamsMED, default_forest = emptyforest())
test_that("filter action on wrong forests works", {
  expect_s3_class(check_forests(example_wrong, SpParams = SpParamsMED, missing_action = "filter", verbose = FALSE), "sf")
  expect_false(any(as.matrix( check_forests(example_corrected, SpParams = SpParamsMED, verbose = FALSE))))
  expect_true(any(as.matrix( check_forests(example_wrong_2, SpParams = SpParamsMED, verbose = FALSE))))
  expect_false(any(as.matrix( check_forests(example_corrected_2, SpParams = SpParamsMED, verbose = FALSE))))
})

# Two stands with known tree and shrub records, the first one to be modified
example_records <- example_ifn[1:2, ]
for(i in 1:2) {
  f <- medfate::emptyforest()
  f$treeData <- data.frame(Species = "Pinus halepensis", N = c(100, 200, 300, 400),
                           DBH = c(10, 20, 30, 40), Height = c(500, 600, 700, 800),
                           Z50 = 100, Z95 = 300)
  f$shrubData <- data.frame(Species = "Quercus coccifera", Cover = c(10, 20, 30),
                            Height = c(50, 60, 70), Z50 = 100, Z95 = 300)
  example_records$forest[[i]] <- f
}
zero_columns <- c("zero_tree_dbh", "zero_tree_height", "zero_tree_density", "zero_shrub_cover", "zero_shrub_height")

test_that("zero values are reported and filtered for each attribute", {
  expect_false(any(as.matrix(check_forests(example_records, verbose = FALSE))))
  cases <- list(c("treeData", "DBH"), c("treeData", "Height"), c("treeData", "N"),
                c("shrubData", "Cover"), c("shrubData", "Height"))
  for(j in seq_along(cases)) {
    tab <- cases[[j]][1]
    x <- example_records
    x$forest[[1]][[tab]][[cases[[j]][2]]][2] <- 0
    out <- check_forests(x, verbose = FALSE)
    expect_equal(names(out)[unlist(out[1, ])], zero_columns[j])
    expect_false(any(unlist(out[2, ])))
    # Zeros are not missing values
    expect_equal(check_forests(x, missing_action = "filter", verbose = FALSE), x)
    y <- check_forests(x, zero_action = "filter", verbose = FALSE)
    expected <- x
    expected$forest[[1]][[tab]] <- expected$forest[[1]][[tab]][-2, ]
    expect_s3_class(y, "sf")
    expect_equal(y, expected, ignore_attr = "row.names")
  }
})

test_that("missing and zero filters are independent and can be combined", {
  x <- example_records
  x$forest[[1]]$treeData$DBH[1] <- NA
  x$forest[[1]]$treeData$N[3] <- 0
  x$forest[[1]]$shrubData$Cover[1] <- NA
  x$forest[[1]]$shrubData$Height[2] <- 0
  y_mis <- check_forests(x, missing_action = "filter", verbose = FALSE)
  expect_equal(y_mis$forest[[1]]$treeData$Height, c(600, 700, 800))
  expect_equal(y_mis$forest[[1]]$shrubData$Cover, c(20, 30))
  y_zero <- check_forests(x, zero_action = "filter", verbose = FALSE)
  expect_equal(y_zero$forest[[1]]$treeData$Height, c(500, 600, 800))
  expect_equal(y_zero$forest[[1]]$shrubData$Height, c(50, 70))
  y_both <- check_forests(x, missing_action = "filter", zero_action = "filter", verbose = FALSE)
  expect_equal(y_both$forest[[1]]$treeData$Height, c(600, 800))
  expect_equal(y_both$forest[[1]]$shrubData$Height, 70)
  expect_equal(y_both$forest[[2]], x$forest[[2]])
  expect_false(any(as.matrix(check_forests(y_both, verbose = FALSE))))
})

test_that("stands are kept when all records are filtered", {
  x <- example_records
  x$forest[[1]]$treeData$N <- 0
  y <- check_forests(x, zero_action = "filter", verbose = FALSE)
  expect_equal(nrow(y), 2)
  expect_s3_class(y$forest[[1]], "forest")
  expect_equal(nrow(y$forest[[1]]$treeData), 0)
  expect_equal(nrow(y$forest[[1]]$shrubData), 3)
})

test_that("invalid zero_action is rejected", {
  expect_error(check_forests(example_records, zero_action = "default"))
})
