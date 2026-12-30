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
  f$herbData <- data.frame(Species = "Herbaceous C3", Cover = c(10, 20, 30),
                           Height = c(15, 20, 25), Z50 = 100, Z95 = 300)
  example_records$forest[[i]] <- f
}
zero_columns <- c("zero_tree_dbh", "zero_tree_height", "zero_tree_density", "zero_shrub_cover", "zero_shrub_height",
                  "zero_herb_cover", "zero_herb_height")

test_that("zero and negative values are reported and filtered for each attribute", {
  expect_false(any(as.matrix(check_forests(example_records, verbose = FALSE))))
  cases <- list(c("treeData", "DBH"), c("treeData", "Height"), c("treeData", "N"),
                c("shrubData", "Cover"), c("shrubData", "Height"),
                c("herbData", "Cover"), c("herbData", "Height"))
  for(value in c(0, -1)) for(j in seq_along(cases)) {
    tab <- cases[[j]][1]
    x <- example_records
    x$forest[[1]][[tab]][[cases[[j]][2]]][2] <- value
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

test_that("missing and wrong herb values are reported and filtered", {
  herb_name <- SpParamsMED$Name[SpParamsMED$GrowthForm=="Herb"][1]
  x <- example_records
  for(i in 1:2) x$forest[[i]]$herbData$Species <- herb_name
  expect_false(any(as.matrix(check_forests(x, SpParams = SpParamsMED, verbose = FALSE))))
  cases <- list(herb_species = list("Species", NA), wrong_herb_species = list("Species", "kk"), 
                herb_cover = list("Cover", NA), herb_height = list("Height", NA))
  for(column in names(cases)) {
    x_wrong <- x
    x_wrong$forest[[1]]$herbData[[cases[[column]][[1]]]][2] <- cases[[column]][[2]]
    out <- check_forests(x_wrong, SpParams = SpParamsMED, verbose = FALSE)
    expect_equal(names(out)[unlist(out[1, ])], column)
    expect_false(any(unlist(out[2, ])))
    y <- check_forests(x_wrong, SpParams = SpParamsMED, missing_action = "filter", verbose = FALSE)
    expected <- x
    expected$forest[[1]]$herbData <- expected$forest[[1]]$herbData[-2, ]
    expect_equal(y, expected, ignore_attr = "row.names")
  }
})

test_that("filtered forests can be initialized", {
  x <- example_ifn[1:2, ]
  f <- example_records$forest[[1]]
  f$herbData$Species <- SpParamsMED$Name[SpParamsMED$GrowthForm=="Herb"][1]
  f$treeData$N[1] <- -1
  f$shrubData$Height[1] <- 0
  f$herbData$Cover[1] <- -1
  f$herbData$Height[2] <- NA
  x$forest[[1]] <- f
  init <- function(x) initialize_landscape(x, SpParamsMED, defaultControl(), model = "growth", progress = FALSE)
  if(utils::packageVersion("medfate") >= "5.3.0") expect_error(init(x), "row #1\\.")
  y <- check_forests(x, missing_action = "filter", zero_action = "filter", verbose = FALSE)
  expect_s3_class(init(y)$state[[1]], "growthInput")
})
