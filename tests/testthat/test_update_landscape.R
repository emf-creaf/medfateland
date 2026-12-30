library(medfateland)

data("example_watershed")
data("example_watershed_burnin")

# Final state, as returned by simulation functions
y <- example_watershed_burnin
has_soil <- sapply(y$state, function(s) "soil" %in% names(s))

test_that("Soil is updated from the final state",{
  expect_true(any(has_soil))
  expect_true(any(!has_soil))
  x <- update_landscape(example_watershed, y)
  expect_s3_class(x, "sf")
  expect_equal(names(x)[1], attr(x, "sf_column"))
  expect_identical(x$state, y$state)
  expect_identical(x$snowpack, y$snowpack)
  expect_identical(x$aquifer, y$aquifer)
  for(i in which(has_soil)) expect_identical(x$soil[[i]], y$state[[i]]$soil)
  # Cells whose state does not include soil (e.g. rock) are not modified
  expect_identical(x$soil[!has_soil], example_watershed$soil[!has_soil])
})

test_that("Soil is preserved when the final state is missing",{
  failed <- which(has_soil)[1:2]
  y_failed <- y
  y_failed$state[failed] <- list(NULL)
  x <- update_landscape(example_watershed, y_failed)
  expect_identical(x$soil[failed], example_watershed$soil[failed])
  expect_identical(x$soil[-failed], update_landscape(example_watershed, y)$soil[-failed])
})

test_that("Soil column is created if missing",{
  x <- example_watershed
  x$soil <- NULL
  x <- update_landscape(x, y)
  expect_length(x$soil, nrow(y))
  expect_identical(x$soil[[which(has_soil)[1]]], y$state[[which(has_soil)[1]]]$soil)
  expect_true(all(sapply(x$soil[!has_soil], is.null)))
})

test_that("Only requested columns are updated",{
  x <- update_landscape(example_watershed, y, columns = "snowpack")
  expect_identical(x$soil, example_watershed$soil)
  expect_identical(x$state, example_watershed$state)
  expect_identical(x$snowpack, y$snowpack)
})

test_that("Objects without rows are accepted",{
  expect_equal(nrow(update_landscape(example_watershed[0,], y[0,])), 0)
})
