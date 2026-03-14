context("random")

test_that("make.test.df creates data frame with correct dimensions", {
  df <- make.test.df(10, 3, "continuous")
  expect_equal(nrow(df), 10)
  expect_equal(ncol(df), 3)
  expect_true(is.data.frame(df))
})

test_that("make.test.column.binary returns logical vector", {
  col <- make.test.column.binary(100)
  expect_equal(length(col), 100)
  expect_true(is.logical(col))
})

test_that("make.test.column.binary respects weight", {
  set.seed(42)
  col <- make.test.column.binary(10000, weight = 1.0)
  expect_true(all(col))
  col <- make.test.column.binary(10000, weight = 0.0)
  expect_true(all(!col))
})

test_that("make.test.column.continuous.uniform returns values in range", {
  col <- make.test.column.continuous.uniform(1000, interval = c(5, 10))
  expect_true(all(col >= 5 & col <= 10))
  expect_equal(length(col), 1000)
})

test_that("make.test.column.ordinal samples from draw values", {
  col <- make.test.column.ordinal(100, draw = c(1, 2, 3))
  expect_true(all(col %in% c(1, 2, 3)))
  expect_equal(length(col), 100)
})

test_that("make.test.column.categorical samples from draw values", {
  col <- make.test.column.categorical(100, draw = c("X", "Y"))
  expect_true(all(col %in% c("X", "Y")))
  expect_equal(length(col), 100)
})

test_that("make.test.column dispatches correctly by type", {
  expect_true(is.logical(make.test.column(10, "binary")))
  expect_true(is.numeric(make.test.column(10, "continuous")))
  expect_true(is.numeric(make.test.column(10, "ordinal")))
  expect_true(is.character(make.test.column(10, "categorical")))
})

test_that("make.test.column rejects unknown type", {
  expect_error(make.test.column(10, "unknown"), "Did not recognize")
})
