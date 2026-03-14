context("knn")

test_that("get.nearest.neighbor finds the closest row", {
  df <- data.frame(a = c(1, 2, 10), b = c(1, 2, 10))
  result <- get.nearest.neighbor(df, 1, except = 1)
  expect_equal(result, 2)
})

test_that("get.nearest.neighbor excludes specified rows", {
  df <- data.frame(a = c(1, 2, 10), b = c(1, 2, 10))
  result <- get.nearest.neighbor(df, 1, except = c(1, 2))
  expect_equal(result, 3)
})

test_that("get.nearest.neighbor returns self when no NAs present", {
  df <- data.frame(a = c(1, 2, 3), b = c(4, 5, 6))
  result <- get.nearest.neighbor(df, 2, except = 2)
  expect_equal(result, 2)
})

test_that("get.k.nearest.neighbors returns k neighbors", {
  df <- data.frame(a = c(0, 1, 5, 10), b = c(0, 1, 5, 10))
  df[1, "a"] <- NA
  result <- get.k.nearest.neighbors(df, 1, 2)
  expect_equal(length(result), 2)
  expect_false(1 %in% result)
})
