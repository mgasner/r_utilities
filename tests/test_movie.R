context("movie - omit")

test_that("omit introduces NAs into a data frame", {
  df <- data.frame(a = 1:10, b = 11:20, c = 21:30)
  result <- omit(df, 50)
  total_cells <- nrow(result) * ncol(result)
  num_na <- sum(is.na(result))
  expect_equal(num_na, floor(total_cells * 50 / 100))
})

test_that("omit with 0 percent changes nothing", {
  df <- data.frame(a = 1:5, b = 6:10)
  result <- omit(df, 0)
  expect_equal(sum(is.na(result)), 0)
})

test_that("omit preserves data frame dimensions", {
  df <- data.frame(x = 1:20, y = 21:40)
  result <- omit(df, 30)
  expect_equal(nrow(result), 20)
  expect_equal(ncol(result), 2)
})
