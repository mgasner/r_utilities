context("time.series")

test_that("as.return.series computes returns correctly", {
  raw <- c(100, 110, 121)
  rs <- as.return.series(raw)
  expect_true(is.na(rs[1]))
  expect_equal(rs[2], 0.1)
  expect_equal(rs[3], 0.1)
})

test_that("as.log.return.series computes log returns correctly", {
  raw <- c(100, 110)
  rs <- as.log.return.series(raw)
  expect_true(is.na(rs[1]))
  expect_equal(rs[2], log(110 / 100))
})

test_that("as.diff.series computes differences correctly", {
  raw <- c(10, 13, 18)
  ds <- as.diff.series(raw)
  expect_true(is.na(ds[1]))
  expect_equal(ds[2], 3)
  expect_equal(ds[3], 5)
})

test_that("as.raw.series inverts as.return.series", {
  raw <- c(100, 110, 121)
  rs <- as.return.series(raw)
  recovered <- as.raw.series(rs[2:3], start = 100, type = "return")
  expect_equal(recovered[1], 110)
  expect_equal(recovered[2], 121)
})

test_that("as.raw.series inverts as.log.return.series", {
  raw <- c(100, 110, 120)
  rs <- as.log.return.series(raw)
  recovered <- as.raw.series(rs[2:3], start = 100, type = "log")
  expect_equal(recovered[1], 110, tolerance = 1e-10)
  expect_equal(recovered[2], 120, tolerance = 1e-10)
})

test_that("as.raw.series inverts as.diff.series", {
  raw <- c(10, 13, 18)
  ds <- as.diff.series(raw)
  recovered <- as.raw.series(ds[2:3], start = 10, type = "diff")
  expect_equal(recovered[1], 13)
  expect_equal(recovered[2], 18)
})

test_that("convert.ts handles NAs by skipping them", {
  raw <- c(100, NA, 110)
  rs <- as.return.series(raw)
  expect_true(is.na(rs[1]))
  expect_true(is.na(rs[2]))
  expect_equal(rs[3], 0.1)
})

test_that("as.raw.series rejects unknown type", {
  expect_error(as.raw.series(c(1, 2), start = 1, type = "bogus"),
               "Didn't recognize type")
})

test_that("make.moving.average computes rolling mean", {
  ts <- c(1, 2, 3, 4, 5)
  ma <- make.moving.average(ts, 3)
  expect_true(is.na(ma[1]))
  expect_true(is.na(ma[2]))
  expect_equal(ma[3], mean(c(1, 2, 3)))
  expect_equal(ma[4], mean(c(2, 3, 4)))
  expect_equal(ma[5], mean(c(3, 4, 5)))
})

test_that("make.moving.average handles NAs", {
  ts <- c(1, NA, 3, 4, 5)
  ma <- make.moving.average(ts, 3)
  expect_equal(ma[3], mean(c(1, 3)))
  expect_equal(ma[4], mean(c(3, 4)))
})

test_that("make.lag creates correct lags", {
  ts <- c(10, 20, 30, 40, 50)

  l0 <- make.lag(ts, 0)
  expect_equal(l0, ts)

  l1 <- make.lag(ts, 1)
  expect_true(is.na(l1[1]))
  expect_equal(l1[2:5], c(10, 20, 30, 40))

  l2 <- make.lag(ts, 2)
  expect_true(all(is.na(l2[1:2])))
  expect_equal(l2[3:5], c(10, 20, 30))
})

test_that("make.lag rejects invalid lag", {
  expect_error(make.lag(c(1, 2, 3), 3), "Invalid lag")
  expect_error(make.lag(c(1, 2, 3), 5), "Invalid lag")
})

test_that("windowize.ts creates correct windowed data frame", {
  ts <- c(10, 20, 30, 40)
  w <- windowize.ts(ts, 2, name = "price")

  expect_equal(ncol(w), 3)
  expect_equal(names(w), c("price_lag0", "price_lag1", "price_lag2"))
  expect_equal(w$price_lag0, ts)
  expect_true(is.na(w$price_lag1[1]))
  expect_equal(w$price_lag1[2:4], c(10, 20, 30))
})

test_that("windowize.df windowizes all columns", {
  df <- data.frame(a = c(1, 2, 3, 4), b = c(5, 6, 7, 8))
  w <- windowize.df(df, 1)

  expect_equal(ncol(w), 4)
  expect_true("a_lag0" %in% names(w))
  expect_true("a_lag1" %in% names(w))
  expect_true("b_lag0" %in% names(w))
  expect_true("b_lag1" %in% names(w))
})

test_that("convert.ts.df converts all columns to returns by default", {
  df <- data.frame(x = c(100, 110, 121), y = c(200, 220, 242))
  result <- convert.ts.df(df)

  expect_true(is.na(result$x[1]))
  expect_equal(result$x[2], 0.1)
  expect_equal(result$x[3], 0.1)
  expect_true(is.na(result$y[1]))
  expect_equal(result$y[2], 0.1)
  expect_equal(result$y[3], 0.1)
})
