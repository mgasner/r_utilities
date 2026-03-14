context("plot.predictions - plot.roc")

test_that("plot.roc runs without error on a perfect classifier", {
  correct <- rep(1.0, 50)
  expect_silent(pdf(tempfile()))
  plot.roc(correct, show.reference = FALSE)
  dev.off()
})

test_that("plot.roc runs without error on a random classifier", {
  set.seed(42)
  correct <- runif(100)
  pdf(tempfile())
  plot.roc(correct)
  dev.off()
})

test_that("plot.roc respects add parameter", {
  correct1 <- rep(0.9, 50)
  correct2 <- rep(0.5, 50)
  pdf(tempfile())
  plot.roc(correct1, show.reference = FALSE)
  plot.roc(correct2, add = TRUE)
  dev.off()
})
