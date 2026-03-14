context("memoize")

test_that("new_cache stores and retrieves values", {
  cache <- new_cache()
  cache$set("x", 42)
  expect_true(cache$has_key("x"))
  expect_equal(cache$get("x"), 42)
})

test_that("new_cache reports missing keys", {
  cache <- new_cache()
  expect_false(cache$has_key("missing"))
})

test_that("new_cache lists keys", {
  cache <- new_cache()
  cache$set("a", 1)
  cache$set("b", 2)
  expect_setequal(cache$keys(), c("a", "b"))
})

test_that("new_cache reset clears all entries", {
  cache <- new_cache()
  cache$set("a", 1)
  cache$reset()
  expect_false(cache$has_key("a"))
  expect_equal(length(cache$keys()), 0)
})

test_that("memoize caches function results", {
  call_count <- 0
  slow_fn <- function(x) {
    call_count <<- call_count + 1
    x * 2
  }
  memo_fn <- memoize(slow_fn)

  expect_equal(memo_fn(5), 10)
  expect_equal(call_count, 1)
  expect_equal(memo_fn(5), 10)
  expect_equal(call_count, 1)
  expect_equal(memo_fn(3), 6)
  expect_equal(call_count, 2)
})

test_that("memoize distinguishes different arguments", {
  memo_fn <- memoize(function(x, y) x + y)
  expect_equal(memo_fn(1, 2), 3)
  expect_equal(memo_fn(2, 1), 3)
  expect_equal(memo_fn(3, 4), 7)
})
