test_that("feature selection errors are informative", {
  x <- matrix(rnorm(40), ncol = 4)
  expect_snapshot(
    select_features("nope", x, rnorm(10), rep(1, 10), 2),
    error = TRUE
  )
})
