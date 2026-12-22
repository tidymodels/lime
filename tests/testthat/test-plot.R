test_that("plot_features() errors when there is nothing to plot", {
  iris_train <- iris[, 1:4]
  model <- MASS::lda(iris_train, iris[[5]])
  explanation <- explain(
    iris_train[1, ],
    lime(iris_train, model),
    n_labels = 1,
    n_features = 2
  )

  expect_snapshot(plot_features(explanation, cases = "nope"), error = TRUE)
})
