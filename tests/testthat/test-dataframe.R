library(MASS)

test_that("lime explanation only produces one entry per case and feature", {
  # Split up the data set
  iris_train <- iris[, 1:4]
  iris_lab <- iris[[5]]

  # Create Random Forest model on iris data
  model <- lda(iris_train, iris_lab)

  # Create explanation function
  explainer <- lime(iris_train, model)

  # Explain new observation. This should yield a tibble with one row, because it's one case, one feature, one label
  explanations <- explain(
    iris_train[1, ],
    explainer,
    n_labels = 1,
    n_features = 1,
    feature_select = 'forward_selection'
  )
  expect_equal(nrow(explanations), 1)
})

test_that("lime.data.frame() checks its arguments", {
  iris_train <- iris[, 1:4]
  model <- MASS::lda(iris_train, iris[[5]])

  expect_snapshot(lime(iris_train, model, preprocess = "no"), error = TRUE)
})

test_that("lime.data.frame() warns about problematic columns", {
  iris_train <- iris[, 1:4]
  model <- MASS::lda(iris_train, iris[[5]])

  constant <- transform(iris_train, Constant = 1)
  expect_snapshot(. <- lime(constant, model))

  low_variance <- transform(iris_train, Rare = c(1, rep(0, 149)))
  expect_snapshot(. <- lime(low_variance, model))
})

test_that("lime.data.frame() errors on unknown feature types", {
  iris_train <- iris[, 1:4]
  model <- MASS::lda(iris_train, iris[[5]])

  odd <- iris_train
  odd$Odd <- as.complex(1:150)
  expect_snapshot(lime(odd, model), error = TRUE)
})

test_that("explain.data.frame() checks its arguments", {
  iris_train <- iris[, 1:4]
  model <- MASS::lda(iris_train, iris[[5]])
  explainer <- lime(iris_train, model)

  expect_snapshot(error = TRUE, {
    explain(iris_train[1, ], list(), n_labels = 1, n_features = 2)
    explain(iris_train[1, ], explainer, n_features = 2)
    explain(
      iris_train[1, ],
      explainer,
      n_labels = 1,
      n_features = 2,
      labels = "setosa"
    )
    explain(iris_train[1, ], explainer, n_labels = 1, n_features = 0)
    explain(iris_train[1, ], explainer, n_labels = 1, n_features = 2.5)
    explain(
      iris_train[1, ],
      explainer,
      n_labels = 1,
      n_features = 2,
      n_permutations = NA
    )
  })
})

test_that("explain() warns when labels are given for regression", {
  skip_if_not_installed("ranger")
  model <- ranger::ranger(Sepal.Length ~ ., data = iris[, 1:4])
  explainer <- lime(iris[, 2:4], model)

  expect_snapshot(
    . <- explain(iris[1, 2:4], explainer, n_labels = 1, n_features = 2)
  )
})
