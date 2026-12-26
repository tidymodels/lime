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

test_that("explain() warns when labels are given for regression", {
  skip_if_not_installed("ranger")
  model <- ranger::ranger(Sepal.Length ~ ., data = iris[, 1:4])
  explainer <- lime(iris[, 2:4], model)

  expect_snapshot(
    . <- explain(iris[1, 2:4], explainer, n_labels = 1, n_features = 2)
  )
})

test_that("explain.data.frame() errors when predictions contain NA", {
  data <- data.frame(num = as.numeric(1:20), int = 20:1)
  model <- as_regressor(structure(list(), class = "na_model"))
  local_mocked_bindings(
    predict_model = \(x, newdata, type, ...) {
      data.frame(Response = newdata$num + newdata$int)
    }
  )
  explainer <- lime(data, model)
  data$num[3] <- NA

  expect_snapshot(
    explain(data[3, ], explainer, n_features = 2, n_permutations = 20),
    error = TRUE
  )
})

test_that("model_type() errors for unsupported models", {
  expect_snapshot(
    model_type(structure(list(), class = "unknown_model")),
    error = TRUE
  )
})

test_that("set_labels() warns when labels do not match the output", {
  model <- as_classifier(structure(list(), class = "a"), labels = c("a", "b"))
  expect_snapshot(. <- set_labels(data.frame(x = 1, y = 2, z = 3), model))
})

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

test_that("feature selection errors are informative", {
  x <- matrix(rnorm(40), ncol = 4)
  expect_snapshot(
    select_features("nope", x, rnorm(10), rep(1, 10), 2),
    error = TRUE
  )
})
