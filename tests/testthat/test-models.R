x_iris <- iris[, 1:4]
species <- levels(iris$Species)

# lda -------------------------------------------------------------------------

test_that("lda models are supported", {
  skip_if_not_installed("MASS")

  model <- MASS::lda(x_iris, iris$Species)
  expect_identical(model_type(model), "classification")

  raw <- predict_model(model, x_iris[1:3, ], type = "raw")
  expect_named(raw, "Response")
  expect_s3_class(raw$Response, "factor")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, species)
  expect_shape(prob, nrow = 3)
  expect_equal(unname(rowSums(prob)), rep(1, 3))
})

# xgboost ---------------------------------------------------------------------

xgb_fit <- function(params, label, columns = 1:4) {
  xgboost::xgb.train(
    c(params, list(nthread = 1)),
    xgboost::xgb.DMatrix(as.matrix(x_iris[, columns]), label = label),
    nrounds = 5
  )
}

test_that("xgboost regression models are supported", {
  skip_if_not_installed("xgboost")

  model <- xgb_fit(list(objective = "reg:squarederror"), iris$Petal.Width)
  expect_identical(model_type(model), "regression")

  pred <- predict_model(model, x_iris[1:3, ], type = "raw")
  expect_named(pred, "Response")
  expect_shape(pred, dim = c(3, 1))
})

test_that("xgboost binary classification models are supported", {
  skip_if_not_installed("xgboost")

  model <- xgb_fit(
    list(objective = "binary:logistic"),
    as.numeric(iris$Species == "setosa")
  )
  expect_identical(model_type(model), "classification")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, c("1", "0"))
  expect_equal(prob[["1"]] + prob[["0"]], rep(1, 3))
})

test_that("xgboost multiclass models are supported", {
  skip_if_not_installed("xgboost")

  model <- xgb_fit(
    list(objective = "multi:softprob", num_class = 3),
    as.integer(iris$Species) - 1
  )
  expect_identical(model_type(model), "classification")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, c("1", "2", "3"))
  expect_equal(unname(rowSums(prob)), rep(1, 3), tolerance = 1e-6)
})

test_that("xgboost models with unsupported objectives are rejected", {
  skip_if_not_installed("xgboost")

  model <- xgb_fit(list(objective = "rank:pairwise"), iris$Petal.Width)
  expect_snapshot(model_type(model), error = TRUE)
})

# ranger ----------------------------------------------------------------------

test_that("ranger classification models are supported", {
  skip_if_not_installed("ranger")

  model <- ranger::ranger(Species ~ ., data = iris, num.trees = 20)
  expect_identical(model_type(model), "classification")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, species)
  expect_shape(prob, nrow = 3)
  expect_equal(unname(rowSums(prob)), rep(1, 3))
})

test_that("ranger probability models are supported", {
  skip_if_not_installed("ranger")

  model <- ranger::ranger(
    Species ~ .,
    data = iris,
    num.trees = 20,
    probability = TRUE
  )
  expect_identical(model_type(model), "classification")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, species)
  expect_equal(unname(rowSums(prob)), rep(1, 3))
})

test_that("ranger regression models are supported", {
  skip_if_not_installed("ranger")

  model <- ranger::ranger(Sepal.Length ~ ., data = x_iris, num.trees = 20)
  expect_identical(model_type(model), "regression")

  pred <- predict_model(model, x_iris[1:3, 2:4], type = "raw")
  expect_named(pred, "Response")
  expect_shape(pred, dim = c(3, 1))
})

# parsnip ---------------------------------------------------------------------

test_that("parsnip regression models are supported", {
  skip_if_not_installed("parsnip")
  skip_if_not_installed("ranger")

  model <- parsnip::fit(
    parsnip::set_engine(
      parsnip::rand_forest(mode = "regression", trees = 20),
      "ranger"
    ),
    Sepal.Length ~ .,
    data = x_iris
  )

  expect_identical(model_type(model), "regression")

  pred <- predict_model(model, iris[1:3, 2:4], type = "raw")
  expect_named(pred, "Response")
  expect_shape(pred, dim = c(3, 1))
  expect_type(pred$Response, "double")
})

test_that("parsnip classification models are supported", {
  skip_if_not_installed("parsnip")
  skip_if_not_installed("ranger")

  model <- parsnip::fit(
    parsnip::set_engine(
      parsnip::rand_forest(mode = "classification", trees = 20),
      "ranger"
    ),
    Species ~ .,
    data = iris
  )

  expect_identical(model_type(model), "classification")

  raw <- predict_model(model, x_iris[1:3, ], type = "raw")
  expect_named(raw, "Response")
  expect_s3_class(raw$Response, "factor")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, species)
  expect_shape(prob, nrow = 3)
})

# caret -----------------------------------------------------------------------

test_that("caret models are supported", {
  skip_if_not_installed("caret")
  skip_if_not_installed("rpart")

  model <- caret::train(
    x_iris,
    iris$Species,
    method = "rpart",
    trControl = caret::trainControl(method = "none"),
    tuneGrid = data.frame(cp = 0.01)
  )
  expect_identical(model_type(model), "classification")

  raw <- predict_model(model, x_iris[1:3, ], type = "raw")
  expect_named(raw, "Response")
  expect_s3_class(raw$Response, "factor")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, species)
  expect_shape(prob, nrow = 3)
})

test_that("caret regression models are supported", {
  skip_if_not_installed("caret")

  model <- caret::train(
    x_iris[, 2:4],
    x_iris$Sepal.Length,
    method = "lm",
    trControl = caret::trainControl(method = "none")
  )
  expect_identical(model_type(model), "regression")

  pred <- predict_model(model, x_iris[1:3, 2:4], type = "raw")
  expect_named(pred, "Response")
  expect_shape(pred, dim = c(3, 1))
})

# mlr -------------------------------------------------------------------------

test_that("mlr classification models are supported", {
  skip_if_not_installed("mlr")
  skip_if_not_installed("rpart")

  task <- mlr::makeClassifTask(data = iris, target = "Species")
  learner <- mlr::makeLearner("classif.rpart", predict.type = "prob")
  model <- suppressMessages(mlr::train(learner, task))
  expect_identical(model_type(model), "classification")

  raw <- predict_model(model, x_iris[1:3, ], type = "raw")
  expect_named(raw, "Response")
  expect_s3_class(raw$Response, "factor")

  prob <- predict_model(model, x_iris[1:3, ], type = "prob")
  expect_named(prob, species)
  expect_shape(prob, nrow = 3)

  expect_snapshot(
    predict_model(model, x_iris[1:3, ], type = "other"),
    error = TRUE
  )
})

test_that("mlr regression models are supported", {
  skip_if_not_installed("mlr")

  task <- mlr::makeRegrTask(data = x_iris, target = "Sepal.Length")
  model <- suppressMessages(mlr::train(mlr::makeLearner("regr.lm"), task))
  expect_identical(model_type(model), "regression")

  pred <- predict_model(model, x_iris[1:3, 2:4], type = "raw")
  expect_named(pred, "Response")
  expect_shape(pred, dim = c(3, 1))
})

# as_classifier() and as_regressor() ------------------------------------------

test_that("as_classifier() marks a model as a classifier", {
  model <- as_classifier(structure(list(), class = "custom"))

  expect_s3_class(model, "lime_classifier")
  expect_s3_class(model, "custom")
  expect_identical(model_type(model), "classification")
  expect_null(attr(model, "lime_labels"))
})

test_that("as_classifier() stores the labels", {
  model <- as_classifier(structure(list(), class = "custom"), c("a", "b"))
  expect_identical(attr(model, "lime_labels"), c("a", "b"))
})

test_that("as_regressor() marks a model as a regressor", {
  model <- as_regressor(structure(list(), class = "custom"))

  expect_s3_class(model, "lime_regressor")
  expect_identical(model_type(model), "regression")
})

test_that("wrapped models keep their class and predict_model() method", {
  skip_if_not_installed("ranger")

  model <- as_regressor(
    ranger::ranger(Sepal.Length ~ ., data = x_iris, num.trees = 20)
  )
  expect_s3_class(model, c("lime_regressor", "ranger"), exact = TRUE)
  expect_identical(model_type(model), "regression")
  expect_named(predict_model(model, x_iris[1:3, 2:4], type = "raw"), "Response")
})

test_that("set_labels() renames the output of classifiers", {
  model <- as_classifier(structure(list(), class = "a"), labels = c("a", "b"))
  res <- set_labels(data.frame(x = 1, y = 2), model)
  expect_named(res, c("a", "b"))
})

test_that("set_labels() leaves regression output alone", {
  model <- as_regressor(structure(list(), class = "a"))
  res <- set_labels(data.frame(Response = 1), model)
  expect_named(res, "Response")
})

test_that("set_labels() warns when labels do not match the output", {
  model <- as_classifier(structure(list(), class = "a"), labels = c("a", "b"))
  expect_snapshot(. <- set_labels(data.frame(x = 1, y = 2, z = 3), model))
})

test_that("model_type() errors for unsupported models", {
  expect_snapshot(
    model_type(structure(list(), class = "unknown_model")),
    error = TRUE
  )
})
