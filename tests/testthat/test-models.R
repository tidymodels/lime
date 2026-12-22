test_that("parsnip regression models are supported", {
  skip_if_not_installed("parsnip")
  skip_if_not_installed("ranger")

  model <- parsnip::fit(
    parsnip::set_engine(
      parsnip::rand_forest(mode = "regression", trees = 20),
      "ranger"
    ),
    Sepal.Length ~ .,
    data = iris[, 1:4]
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

  raw <- predict_model(model, iris[1:3, 1:4], type = "raw")
  expect_named(raw, "Response")
  expect_s3_class(raw$Response, "factor")

  prob <- predict_model(model, iris[1:3, 1:4], type = "prob")
  expect_named(prob, levels(iris$Species))
  expect_shape(prob, nrow = 3)
})
