test_that("ranger classifiers return one predicted class per row", {
  skip_if_not_installed("ranger")
  data <- iris
  data$Species <- factor(data$Species, levels = rev(levels(data$Species)))
  newdata <- data[c(1, 51, 101), 1:4]

  for (probability in c(FALSE, TRUE)) {
    model <- ranger::ranger(
      Species ~ .,
      data = data,
      num.trees = 21,
      seed = 13,
      probability = probability
    )
    raw <- predict_model(model, newdata, type = "raw")
    prob <- predict_model(model, newdata, type = "prob")

    expect_named(raw, "Response")
    expect_identical(raw$Response, data$Species[c(1, 51, 101)])
    expect_named(prob, levels(data$Species))
    expect_equal(unname(rowSums(prob)), rep(1, 3))
  }
})

test_that("ranger votes use the trees requested without needing OOB estimates", {
  skip_if_not_installed("ranger")
  model <- ranger::ranger(
    Species ~ .,
    data = iris,
    num.trees = 20,
    seed = 13,
    oob.error = FALSE
  )
  prob <- predict_model(model, iris[1, 1:4], type = "prob", num.trees = 5)

  expect_named(prob, levels(iris$Species))
  expect_equal(unname(unlist(prob)), c(1, 0, 0))
})

test_that("numeric ranger classes retain their original values", {
  skip_if_not_installed("ranger")
  data <- iris
  data$Species <- c(30, 10, 20)[data$Species]

  for (probability in c(FALSE, TRUE)) {
    model <- ranger::ranger(
      Species ~ .,
      data = data,
      num.trees = 21,
      seed = 13,
      classification = TRUE,
      probability = probability
    )
    newdata <- data[1, 1:4]
    raw <- predict_model(model, newdata, type = "raw")
    prob <- predict_model(model, newdata, type = "prob")
    expect_equal(raw$Response, 30)
    expect_setequal(names(prob), c("10", "20", "30"))
    expect_equal(prob[["30"]], 1)
  }
})
