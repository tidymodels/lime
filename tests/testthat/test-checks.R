test_that("lime.data.frame() checks its arguments", {
  iris_train <- iris[, 1:4]
  model <- MASS::lda(iris_train, iris[[5]])

  expect_snapshot(lime(iris_train, model, preprocess = "no"), error = TRUE)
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

test_that("lime.character() checks its arguments", {
  expect_snapshot(error = TRUE, {
    lime("text", model = NULL)
    lime("text", model = 1, preprocess = 1)
    lime("text", model = 1, tokenization = "a")
    lime("text", model = 1, keep_word_position = NA)
  })
})

test_that("plot_text_explanations() checks its arguments", {
  skip_if_not_installed("htmlwidgets")

  expect_snapshot(error = TRUE, {
    plot_text_explanations(1)
    plot_text_explanations(data.frame(a = 1))
  })
})

test_that("interactive_text_explanations() checks its arguments", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinythemes")

  expect_snapshot(error = TRUE, {
    interactive_text_explanations(1)
    interactive_text_explanations(list(), title = 1)
    interactive_text_explanations(list(), minimum_lentgh = 0)
  })
})
