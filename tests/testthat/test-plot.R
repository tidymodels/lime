classification_explanation <- function() {
  x <- iris[, 1:4]
  model <- MASS::lda(x, iris$Species)
  set.seed(1)
  explain(
    x[c(1, 51, 101), ],
    lime(x, model),
    n_labels = 1,
    n_features = 3,
    n_permutations = 200
  )
}

regression_explanation <- function() {
  x <- iris[, 2:4]
  model <- ranger::ranger(iris$Sepal.Length ~ ., data = x, num.trees = 20)
  set.seed(1)
  explain(x[1:2, ], lime(x, model), n_features = 2, n_permutations = 200)
}

test_that("plot_features() plots the weights of a classification", {
  explanation <- classification_explanation()

  p <- plot_features(explanation)

  expect_s3_class(p, "ggplot")
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_s3_class(p$layers[[1]]$geom, "GeomCol")
  expect_s3_class(p$facet, "FacetWrap")
  expect_s3_class(p$coordinates, "CoordFlip")
  expect_identical(p$labels$y, "Weight")
  expect_identical(p$labels$x, "Feature")

  expect_shape(built$data[[1]], nrow = nrow(explanation))
  expect_setequal(
    built$data[[1]]$ymin + built$data[[1]]$ymax,
    explanation$feature_weight
  )
  expect_identical(levels(p$data$type), c("Supports", "Contradicts"))
  expect_identical(
    as.character(p$data$type),
    ifelse(explanation$feature_weight > 0, "Supports", "Contradicts")
  )
})

test_that("plot_features() makes a panel for each case and label", {
  explanation <- classification_explanation()

  built <- ggplot2::ggplot_build(plot_features(explanation))

  expect_shape(built$layout$layout, nrow = 3)
})

test_that("plot_features() can filter the cases", {
  explanation <- classification_explanation()

  p <- plot_features(explanation, cases = c("1", "51"))

  expect_setequal(unique(as.character(p$data$case)), c("1", "51"))
  expect_shape(ggplot2::ggplot_build(p)$layout$layout, nrow = 2)
})

test_that("plot_features() can set the number of columns", {
  explanation <- classification_explanation()

  built <- ggplot2::ggplot_build(plot_features(explanation, ncol = 1))

  expect_all_equal(built$layout$layout$COL, 1)
})

test_that("plot_features() plots the weights of a regression", {
  skip_if_not_installed("ranger")
  explanation <- regression_explanation()

  p <- plot_features(explanation)

  expect_s3_class(p, "ggplot")
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_identical(levels(p$data$type), c("Positive", "Negative"))
  expect_shape(built$data[[1]], nrow = nrow(explanation))
  expect_shape(built$layout$layout, nrow = 2)
})

test_that("plot_features() errors when there is nothing to plot", {
  explanation <- classification_explanation()

  expect_snapshot(plot_features(explanation, cases = "nope"), error = TRUE)
})

test_that("plot_explanations() plots a heatmap of a classification", {
  explanation <- classification_explanation()

  p <- plot_explanations(explanation)

  expect_s3_class(p, "ggplot")
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_s3_class(p$layers[[1]]$geom, "GeomTile")
  expect_s3_class(p$facet, "FacetWrap")
  expect_shape(built$data[[1]], nrow = nrow(explanation))
  expect_identical(p$scales$get_scales("fill")$name, "Feature\nweight")

  # The facets are the explained labels
  expect_shape(built$layout$layout, nrow = 3)
  expect_setequal(
    as.character(built$layout$layout$label),
    unique(explanation$label)
  )
})

test_that("plot_explanations() orders numeric cases numerically", {
  explanation <- classification_explanation()
  explanation$case <- rep(c("2", "10", "1"), each = 3)

  p <- plot_explanations(explanation)

  expect_identical(levels(p$data$case), c("1", "2", "10"))
})

test_that("plot_explanations() plots a heatmap of a regression", {
  skip_if_not_installed("ranger")
  explanation <- regression_explanation()

  p <- plot_explanations(explanation)

  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_s3_class(p$facet, "FacetNull")
  expect_shape(built$data[[1]], nrow = nrow(explanation))
})

test_that("plots can be rendered", {
  explanation <- classification_explanation()
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path))

  p_features <- plot_features(explanation)
  expect_no_error(ggplot2::ggsave(path, p_features, width = 4, height = 4))
  p_explanations <- plot_explanations(explanation)
  expect_no_error(ggplot2::ggsave(path, p_explanations, width = 4, height = 4))
})
