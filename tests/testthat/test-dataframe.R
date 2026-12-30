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
  expect_shape(explanations, nrow = 1)
})

mixed_data <- function(n = 200) {
  set.seed(1)
  data.frame(
    num = rnorm(n),
    int = sample(1:5, n, TRUE),
    chr = sample(c("a", "b", "c"), n, TRUE),
    fac = factor(sample(c("u", "v"), n, TRUE)),
    lgl = sample(c(TRUE, FALSE), n, TRUE),
    stringsAsFactors = FALSE
  )
}

# ranger cannot use character columns, so the explainer converts them
mixed_preprocess <- function(x) {
  x$chr <- factor(x$chr, c("a", "b", "c"))
  x
}

mixed_model <- function(data) {
  y <- data$num + (data$chr == "a") * 2 + data$int + data$lgl * 2
  ranger::ranger(
    y ~ .,
    data = cbind(mixed_preprocess(data), y = y),
    num.trees = 50
  )
}

test_that("lime.data.frame() detects the type of each feature", {
  data <- mixed_data()
  data$date <- as.Date("2020-01-01") + seq_len(nrow(data))
  data$time <- as.POSIXct("2020-01-01", tz = "UTC") + seq_len(nrow(data))
  data$constant <- 1
  data$constant_int <- 1L
  model <- as_regressor(structure(list(), class = "unused"))

  expect_snapshot(explainer <- lime(data, model))

  expect_identical(
    explainer$feature_type,
    c(
      num = "numeric",
      int = "integer",
      chr = "character",
      fac = "factor",
      lgl = "logical",
      date = "date_time",
      time = "date_time",
      constant = "constant",
      constant_int = "constant"
    )
  )
})

test_that("lime.data.frame() builds an explainer from the training data", {
  skip_if_not_installed("ranger")
  data <- mixed_data()
  model <- mixed_model(data)

  explainer <- lime(data, model, preprocess = mixed_preprocess, n_bins = 3)

  expect_s3_class(
    explainer,
    c("data_frame_explainer", "explainer", "list"),
    exact = TRUE
  )
  expect_identical(explainer$model, model)
  expect_identical(explainer$n_bins, 3)
  expect_named(explainer$feature_distribution, names(data))
  expect_named(explainer$bin_cuts, names(data))

  # Only numeric features get bins, and they are quantile based by default
  expect_length(explainer$bin_cuts$num, 4)
  expect_equal(
    explainer$bin_cuts$num,
    quantile(data$num, seq(0, 1, length.out = 4))
  )
  expect_null(explainer$bin_cuts$chr)

  # The distribution of binned features is the share of data in each bin
  expect_equal(sum(explainer$feature_distribution$num), 1)
  expect_length(explainer$feature_distribution$num, 3)
  expect_equal(
    explainer$feature_distribution$chr,
    table(data$chr) / nrow(data)
  )
  expect_equal(
    explainer$feature_distribution$lgl,
    table(data$lgl) / nrow(data)
  )
})

test_that("lime.data.frame() can bin by range instead of quantiles", {
  skip_if_not_installed("ranger")
  data <- mixed_data()
  model <- mixed_model(data)

  explainer <- lime(
    data,
    model,
    preprocess = mixed_preprocess,
    quantile_bins = FALSE,
    n_bins = 4
  )

  expect_equal(
    unname(explainer$bin_cuts$num),
    seq(min(data$num), max(data$num), length.out = 5)
  )
})

test_that("lime.data.frame() can describe continuous features without bins", {
  skip_if_not_installed("ranger")
  data <- mixed_data()
  model <- mixed_model(data)

  density <- lime(
    data,
    model,
    preprocess = mixed_preprocess,
    bin_continuous = FALSE
  )
  expect_s3_class(density$feature_distribution$num, "density")

  normal <- lime(
    data,
    model,
    preprocess = mixed_preprocess,
    bin_continuous = FALSE,
    use_density = FALSE
  )
  expect_equal(
    normal$feature_distribution$num,
    c(mean = mean(data$num), sd = sd(data$num))
  )
})

test_that("lime.data.frame() ignores missing values in numeric features", {
  skip_if_not_installed("ranger")
  data <- mixed_data()
  model <- mixed_model(data)
  data$num[c(3, 9)] <- NA

  explainer <- lime(data, model, preprocess = mixed_preprocess)

  expect_identical(explainer$feature_type[["num"]], "numeric")
  expect_identical(anyNA(explainer$bin_cuts$num), FALSE)

  explanation <- explain(
    data[1:2, ],
    explainer,
    n_features = 3,
    n_permutations = 300
  )
  expect_shape(explanation, nrow = 6)
})

test_that("model_type() and output_type() follow the model of an explainer", {
  skip_if_not_installed("ranger")
  data <- mixed_data()

  regression <- lime(data, mixed_model(data), preprocess = mixed_preprocess)
  expect_identical(model_type(regression), "regression")
  expect_identical(output_type(regression), "raw")

  classification <- lime(iris[, 1:4], MASS::lda(iris[, 1:4], iris$Species))
  expect_identical(model_type(classification), "classification")
  expect_identical(output_type(classification), "prob")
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

iris_explainer <- function(...) {
  model <- MASS::lda(iris[, 1:4], iris$Species)
  lime(iris[, 1:4], model, ...)
}

explain_iris <- function(explainer, rows = c(1, 51), ...) {
  explain(
    iris[rows, 1:4],
    explainer,
    n_features = 2,
    n_permutations = 200,
    ...
  )
}

test_that("explain() returns a tibble with one row per case, label and feature", {
  explainer <- iris_explainer()
  explanation <- explain_iris(explainer, n_labels = 1)

  expect_s3_class(explanation, "tbl_df")
  expect_named(
    explanation,
    c(
      "model_type",
      "case",
      "label",
      "label_prob",
      "model_r2",
      "model_intercept",
      "model_prediction",
      "feature",
      "feature_value",
      "feature_weight",
      "feature_desc",
      "data",
      "prediction"
    )
  )
  expect_shape(explanation, nrow = 2 * 1 * 2)

  expect_all_equal(explanation$model_type, "classification")
  expect_identical(explanation$case, c("1", "1", "51", "51"))
  expect_identical(
    explanation$label,
    c("setosa", "setosa", "versicolor", "versicolor")
  )
  expect_in(explanation$feature, names(iris))
  expect_type(explanation$label_prob, "double")
  expect_type(explanation$model_r2, "double")
  expect_type(explanation$feature_weight, "double")
  expect_type(explanation$feature_desc, "character")
  expect_type(explanation$data, "list")
  expect_type(explanation$prediction, "list")
  expect_named(explanation$data[[1]], names(iris[, 1:4]))
  expect_named(explanation$prediction[[1]], levels(iris$Species))
})

test_that("explain() uses the row names of the data as cases", {
  explainer <- iris_explainer()
  data <- iris[c(1, 51), 1:4]
  rownames(data) <- c("first", "second")

  explanation <- explain(
    data,
    explainer,
    n_labels = 1,
    n_features = 2,
    n_permutations = 200
  )
  expect_identical(unique(explanation$case), c("first", "second"))
})

test_that("explain() can explain several labels", {
  explainer <- iris_explainer()

  top <- explain_iris(explainer, rows = 1, n_labels = 2)
  expect_shape(top, nrow = 2 * 2)
  expect_identical(unique(top$label), c("setosa", "versicolor"))

  chosen <- explain_iris(explainer, rows = 1, labels = c("virginica", "setosa"))
  expect_identical(unique(chosen$label), c("virginica", "setosa"))
  expect_shape(chosen, nrow = 2 * 2)
})

test_that("explain() respects n_features", {
  explainer <- iris_explainer()

  explanation <- explain(
    iris[1, 1:4],
    explainer,
    n_labels = 1,
    n_features = 3,
    n_permutations = 200
  )
  expect_shape(explanation, nrow = 3)
  expect_length(unique(explanation$feature), 3)

  # Asking for more features than there are returns all of them
  all <- explain(
    iris[1, 1:4],
    explainer,
    n_labels = 1,
    n_features = 10,
    n_permutations = 200
  )
  expect_setequal(all$feature, names(iris[, 1:4]))
})

test_that("explain() describes the binned features", {
  explainer <- iris_explainer()
  explanation <- explain_iris(explainer, rows = 1, n_labels = 1)

  expect_match(explanation$feature_desc, "<|>")
  expect_equal(
    explanation$feature_value,
    unlist(iris[1, explanation$feature], use.names = FALSE)
  )
})

test_that("explain() explains regression models", {
  skip_if_not_installed("ranger")
  data <- iris[, 2:4]
  model <- ranger::ranger(
    iris$Sepal.Length ~ .,
    data = data,
    num.trees = 20
  )
  explainer <- lime(data, model)

  explanation <- explain(
    data[1:2, ],
    explainer,
    n_features = 2,
    n_permutations = 200
  )

  expect_shape(explanation, nrow = 2 * 2)
  expect_all_equal(explanation$model_type, "regression")
  expect_false(any(c("label", "label_prob") %in% names(explanation)))
  expect_type(explanation$prediction, "double")
  expect_length(explanation$prediction, 4)
})

test_that("Gower distances ignore features held fixed during permutation", {
  permutations <- data.frame(
    day = as.Date("2020-01-01"),
    x = c(1, 2, 5),
    time = as.POSIXct("2020-01-01", tz = "UTC"),
    fixed = 7L
  )
  types <- c(
    day = "date_time",
    x = "numeric",
    time = "date_time",
    fixed = "constant"
  )

  expect_no_warning(d <- gower_distances(permutations, types))
  expect_equal(d, c(0, 0.25, 1))

  subset <- permutations[c("x", "day")]
  expect_no_warning(reordered <- gower_distances(subset, types))
  expect_equal(reordered, d)
})

test_that("Gower still warns about unexpected zero ranges", {
  permutations <- data.frame(x = 1:3, y = 2)
  expect_warning(
    gower_distances(permutations, c(x = "integer", y = "numeric")),
    "zero or non-finite range"
  )
})

test_that("explain() supports other distance functions", {
  explainer <- iris_explainer()

  explanation <- explain_iris(
    explainer,
    rows = 1,
    n_labels = 1,
    dist_fun = "euclidean",
    kernel_width = 3
  )
  expect_shape(explanation, nrow = 2)

  explanation <- explain_iris(
    explainer,
    rows = 1,
    n_labels = 1,
    gower_pow = 2
  )
  expect_shape(explanation, nrow = 2)
})

test_that("explain() supports the feature selection methods", {
  explainer <- iris_explainer()

  for (method in c(
    "auto",
    "forward_selection",
    "highest_weights",
    "lasso_path"
  )) {
    explanation <- explain_iris(
      explainer,
      rows = 1,
      n_labels = 1,
      feature_select = method
    )
    expect_shape(explanation, nrow = 2)
  }

  all <- explain_iris(
    explainer,
    rows = 1,
    n_labels = 1,
    feature_select = "none"
  )
  expect_shape(all, nrow = 4)
})

test_that("explain() works without binning continuous features", {
  for (use_density in c(TRUE, FALSE)) {
    explainer <- iris_explainer(
      bin_continuous = FALSE,
      use_density = use_density
    )
    explanation <- explain_iris(explainer, rows = 1, n_labels = 1)

    expect_shape(explanation, nrow = 2)
    expect_identical(explanation$feature_desc, explanation$feature)
  }
})

test_that("explain() handles all kinds of feature types", {
  skip_if_not_installed("ranger")
  data <- mixed_data()
  explainer <- lime(data, mixed_model(data), preprocess = mixed_preprocess)

  explanation <- explain(
    data[1:2, ],
    explainer,
    n_features = 5,
    n_permutations = 500
  )

  expect_shape(explanation, nrow = 2 * 5)
  expect_setequal(explanation$feature, names(data))

  desc <- setNames(explanation$feature_desc[1:5], explanation$feature[1:5])
  expect_match(desc[["chr"]], paste0("^chr = ", data$chr[1], "$"))
  expect_match(desc[["fac"]], paste0("^fac = ", data$fac[1], "$"))
  expect_match(desc[["lgl"]], paste0("^lgl is ", tolower(data$lgl[1]), "$"))
  expect_match(desc[["num"]], "num")
  expect_match(desc[["int"]], "int")
})

test_that("explain() passes the preprocess function the permuted data", {
  skip_if_not_installed("ranger")
  data <- mixed_data()
  seen <- NULL
  preprocess <- function(x) {
    seen <<- x
    mixed_preprocess(x)
  }
  explainer <- lime(data, mixed_model(data), preprocess = preprocess)

  explain(data[1, ], explainer, n_features = 2, n_permutations = 50)

  expect_shape(seen, dim = c(50, 5))
  expect_identical(names(seen), names(data))
  # The first permutation is the case itself
  expect_equal(seen[1, ], data[1, ], ignore_attr = TRUE)
})

test_that("explain() passes arguments on to predict_model()", {
  skip_if_not_installed("ranger")
  data <- iris[, 2:4]
  model <- ranger::ranger(iris$Sepal.Length ~ ., data = data, num.trees = 20)
  explainer <- lime(data, model)

  expect_no_error(
    explain(
      data[1, ],
      explainer,
      n_features = 2,
      n_permutations = 100,
      num.threads = 1
    )
  )
})

test_that("explain() keeps ordered factors ordered", {
  skip("Ordered factors are treated as plain factors (#179).")
  skip_if_not_installed("ranger")

  data <- mixed_data()
  data$ord <- factor(
    sample(c("lo", "hi"), nrow(data), TRUE),
    levels = c("lo", "hi"),
    ordered = TRUE
  )
  seen <- NULL
  preprocess <- function(x) {
    seen <<- x
    mixed_preprocess(x)
  }
  model <- mixed_model(data[, names(data) != "ord"])
  explainer <- lime(data, model, preprocess = preprocess)

  explain(data[1, ], explainer, n_features = 2, n_permutations = 50)

  expect_s3_class(seen$ord, c("ordered", "factor"))
})

test_that("explain() warns when labels are given for regression", {
  skip_if_not_installed("ranger")
  model <- ranger::ranger(Sepal.Length ~ ., data = iris[, 1:4])
  explainer <- lime(iris[, 2:4], model)

  expect_snapshot(
    . <- explain(iris[1, 2:4], explainer, n_labels = 1, n_features = 2)
  )
})
