test_that("lime.character() checks its arguments", {
  expect_snapshot(error = TRUE, {
    lime("text", model = NULL)
    lime("text", model = 1, preprocess = 1)
    lime("text", model = 1, tokenization = "a")
    lime("text", model = 1, keep_word_position = NA)
  })
})

test_that("lime.character() builds an explainer", {
  skip_if_not_installed("ranger")
  model <- text_classifier()

  explainer <- lime("some text", model, text_features)

  expect_s3_class(
    explainer,
    c("text_explainer", "explainer", "list"),
    exact = TRUE
  )
  expect_identical(explainer$model, model)
  expect_identical(explainer$preprocess, text_features)
  expect_identical(explainer$tokenization, default_tokenize)
  expect_false(explainer$keep_word_position)
  expect_identical(model_type(explainer), "classification")
})

test_that("lime.character() defaults to no preprocessing", {
  skip_if_not_installed("ranger")
  explainer <- lime("some text", text_classifier())

  expect_identical(explainer$preprocess("a"), "a")
})

test_that("explain.character() returns one row per case, label and word", {
  skip_if_not_installed("ranger")
  skip_if_not_installed("Matrix")
  explainer <- text_explainer()
  x <- c("the movie was very good", "the movie was not good")

  set.seed(1)
  explanation <- explain(
    x,
    explainer,
    n_labels = 1,
    n_features = 2,
    n_permutations = 200
  )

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
  expect_shape(explanation, nrow = 2 * 2)
  expect_all_equal(explanation$model_type, "classification")
  expect_identical(explanation$case, c(1L, 1L, 2L, 2L))
  expect_identical(explanation$data, rep(x, each = 2))
  expect_all_equal(explanation$label, "pos")
  expect_identical(explanation$feature_value, explanation$feature)
  expect_identical(explanation$feature_desc, explanation$feature)
  expect_in(explanation$feature, default_tokenize(x))
  expect_named(explanation$prediction[[1]], c("neg", "pos"))
})

test_that("explain.character() finds the words that drive the prediction", {
  skip_if_not_installed("ranger")
  explainer <- text_explainer()

  set.seed(1)
  explanation <- explain(
    "the movie was very good",
    explainer,
    n_labels = 1,
    n_features = 1,
    n_permutations = 300
  )

  expect_identical(explanation$feature, "good")
  expect_gt(explanation$feature_weight, 0)
})

test_that("explain.character() can explain chosen labels", {
  skip_if_not_installed("ranger")
  explainer <- text_explainer()

  set.seed(1)
  explanation <- explain(
    "the movie was very good",
    explainer,
    labels = c("pos", "neg"),
    n_features = 2,
    n_permutations = 200
  )

  expect_identical(unique(explanation$label), c("pos", "neg"))
  expect_shape(explanation, nrow = 2 * 2)
})

test_that("explain.character() can pool the cases into one explanation", {
  skip_if_not_installed("ranger")
  explainer <- text_explainer()
  x <- c("the movie was very good", "the movie was not good")

  set.seed(1)
  explanation <- explain(
    x,
    explainer,
    n_labels = 1,
    n_features = 2,
    n_permutations = 200,
    single_explanation = TRUE
  )

  expect_shape(explanation, nrow = 2)
  expect_all_equal(explanation$case, 1L)
})

test_that("explain.character() can keep the position of words", {
  skip_if_not_installed("ranger")
  explainer <- text_explainer(keep_word_position = TRUE)

  set.seed(1)
  explanation <- explain(
    "the movie was very good very",
    explainer,
    n_labels = 1,
    n_features = 3,
    n_permutations = 200
  )

  # Repeated words are told apart by their position
  expect_shape(explanation, nrow = 3)
  expect_match(explanation$feature, "_\\d+$")
})

test_that("explain.character() works for regression models", {
  skip_if_not_installed("ranger")
  set.seed(1)
  data <- text_features(vapply(
    1:200,
    \(i) paste(sample(text_vocabulary, 4), collapse = " "),
    character(1)
  ))
  data$y <- data$good * 2
  model <- ranger::ranger(y ~ ., data = data, num.trees = 50)
  explainer <- lime("the movie was very good", model, text_features)

  explanation <- explain(
    "the movie was very good",
    explainer,
    n_features = 2,
    n_permutations = 200
  )

  expect_shape(explanation, nrow = 2)
  expect_all_equal(explanation$model_type, "regression")
  expect_false(any(c("label", "label_prob") %in% names(explanation)))
  expect_type(explanation$prediction, "double")
})

test_that("explain.character() checks its arguments", {
  skip_if_not_installed("ranger")
  explainer <- text_explainer()

  expect_snapshot(error = TRUE, {
    explain("a text", list(), n_labels = 1, n_features = 2)
    explain("a text", explainer, n_features = 2)
    explain("a text", explainer, n_labels = 1, n_features = 0)
    explain(
      "a text",
      explainer,
      n_labels = 1,
      n_features = 2,
      n_permutations = 0
    )
  })
})

test_that("explain.character() errors when the predictions are not usable", {
  skip_if_not_installed("ranger")
  model <- as_classifier(structure(list(), class = "bad_model"))
  local_mocked_bindings(
    predict_model = \(x, newdata, type, ...) {
      data.frame(a = rep(NA_real_, length(newdata)), b = 1)
    }
  )
  explainer <- lime("a text", model, \(x) x)

  expect_snapshot(
    explain(
      "a text here",
      explainer,
      n_labels = 1,
      n_features = 1,
      n_permutations = 20
    ),
    error = TRUE
  )
})

test_that(".load_text_example() loads an explanation", {
  explanation <- .load_text_example()

  expect_s3_class(explanation, "data.frame")
  expect_true(all(
    c("case", "label", "label_prob", "feature", "feature_weight", "data") %in%
      names(explanation)
  ))
})

skip_if_not_installed("xgboost")
skip_if_not_installed("text2vec")

library(xgboost)
library(text2vec)

data(train_sentences)


# Tokenize data
get_matrix <- function(text) {
  it <- itoken(text, progressbar = FALSE)
  create_dtm(it, vectorizer = hash_vectorizer())
}

dtm_train <- get_matrix(train_sentences$text)

# Create boosting model
xgb_model <- xgb.train(
  list(
    max_depth = 7,
    eta = 0.1,
    objective = "binary:logistic",
    eval_metric = "error",
    nthread = 1
  ),
  xgb.DMatrix(dtm_train, label = train_sentences$class.text == "OWNX"),
  nrounds = 50
)

test_that("single sentence explanation", {
  to_explain <- "Since our motivation is an application in bioinformatics, our notation and terminology will be drawn from that area"
  expect_gt(predict(xgb_model, get_matrix(to_explain)), 0.5)
  explainer <- lime(x = to_explain, model = xgb_model, preprocess = get_matrix)
  explanation <- explain(to_explain, explainer, n_labels = 1, n_features = 2)
  expect_length(explanation, 13)
  expect_equal(nrow(explanation), 2)
  expect_type(explanation, "list")
  expect_true("our" %in% explanation$feature)
  expect_gt(sum(explanation[explanation$feature == "our", "feature_weight"]), 0)
})

test_that("multiple sentences, multiple explanations", {
  sentences <- head(
    test_sentences[test_sentences$class.text == "OWNX", "text"],
    5
  )
  explainer <- lime(sentences, xgb_model, get_matrix)
  explanation <- explain(sentences, explainer, n_labels = 1, n_features = 2)
  expect_gte(sum(tolower(explanation$feature) == "we"), 3)
  expect_true("our" %in% explanation$feature)
  expect_equal(nrow(explanation), 5 * 2)
  expect_true(all(
    explanation[explanation$feature == "our", "feature_weight"] > 0
  ))
  expect_gt(sum(explanation[explanation$feature == "we", "feature_weight"]), 0)
})

test_that("multiple sentences, single explanation", {
  sentences <- head(
    test_sentences[test_sentences$class.text == "OWNX", "text"],
    5
  )
  explainer <- lime(sentences, xgb_model, get_matrix)
  explanation <- explain(
    sentences,
    explainer,
    n_labels = 1,
    n_features = 5,
    single_explanation = TRUE
  )
  expect_true(all(
    explanation[explanation$feature == "Section", "feature_weight"] > 0
  ))
  expect_gt(sum(explanation[explanation$feature == "we", "feature_weight"]), 0)
})
