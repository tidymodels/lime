test_that("lime() recognises image files", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  model <- image_classifier()

  explainer <- lime(image_path(), model, image_brightness)

  expect_s3_class(
    explainer,
    c("image_explainer", "explainer", "list"),
    exact = TRUE
  )
  expect_identical(explainer$model, model)
  expect_identical(explainer$preprocess, image_brightness)
})

test_that("lime() defaults to no preprocessing of images", {
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier())

  expect_identical(explainer$preprocess("a"), "a")
})

test_that("lime.imagefile() checks its arguments", {
  skip_if_not_installed("ranger")

  expect_snapshot(error = TRUE, {
    lime(image_path(), model = NULL)
    lime(image_path(), model = image_classifier(), preprocess = "no")
  })
})

test_that("explain.imagefile() checks its arguments", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier(), image_brightness)

  expect_snapshot(error = TRUE, {
    explain(image_path(), list(), n_labels = 1, n_features = 3)
    explain(image_path(), explainer, n_features = 3)
    explain(image_path(), explainer, n_labels = 1, n_features = 0)
    explain(
      image_path(),
      explainer,
      n_labels = 1,
      n_features = 3,
      n_superpixels = 1.5
    )
  })
})

test_that("explain() explains image classifications", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier(), image_brightness)

  explanation <- explain_image(explainer, n_labels = 1)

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
  expect_shape(explanation, nrow = 3)
  expect_all_equal(explanation$model_type, "classification")
  expect_all_equal(explanation$case, "produce.png")
  expect_in(explanation$label, c("dark", "light"))
  expect_all_equal(explanation$label, explanation$label[1])
  expect_named(explanation$prediction[[1]], c("dark", "light"))

  # Features are superpixels, described by their location in the image
  expect_in(as.integer(explanation$feature), 1:20)
  expect_match(
    explanation$feature_desc,
    "^\\[\\d+-\\d+\\], \\[\\d+-\\d+\\]$"
  )
  expect_s3_class(explanation$feature_value, c("superpixel_list", "list"))
  expect_length(explanation$feature_value, 3)
  expect_type(explanation$feature_value[[1]], "integer")

  # The image is kept for plotting
  expect_s3_class(explanation$data, c("bitmap_list", "list"))
  expect_identical(dim(explanation$data[[1]]), c(4L, 323L, 311L))
})

test_that("explain() explains image regressions", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_regressor(), image_brightness)

  explanation <- explain_image(explainer)

  expect_shape(explanation, nrow = 3)
  expect_all_equal(explanation$model_type, "regression")
  expect_false(any(c("label", "label_prob") %in% names(explanation)))
  expect_type(explanation$prediction, "double")
})

test_that("explain() can explain several images", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier(), image_brightness)
  first <- file.path(tempdir(), "first.png")
  second <- file.path(tempdir(), "second.png")
  file.copy(image_path(), first)
  file.copy(image_path(), second)
  on.exit(unlink(c(first, second)))

  explanation <- explain_image(explainer, c(first, second), n_labels = 1)

  expect_shape(explanation, nrow = 2 * 3)
  expect_identical(unique(explanation$case), c("first.png", "second.png"))
})

test_that("explain() can explain chosen labels", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier(), image_brightness)

  explanation <- explain_image(explainer, labels = c("dark", "light"))

  expect_shape(explanation, nrow = 2 * 3)
  expect_identical(unique(explanation$label), c("dark", "light"))
})

test_that("explain() does not leave the permuted images behind", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier(), image_brightness)
  before <- list.files(tempdir())

  explain_image(explainer, n_labels = 1)

  expect_setequal(list.files(tempdir()), before)
})

test_that("explain() warns when labels are given for regression", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_regressor(), image_brightness)

  expect_snapshot(. <- explain_image(explainer, n_labels = 1))
})

test_that("image explanation columns have a format method", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  expect_identical(
    format(explanation$data),
    rep("4 channel 323x311 bitmap", nrow(explanation))
  )
  expect_match(format(explanation$feature_value), "^\\d+px superpixel$")
})

test_that(".load_image_example() restores the image", {
  skip_if_not_installed("magick")

  explanation <- .load_image_example()

  expect_s3_class(explanation, "data.frame")
  expect_s3_class(explanation$data, c("bitmap_list", "list"))
  expect_identical(dim(explanation$data[[1]]), c(4L, 323L, 311L))
})

test_that("is.image_file() only accepts existing image files", {
  expect_true(is.image_file(image_path()))
  expect_false(is.image_file(file.path(tempdir(), "missing.png")))
  expect_false(is.image_file("some text"))

  text_file <- tempfile(fileext = ".txt")
  file.create(text_file)
  on.exit(unlink(text_file))
  expect_false(is.image_file(text_file))
})
