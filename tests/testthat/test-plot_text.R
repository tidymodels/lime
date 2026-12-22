test_that("plot_text_explanations() checks its arguments", {
  skip_if_not_installed("htmlwidgets")

  expect_snapshot(error = TRUE, {
    plot_text_explanations(1)
    plot_text_explanations(data.frame(a = 1))
  })
})

test_that("plot_text_explanations() creates a widget", {
  skip_if_not_installed("htmlwidgets")
  explanation <- .load_text_example()

  widget <- plot_text_explanations(explanation)

  expect_s3_class(widget, c("plot_text_explanations", "htmlwidget"))
  expect_type(widget$x$html, "character")
  expect_length(widget$x$html, 1)
})

test_that("plot_text_explanations() highlights the explained words", {
  skip_if_not_installed("htmlwidgets")
  explanation <- .load_text_example()

  html <- plot_text_explanations(explanation)$x$html

  # Every case is a paragraph, and every explained word is highlighted
  expect_identical(lengths(regmatches(html, gregexpr("<p>", html))), 5L)
  expect_match(html, "<span class='positive_5'>we</span> validate them")
  expect_match(html, "<span class='negative_1'>in</span> section")
})

test_that("plot_text_explanations() describes the prediction", {
  skip_if_not_installed("htmlwidgets")
  explanation <- .load_text_example()

  html <- plot_text_explanations(explanation)$x$html

  expect_match(html, "Label predicted: 1 \\(64.18%\\)")
  expect_match(html, "Explainer fit: 0.99")
})

test_that("plot_text_explanations() scales the colours by the weights", {
  skip_if_not_installed("htmlwidgets")
  explanation <- data.frame(
    case = 1,
    label = "pos",
    label_prob = 0.9,
    model_r2 = 0.5,
    feature = c("great", "fine", "bad"),
    feature_weight = c(0.7, 0.2, -0.1),
    data = "great fine bad",
    stringsAsFactors = FALSE
  )

  html <- plot_text_explanations(explanation)$x$html

  expect_match(html, "<span class='positive_4'>great</span>")
  expect_match(html, "<span class='positive_2'>fine</span>")
  expect_match(html, "<span class='negative_1'>bad</span>")
})

test_that("plot_text_explanations() passes arguments on to the sizing policy", {
  skip_if_not_installed("htmlwidgets")
  explanation <- .load_text_example()

  widget <- plot_text_explanations(explanation, defaultWidth = 300)

  expect_identical(widget$sizingPolicy$defaultWidth, 300)
})

test_that("plot_text_explanations() works for a new explanation", {
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("ranger")
  set.seed(1)
  explanation <- explain(
    "the movie was very good",
    text_explainer(),
    n_labels = 1,
    n_features = 2,
    n_permutations = 200
  )

  html <- plot_text_explanations(explanation)$x$html

  expect_match(html, "<span class='positive_\\d'>good</span>")
  expect_match(html, "Label predicted: pos")
})

test_that("get_color_code() maps the weight levels to classes", {
  expect_identical(get_color_code(1), "positive_1")
  expect_identical(get_color_code(5), "positive_5")
  expect_identical(get_color_code(-1), "negative_1")
  expect_identical(get_color_code(-5), "negative_5")

  # A weight of exactly 100% is one level above the others
  expect_identical(get_color_code(6), "positive_5")
  expect_identical(get_color_code(-6), "negative_5")
})

test_that("get_html_span() only highlights whole words", {
  case <- data.frame(feature = "in", color = "positive_1")

  expect_identical(
    get_html_span("in the interior, in fact", case),
    "<span class='positive_1'>in</span> the interior, <span class='positive_1'>in</span> fact"
  )
})

test_that("get_html_span() highlights every feature", {
  case <- data.frame(
    feature = c("cat", "dog"),
    color = c("positive_2", "negative_3")
  )

  expect_identical(
    get_html_span("a cat and a dog", case),
    "a <span class='positive_2'>cat</span> and a <span class='negative_3'>dog</span>"
  )
})
