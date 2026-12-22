test_that("interactive_text_explanations() checks its arguments", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinythemes")

  expect_snapshot(error = TRUE, {
    interactive_text_explanations(1)
    interactive_text_explanations(list(), title = 1)
    interactive_text_explanations(list(), minimum_lentgh = 0)
  })
})

test_that("interactive_text_explanations() creates a shiny app", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinythemes")
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("ranger")

  app <- interactive_text_explanations(text_explainer())

  expect_s3_class(app, "shiny.appobj")
})

test_that("the app explains the text that is written", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinythemes")
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("ranger")

  app <- interactive_text_explanations(text_explainer())

  shiny::testServer(app, {
    session$setInputs(
      text_to_explain = "the movie was very good",
      number_permutations = 200,
      feature_selection_strategy = "auto",
      number_features_to_explain = 2
    )

    expect_match(
      output$text_explanations_plot,
      "<span class='positive_\\d'>good<\\\\/span>"
    )
  })
})

test_that("the app refuses text that is too short", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinythemes")
  skip_if_not_installed("htmlwidgets")
  skip_if_not_installed("ranger")

  app <- interactive_text_explanations(
    text_explainer(),
    minimum_lentgh_error = "Too short"
  )

  shiny::testServer(app, {
    session$setInputs(
      text_to_explain = "good",
      number_permutations = 200,
      feature_selection_strategy = "auto",
      number_features_to_explain = 2
    )

    expect_snapshot(output$text_explanations_plot, error = TRUE)
  })
})

test_that("the text explanation output and render functions are created", {
  skip_if_not_installed("htmlwidgets")

  output <- text_explanations_output("plot", width = "50%", height = "100px")
  expect_s3_class(output, "shiny.tag.list")
  expect_match(as.character(output), 'id="plot"', fixed = TRUE)
  expect_match(as.character(output), "width:50%", fixed = TRUE)

  render <- render_text_explanations(plot_text_explanations(.load_text_example()))
  expect_s3_class(render, "shiny.render.function")
})
