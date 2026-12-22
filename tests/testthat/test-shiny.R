test_that("interactive_text_explanations() checks its arguments", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinythemes")

  expect_snapshot(error = TRUE, {
    interactive_text_explanations(1)
    interactive_text_explanations(list(), title = 1)
    interactive_text_explanations(list(), minimum_lentgh = 0)
  })
})
