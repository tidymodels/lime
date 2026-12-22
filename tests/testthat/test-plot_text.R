test_that("plot_text_explanations() checks its arguments", {
  skip_if_not_installed("htmlwidgets")

  expect_snapshot(error = TRUE, {
    plot_text_explanations(1)
    plot_text_explanations(data.frame(a = 1))
  })
})
