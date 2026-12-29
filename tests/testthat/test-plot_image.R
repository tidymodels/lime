test_that("plot_superpixels() draws the image with the superpixel borders", {
  skip_if_not_installed("magick")

  p <- plot_superpixels(image_path(), n_superpixels = 20)

  expect_s3_class(p, "ggplot")
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_s3_class(p$layers[[1]]$geom, "GeomRaster")
  expect_equal(p$coordinates$ratio, 1)

  # One tile for every pixel of the 323x311 image
  expect_shape(p$data, nrow = 323 * 311)
  expect_setequal(range(p$data$x), c(1, 323))
  expect_setequal(range(p$data$y), c(1, 311))
})

test_that("plot_superpixels() uses the colour for the borders", {
  skip_if_not_installed("magick")

  black <- plot_superpixels(image_path(), n_superpixels = 20)
  white <- plot_superpixels(image_path(), n_superpixels = 20, colour = "white")

  # Border pixels are the ones that differ from the image itself
  image <- magick::image_read(image_path())
  raster <- as.raster(image)
  original <- as.vector(raster)
  expect_true(any(black$data$colour != original))
  expect_in("#ffffffff", white$data$colour)
  expect_false(identical(black$data$colour, white$data$colour))
})

test_that("plot_superpixels() uses more superpixels when asked to", {
  skip_if_not_installed("magick")

  few <- plot_superpixels(image_path(), n_superpixels = 10)
  many <- plot_superpixels(image_path(), n_superpixels = 100)

  borders <- function(p) {
    sum(p$data$colour != as.vector(as.raster(magick::image_read(image_path()))))
  }
  expect_gt(borders(many), borders(few))
})

test_that("plot_image_explanation() plots the supporting superpixels", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  p <- plot_image_explanation(explanation)

  expect_s3_class(p, "ggplot")
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_s3_class(p$layers[[1]]$geom, "GeomRaster")
  expect_s3_class(p$facet, "FacetWrap")

  # One panel for every label
  labels <- unique(explanation$label)
  expect_shape(built$layout$layout, nrow = length(labels))
  expect_setequal(as.character(p$data$label), labels)
  expect_shape(p$data, nrow = length(labels) * 323 * 311)
})

test_that("plot_image_explanation() orders the labels by probability", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  p <- plot_image_explanation(explanation)

  top <- explanation$label[which.max(explanation$label_prob)]
  expect_identical(levels(p$data$label)[1], top)
})

test_that("plot_image_explanation() can block out the other areas", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  outline <- plot_image_explanation(explanation)
  block <- plot_image_explanation(explanation, display = "block")

  expect_no_warning(ggplot2::ggplot_build(block))
  expect_false(identical(outline$data$colour, block$data$colour))
  expect_in("#bebebeff", block$data$colour)
})

test_that("plot_image_explanation() can use another block colour", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  p <- plot_image_explanation(explanation, display = "block", block_col = "red")

  expect_in("#ff0000ff", p$data$colour)
})

test_that("plot_image_explanation() can show the contradicting areas", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  p <- plot_image_explanation(explanation, show_negative = TRUE)

  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_s3_class(p$facet, "FacetGrid")
  expect_identical(levels(p$data$type), c("Supports", "Contradicts"))
  expect_setequal(as.character(p$data$type), c("Supports", "Contradicts"))
})

test_that("plot_image_explanation() can show areas without a contradiction", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()
  explanation$feature_weight <- abs(explanation$feature_weight)

  outline <- plot_image_explanation(explanation, show_negative = TRUE)
  block <- plot_image_explanation(
    explanation,
    show_negative = TRUE,
    display = "block"
  )

  expect_no_warning(ggplot2::ggplot_build(outline))
  expect_no_warning(ggplot2::ggplot_build(block))
})

test_that("plot_image_explanation() only plots the first case", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()
  other <- explanation
  other$case <- "other.png"
  both <- rbind(explanation, other)

  p <- plot_image_explanation(both)

  expect_shape(p$data, nrow = length(unique(explanation$label)) * 323 * 311)
})

test_that("plot_image_explanation() checks the display", {
  skip_if_not_installed("magick")
  explanation <- .load_image_example()

  expect_snapshot(
    plot_image_explanation(explanation, display = "nope"),
    error = TRUE
  )
})

test_that("plot_image_explanation() works on a new explanation", {
  skip_if_not_installed("magick")
  skip_if_not_installed("ranger")
  explainer <- lime(image_path(), image_classifier(), image_brightness)
  explanation <- explain_image(explainer, n_labels = 1)

  p <- plot_image_explanation(explanation, threshold = 0)

  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_shape(p$data, nrow = 323 * 311)
  expect_identical(levels(p$data$label), explanation$label[1])
})
