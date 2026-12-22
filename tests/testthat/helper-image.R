image_path <- function() {
  system.file("extdata", "produce.png", package = "lime")
}

# A stand-in for an image model: the "features" of an image are its mean
# brightness, which changes when superpixels are blocked out
image_brightness <- function(paths) {
  brightness <- vapply(
    paths,
    \(path) {
      mean(as.integer(magick::image_data(
        magick::image_read(path),
        channels = "rgb"
      )))
    },
    numeric(1),
    USE.NAMES = FALSE
  )
  data.frame(brightness = brightness / 255)
}

image_classifier <- function() {
  set.seed(1)
  train <- data.frame(brightness = runif(300))
  train$class <- factor(ifelse(runif(300) < train$brightness, "light", "dark"))
  ranger::ranger(
    class ~ brightness,
    data = train,
    probability = TRUE,
    num.trees = 100,
    min.node.size = 30
  )
}

image_regressor <- function() {
  set.seed(1)
  train <- data.frame(brightness = runif(300))
  train$y <- train$brightness * 2
  ranger::ranger(y ~ brightness, data = train, num.trees = 50)
}

explain_image <- function(explainer, x = image_path(), ...) {
  set.seed(2)
  explain(
    x,
    explainer,
    n_features = 3,
    n_superpixels = 20,
    n_permutations = 30,
    ...
  )
}
