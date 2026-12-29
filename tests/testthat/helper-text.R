# A small text model that does not need text2vec or xgboost: sentences are
# described by which words from a fixed vocabulary they contain, and the
# class is decided by the presence of the word "good"
text_vocabulary <- c("good", "bad", "the", "movie", "was", "very", "not")

text_features <- function(text) {
  features <- lapply(text_vocabulary, \(word) {
    as.integer(stringi::stri_detect_regex(text, paste0("\\b", word, "\\b")))
  })
  names(features) <- text_vocabulary
  as.data.frame(features)
}

text_classifier <- function() {
  set.seed(1)
  train <- vapply(
    1:300,
    \(i) paste(sample(text_vocabulary, 4), collapse = " "),
    character(1)
  )
  data <- text_features(train)
  data$class <- factor(ifelse(data$good == 1, "pos", "neg"))
  ranger::ranger(
    class ~ .,
    data = data,
    probability = TRUE,
    num.trees = 50
  )
}

text_explainer <- function(...) {
  lime("the movie was very good", text_classifier(), text_features, ...)
}
