#' Methods for extending limes model support
#'
#' In order to have `lime` support for your model of choice `lime` needs to be
#' able to get predictions from the model in a standardised way, and it needs to
#' be able to know whether it is a classification or regression model. For the
#' former it calls the `predict_model()` generic which the user is free to
#' supply methods for without overriding the standard `predict()` method. For
#' the latter the model must respond to the `model_type()` generic.
#'
#' @param x A model object
#'
#' @param newdata The new observations to predict
#'
#' @param type Either `'raw'` to indicate predicted values, or `'prob'` to
#' indicate class probabilities
#'
#' @param ... passed on to `predict` method
#'
#' @return A data.frame in the case of `predict_model()`. If `type = 'raw'` it
#' will contain one column named `'Response'` holding the predicted values. If
#' `type = 'prob'` it will contain a column for each of the possible classes
#' named after the class, each column holding the probability score for class
#' membership. For `model_type()` a character string. Either `'regression'` or
#' `'classification'` is currently supported.
#'
#' @section Supported Models:
#' Out of the box, `lime` supports the following model objects:
#'
#' - `train` from caret
#' - `WrappedModel` from mlr
#' - `xgb.Booster` from xgboost
#' - `H2OModel` from h2o
#' - `keras.engine.training.Model` from keras
#' - `lda` from MASS (used for low-dependency examples)
#'
#' If your model is not one of the above you'll need to implement support
#' yourself. If the model has a predict interface mimicking that of
#' `predict.train()` from `caret`, it will be enough to wrap your model in
#' [as_classifier()]/[as_regressor()] to gain support. Otherwise you'll need
#' need to implement a `predict_model()` method and potentially a `model_type()`
#' method (if the latter is omitted the model should be wrapped in
#' [as_classifier()]/[as_regressor()], everytime it is used in [lime()]).
#'
#' @name model_support
#' @rdname model_support
#'
#' @examples
#' # Example of adding support for lda models (already available in lime)
#' predict_model.lda <- function(x, newdata, type, ...) {
#'   res <- predict(x, newdata = newdata, ...)
#'   switch(
#'     type,
#'     raw = data.frame(Response = res$class, stringsAsFactors = FALSE),
#'     prob = as.data.frame(res$posterior, check.names = FALSE)
#'   )
#' }
#'
#' model_type.lda <- function(x, ...) 'classification'
#'
NULL

#' Indicate model type to lime
#'
#' `lime` requires knowledge about the type of model it is dealing with, more
#' specifically whether the model is a regressor or a classifier. If the model
#' class has a [model_type()] method defined lime can figure it out on its own
#' but if not, you can wrap your model in either of these functions to indicate
#' what type of model lime is dealing with. This can also be used to overwrite
#' the output from [model_type()] if the implementation uses some heuristic that
#' doesn't work for your particular model (e.g. keras models types are found by
#' checking if the activation in the last layer is linear or not - this is
#' rather crude). In addition `as_classifier` can be used to overwrite the
#' returned class labels - this is handy if the model does not store the labels
#' (again, keras springs to mind).
#'
#' @param x The model object
#' @param labels An optional character vector giving labels for each class
#'
#' @return A model augmented with information about the model type and
#' (potentially) the class labels.
#'
#' @export
as_classifier <- function(x, labels = NULL) {
  class(x) <- c('lime_classifier', class(x))
  attr(x, 'lime_labels') <- labels
  x
}
#' @rdname as_classifier
#' @export
as_regressor <- function(x) {
  class(x) <- c('lime_regressor', class(x))
  x
}
set_labels <- function(res, model) {
  labels <- attr(model, 'lime_labels')
  if (model_type(model) == 'classification' && !is.null(labels)) {
    if (length(labels) != ncol(res)) {
      cli::cli_warn(
        "Ignoring provided class labels as their length differs from the model output."
      )
    } else {
      names(res) <- labels
    }
  }
  res
}

#' @rdname model_support
#' @export
predict_model <- function(x, newdata, type, ...) {
  UseMethod('predict_model')
}
#' @export
predict_model.default <- function(x, newdata, type, ...) {
  p <- predict(x, newdata = newdata, type = type, ...)
  if (type == 'raw') {
    p <- data.frame(Response = p, stringsAsFactors = FALSE)
  }
  as.data.frame(p)
}
#' @export
predict_model.model_fit <- function(x, newdata, type, ...) {
  parsnip_type <- type
  if (type == 'raw') {
    parsnip_type <- if (x$spec$mode == 'classification') 'class' else 'numeric'
  }
  p <- predict(x, new_data = newdata, type = parsnip_type, ...)
  if (type == 'raw') {
    p <- data.frame(Response = p[[1]], stringsAsFactors = FALSE)
  } else if (type == 'prob') {
    names(p) <- sub('.pred_', '', names(p))
  }
  p
}
#' @export
predict_model.WrappedModel <- function(x, newdata, type, ...) {
  check_installed("mlr", reason = "to predict with `WrappedModel` models.")
  p <- predict(x, newdata = newdata, ...)
  switch(
    type,
    raw = data.frame(
      Response = mlr::getPredictionResponse(p),
      stringsAsFactors = FALSE
    ),
    prob = mlr::getPredictionProbabilities(p, p$task.desc$class.levels),
    cli::cli_abort("{.arg type} must be either {.val raw} or {.val prob}.")
  )
}
#' @export
predict_model.xgb.Booster <- function(x, newdata, type, ...) {
  check_installed("xgboost", reason = "to predict with xgboost models.")
  if (is.data.frame(newdata)) {
    newdata <- xgboost::xgb.DMatrix(as.matrix(newdata))
  }
  if (is.null(x$params)) {
    p <- data.frame(predict(x, newdata = newdata, ...))
  } else {
    p <- data.frame(predict(x, newdata = newdata, reshape = TRUE, ...))
  }
  if (type == 'raw') {
    names(p) <- 'Response'
  } else if (type == 'prob') {
    if (ncol(p) == 1) {
      # Binary classification
      names(p) <- '1'
      p[['0']] <- 1 - p[['1']]
    } else {
      names(p) <- as.character(seq_along(p))
    }
  }
  p
}
#' @export
predict_model.lda <- function(x, newdata, type, ...) {
  res <- predict(x, newdata = newdata, ...)
  switch(
    type,
    raw = data.frame(Response = res$class, stringsAsFactors = FALSE),
    prob = as.data.frame(res$posterior, check.names = FALSE)
  )
}
#' @export
predict_model.keras.engine.training.Model <- function(x, newdata, type, ...) {
  check_installed("keras", reason = "to work with keras models.")
  res <- predict(x, as.array(newdata))
  if (type == 'raw') {
    data.frame(Response = res[, 1])
  } else {
    if (ncol(res) == 1) {
      res <- cbind(1 - res, res)
    }
    colnames(res) <- as.character(seq_len(ncol(res)))
    as.data.frame(res, check.names = FALSE)
  }
}
#' @export
predict_model.H2OModel <- function(x, newdata, type, ...) {
  check_installed("h2o", reason = "to predict with h2o models.")
  pred <- h2o::h2o.predict(x, h2o::as.h2o(newdata))
  h2o_model_class <- class(x)[[1]]
  if (h2o_model_class %in% c("H2OBinomialModel", "H2OMultinomialModel")) {
    return(as.data.frame(pred[, -1]))
  } else if (h2o_model_class == "H2ORegressionModel") {
    ret <- as.data.frame(pred[, 1])
    names(ret) <- "Response"
    return(ret)
  } else {
    cli::cli_abort("This h2o model is not currently supported.")
  }
}
#' @export
predict_model.ranger <- function(x, newdata, type, ...) {
  check_installed("ranger", reason = "to predict with ranger models.")
  if (x$treetype == "Classification" && type == "prob") {
    votes <- predict(x, data = newdata, predict.all = TRUE, ...)$predictions
    # ranger encodes factor responses by level and numeric classes by value.
    classes <- x$forest$levels
    if (is.null(classes)) {
      labels <- factor(votes, levels = sort(x$forest$class.values))
    } else {
      labels <- factor(votes, levels = seq_along(classes), labels = classes)
    }
    res <- unclass(table(row(votes), labels)) / ncol(votes)
  } else {
    res <- predict(x, data = newdata, ...)$predictions
    if (x$treetype == "Probability estimation") {
      classes <- colnames(res) %||% x$forest$class.values
      if (type == "raw") {
        res <- classes[max.col(res, ties.method = "first")]
        if (!is.null(x$forest$levels)) {
          res <- factor(res, levels = x$forest$levels)
        }
      } else {
        colnames(res) <- classes
      }
    }
  }
  switch(
    type,
    raw = data.frame(Response = res),
    prob = as.data.frame(res)
  )
}

#' @rdname model_support
#' @export
model_type <- function(x, ...) {
  UseMethod('model_type')
}
#' @export
model_type.default <- function(x, ...) {
  cli::cli_abort(
    c(
      "The class of the model must have a {.fn model_type} method.",
      i = "See {.help lime::model_type} for an overview of models supported out of the box."
    )
  )
}
#' @export
model_type.lime_classifier <- function(x, ...) 'classification'
#' @export
model_type.lime_regressor <- function(x, ...) 'regression'
#' @export
model_type.train <- function(x, ...) {
  tolower(x$modelType)
}
#' @export
model_type.model_fit <- function(x, ...) {
  x$spec$mode
}
#' @export
model_type.WrappedModel <- function(x, ...) {
  switch(
    x$learner$type,
    classif = 'classification',
    regr = 'regression',
    surv = 'survival',
    cluster = 'clustering',
    multilabel = 'multilabel'
  )
}
#' @export
model_type.xgb.Booster <- function(x, ...) {
  obj <- x$params$objective %||% attr(x, "params")$objective
  if (is.null(obj)) {
    return('regression')
  }
  if (is.function(obj)) {
    cli::cli_abort("Unsupported model type.")
  }
  type <- strsplit(obj, ':')[[1]][1]
  switch(
    type,
    reg = 'regression',
    binary = 'classification',
    multi = 'classification',
    cli::cli_abort("Unsupported model type.")
  )
}
#' @export
model_type.lda <- function(x, ...) 'classification'
#' @export
model_type.keras.engine.training.Model <- function(x, ...) {
  check_installed("keras", reason = "to work with keras models.")
  num_layers <- length(x$layers)
  if (
    keras::get_config(keras::get_layer(x, index = num_layers))$activation ==
      'linear'
  ) {
    'regression'
  } else {
    'classification'
  }
}
#' @export
model_type.H2OModel <- function(x, ...) {
  h2o_model_class <- class(x)[[1]]
  if (h2o_model_class %in% c("H2OBinomialModel", "H2OMultinomialModel")) {
    return('classification')
  } else if (h2o_model_class == "H2ORegressionModel") {
    return('regression')
  } else {
    cli::cli_abort("This h2o model is not currently supported.")
  }
}
#' @export
model_type.ranger <- function(x, ...) {
  ranger_model_class <- x$treetype
  if (
    ranger_model_class == "Probability estimation" ||
      ranger_model_class == "Classification"
  ) {
    return('classification')
  } else if (ranger_model_class == "Regression") {
    return('regression')
  } else {
    cli::cli_abort(
      "ranger model class {.val {ranger_model_class}} is not currently supported."
    )
  }
}
