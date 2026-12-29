# xgboost models with unsupported objectives are rejected

    Code
      model_type(model)
    Condition
      Error in `model_type()`:
      ! Unsupported model type.

# mlr classification models are supported

    Code
      predict_model(model, x_iris[1:3, ], type = "other")
    Condition
      Error in `predict_model()`:
      ! `type` must be either "raw" or "prob".

# set_labels() warns when labels do not match the output

    Code
      . <- set_labels(data.frame(x = 1, y = 2, z = 3), model)
    Condition
      Warning:
      Ignoring provided class labels as their length differs from the model output.

# model_type() errors for unsupported models

    Code
      model_type(structure(list(), class = "unknown_model"))
    Condition
      Error in `model_type()`:
      ! The class of the model must have a `model_type()` method.
      i See `?lime::model_type()` for an overview of models supported out of the box.

