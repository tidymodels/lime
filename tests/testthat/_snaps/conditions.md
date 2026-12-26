# lime.data.frame() warns about problematic columns

    Code
      . <- lime(constant, model)
    Condition
      Warning:
      Data contains numeric columns with zero variance.

---

    Code
      . <- lime(low_variance, model)
    Condition
      Warning:
      Rare does not contain enough variance to use quantile binning. Using standard binning instead.

# lime.data.frame() errors on unknown feature types

    Code
      lime(odd, model)
    Condition
      Error:
      ! Unknown feature type: <complex>.

# explain() warns when labels are given for regression

    Code
      . <- explain(iris[1, 2:4], explainer, n_labels = 1, n_features = 2)
    Condition
      Warning:
      `labels` and `n_labels` are ignored when explaining regression models.

# explain.data.frame() errors when predictions contain NA

    Code
      explain(data[3, ], explainer, n_features = 2, n_permutations = 20)
    Condition
      Error in `explain()`:
      ! Predictions contain some `NA`s.
      i This can happen when `x` has missing values that the model does not handle.

# model_type() errors for unsupported models

    Code
      model_type(structure(list(), class = "unknown_model"))
    Condition
      Error in `model_type()`:
      ! The class of the model must have a `model_type()` method.
      i See `?lime::model_type()` for an overview of models supported out of the box.

# set_labels() warns when labels do not match the output

    Code
      . <- set_labels(data.frame(x = 1, y = 2, z = 3), model)
    Condition
      Warning:
      Ignoring provided class labels as their length differs from the model output.

# plot_features() errors when there is nothing to plot

    Code
      plot_features(explanation, cases = "nope")
    Condition
      Error in `plot_features()`:
      ! No explanations to plot.

# feature selection errors are informative

    Code
      select_features("nope", x, rnorm(10), rep(1, 10), 2)
    Condition
      Error:
      ! `feature_select` must be one of "auto", "none", "forward_selection", "highest_weights", "lasso_path", or "tree", not "nope".
      i Did you mean "none"?

