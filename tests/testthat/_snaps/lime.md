# feature selection errors are informative

    Code
      select_features("nope", x, rnorm(10), rep(1, 10), 2)
    Condition
      Error:
      ! `feature_select` must be one of "auto", "none", "forward_selection", "highest_weights", "lasso_path", or "tree", not "nope".
      i Did you mean "none"?

