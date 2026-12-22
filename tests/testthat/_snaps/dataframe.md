# lime.data.frame() detects the type of each feature

    Code
      explainer <- lime(data, model)
    Condition
      Warning:
      Data contains numeric columns with zero variance.

# lime.data.frame() checks its arguments

    Code
      lime(iris_train, model, preprocess = "no")
    Condition
      Error in `lime()`:
      ! `preprocess` must be a function, not the string "no".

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

# explain.data.frame() checks its arguments

    Code
      explain(iris_train[1, ], list(), n_labels = 1, n_features = 2)
    Condition
      Error in `explain()`:
      ! `explainer` must be a data frame explainer, not an empty list.
    Code
      explain(iris_train[1, ], explainer, n_features = 2)
    Condition
      Error in `explain()`:
      ! You need to choose between `labels` and `n_labels`.
    Code
      explain(iris_train[1, ], explainer, n_labels = 1, n_features = 2, labels = "setosa")
    Condition
      Error in `explain()`:
      ! You need to choose between `labels` and `n_labels`.
    Code
      explain(iris_train[1, ], explainer, n_labels = 1, n_features = 0)
    Condition
      Error in `explain()`:
      ! `n_features` must be a whole number larger than or equal to 1, not the number 0.
    Code
      explain(iris_train[1, ], explainer, n_labels = 1, n_features = 2.5)
    Condition
      Error in `explain()`:
      ! `n_features` must be a whole number, not the number 2.5.
    Code
      explain(iris_train[1, ], explainer, n_labels = 1, n_features = 2,
      n_permutations = NA)
    Condition
      Error in `explain()`:
      ! `n_permutations` must be a whole number, not `NA`.

# explain() warns when labels are given for regression

    Code
      . <- explain(iris[1, 2:4], explainer, n_labels = 1, n_features = 2)
    Condition
      Warning:
      `labels` and `n_labels` are ignored when explaining regression models.

