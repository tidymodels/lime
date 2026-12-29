# lime.imagefile() checks its arguments

    Code
      lime(image_path(), model = NULL)
    Condition
      Error in `lime()`:
      ! `model` must not be `NULL`.
    Code
      lime(image_path(), model = image_classifier(), preprocess = "no")
    Condition
      Error in `lime()`:
      ! `preprocess` must be a function, not the string "no".

# explain.imagefile() checks its arguments

    Code
      explain(image_path(), list(), n_labels = 1, n_features = 3)
    Condition
      Error in `explain()`:
      ! `explainer` must be an image explainer, not an empty list.
    Code
      explain(image_path(), explainer, n_features = 3)
    Condition
      Error in `explain()`:
      ! You need to choose between `labels` and `n_labels`.
    Code
      explain(image_path(), explainer, n_labels = 1, n_features = 0)
    Condition
      Error in `explain()`:
      ! `n_features` must be a whole number larger than or equal to 1, not the number 0.
    Code
      explain(image_path(), explainer, n_labels = 1, n_features = 3, n_superpixels = 1.5)
    Condition
      Error in `explain()`:
      ! `n_superpixels` must be a whole number, not the number 1.5.

# explain() warns when labels are given for regression

    Code
      . <- explain_image(explainer, n_labels = 1)
    Condition
      Warning:
      `labels` and `n_labels` are ignored when explaining regression models.

