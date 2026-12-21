# lime.data.frame() checks its arguments

    Code
      lime(iris_train, model, preprocess = "no")
    Condition
      Error in `lime()`:
      ! `preprocess` must be a function, not the string "no".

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

# lime.character() checks its arguments

    Code
      lime("text", model = NULL)
    Condition
      Error in `lime()`:
      ! `model` must not be `NULL`.
    Code
      lime("text", model = 1, preprocess = 1)
    Condition
      Error in `lime()`:
      ! `preprocess` must be a function, not the number 1.
    Code
      lime("text", model = 1, tokenization = "a")
    Condition
      Error in `lime()`:
      ! `tokenization` must be a function, not the string "a".
    Code
      lime("text", model = 1, keep_word_position = NA)
    Condition
      Error in `lime()`:
      ! `keep_word_position` must be `TRUE` or `FALSE`, not `NA`.

# plot_text_explanations() checks its arguments

    Code
      plot_text_explanations(1)
    Condition
      Error in `plot_text_explanations()`:
      ! `explanations` must be a data frame, not the number 1.
    Code
      plot_text_explanations(data.frame(a = 1))
    Condition
      Error in `plot_text_explanations()`:
      ! `explanations` must have a `data` column.

# interactive_text_explanations() checks its arguments

    Code
      interactive_text_explanations(1)
    Condition
      Error in `interactive_text_explanations()`:
      ! `explainer` must be a list, not the number 1.
    Code
      interactive_text_explanations(list(), title = 1)
    Condition
      Error in `interactive_text_explanations()`:
      ! `title` must be a single string, not the number 1.
    Code
      interactive_text_explanations(list(), minimum_lentgh = 0)
    Condition
      Error in `interactive_text_explanations()`:
      ! `minimum_lentgh` must be a whole number larger than or equal to 1, not the number 0.

