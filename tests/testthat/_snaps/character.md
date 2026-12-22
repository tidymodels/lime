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

# explain.character() checks its arguments

    Code
      explain("a text", list(), n_labels = 1, n_features = 2)
    Condition
      Error in `explain()`:
      ! `explainer` must be a text explainer, not an empty list.
    Code
      explain("a text", explainer, n_features = 2)
    Condition
      Error in `explain()`:
      ! You need to choose between `labels` and `n_labels`.
    Code
      explain("a text", explainer, n_labels = 1, n_features = 0)
    Condition
      Error in `explain()`:
      ! `n_features` must be a whole number larger than or equal to 1, not the number 0.
    Code
      explain("a text", explainer, n_labels = 1, n_features = 2, n_permutations = 0)
    Condition
      Error in `explain()`:
      ! `n_permutations` must be a whole number larger than or equal to 1, not the number 0.

# explain.character() errors when the predictions are not usable

    Code
      explain("a text here", explainer, n_labels = 1, n_features = 1, n_permutations = 20)
    Condition
      Error in `explain()`:
      ! Predictions contain some `NA`s.

