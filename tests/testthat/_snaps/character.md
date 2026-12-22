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

