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

