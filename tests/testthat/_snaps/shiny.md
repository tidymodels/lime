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

# the app refuses text that is too short

    Code
      output$text_explanations_plot
    Condition
      Error:
      ! Too short

