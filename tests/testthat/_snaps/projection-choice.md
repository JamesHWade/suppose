# a decision must be a person's own, reviewed, and about these submodels

    Code
      record_projection(f$record, f$comparison, reason = "It costs less.")
    Condition
      Error in `record_projection()`:
      ! Say what you decided with `selected_size`: a number of terms, or "keep_reference".
      i To keep a snapshot without deciding, use `record_model_world()`.
    Code
      record_projection(f$record, f$comparison, submodel = f$heat)
    Condition
      Error in `record_projection()`:
      ! Say what you decided with `selected_size`: a number of terms, or "keep_reference".
      i To keep a snapshot without deciding, use `record_model_world()`.
    Code
      decide(f, 1, reviewed = FALSE)
    Condition
      Error in `record_projection()`:
      ! Review the comparison before you record a decision.
      i Look at the scores, the predictors that move together, the concerns and the limitations. Then set `reviewed = TRUE`.
    Code
      decide(f, 1, reason = NULL)
    Condition
      Error in `check_text()`:
      ! `reason` must be one nonempty string.
    Code
      decide(f, 1, author = "")
    Condition
      Error in `check_text()`:
      ! `author` must be one nonempty string.
    Code
      decide(f, 3)
    Condition
      Error in `record_projection()`:
      ! Size 3 has every term, so it is the reference model itself. Use "keep_reference".
    Code
      decide(f, 4)
    Condition
      Error in `check_number()`:
      ! `selected_size` must be one finite number between 0 and 3.
    Code
      decide(f, "size 1")
    Condition
      Error in `record_projection()`:
      ! `selected_size` must be a number of terms, or "keep_reference".
    Code
      decide(f, 2, f$heat)
    Condition
      Error in `record_projection()`:
      ! `submodel` has 1 term, but `selected_size` is 2.
    Code
      decide(f, 1, f$world)
    Condition
      Error in `record_projection()`:
      ! `submodel` was not made from this comparison. Make it with `project_submodel()`.
    Code
      decide(other, 1, f$heat)
    Condition
      Error in `record_projection()`:
      ! `submodel` was not made from this comparison. Make it with `project_submodel()`.

# summaries keep a suggestion apart from a decision

    Code
      writeLines(printed(undecided))
    Output
      -- Comparisons of submodels 
      Mock world: 3 predictor terms searched, suggested size 1.
      Nobody has recorded a decision about it.
      
    Code
      writeLines(printed(x))
    Output
      -- Comparisons of submodels 
      Mock world: 3 predictor terms searched, suggested size 1.
      2026-12-23T00:00:00Z: Engineer chose size 1 (heat). It costs less.
      2026-12-23T00:00:00Z: Engineer kept the reference model. Sites differ.
      2026-12-23T00:00:00Z: Engineer chose size 1 (probe), which the comparison did
      not score. It costs less.
      

