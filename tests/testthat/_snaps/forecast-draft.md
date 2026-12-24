# chat has no way to confirm, keep, freeze or assess

    Code
      ask_june(believed(), assumed_percent = 12)
    Condition
      Error:
      ! The "freeze" step has no `assumed_percent`. It takes `basis_id`, `world_scenario`, `offer`, `eligible_population`, `cohort_size`, `planned_ids`, `planned_ids_are`, `source`, `protocol`, `deadline`, `threshold_percent`, `coverage_percent`, and `replaces`.

# a kept draft must fit what it is kept with

    Code
      record_rate(record, scenario, "Ada", "Look", TRUE, form_draft = d)
    Condition
      Error in `record_rate()`:
      ! This form draft belongs to a different kind of result.

