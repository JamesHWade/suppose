# a malformed execution is refused with what to check

    Code
      keep("1 + 1")
    Condition
      Error in `record_analysis()`:
      ! Expected a version 2 execution record, or Deputy's version 1.
    Code
      keep(fixture_execution()[-6])
    Condition
      Error in `record_analysis()`:
      ! Malformed execution record: missing field code.
    Code
      keep(fixture_execution("r", runtime = "bash", sandboxed = NA))
    Condition
      Error in `record_analysis()`:
      ! Malformed execution record: check runtime and sandboxed.
    Code
      keep(fixture_execution(segments = list(list(type = "plot", data = "x"))))
    Condition
      Error in `record_analysis()`:
      ! Expected raw PNG plot data.
    Code
      keep(fixture_execution(segments = list(list(type = "plot", data = raw(8)))))
    Condition
      Error in `record_analysis()`:
      ! Malformed execution output: expected ordered text and PNG plots.

