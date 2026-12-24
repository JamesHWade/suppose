test_that("cohort totals and single units describe the same results", {
  totals <- cohort_import(cohort_rows(events = 3, trials = 8))
  units <- cohort_import(unit_rows(rep(c(1, 0), c(3, 5))))
  expect_identical(c(totals$layout, units$layout), c("cohort", "unit"))
  expect_equal(totals$totals, units$totals)
  expect_equal(
    units$totals[[1]][c("events", "trials")],
    list(events = 3, trials = 8)
  )
  # No laboratory columns are needed or kept.
  expect_false(any(c("batch", "specimen") %in% names(units$rows)))
  # Columns may come in any order.
  expect_equal(
    cohort_import(rev(cohort_rows()))$rows,
    cohort_import(cohort_rows())$rows
  )
})

test_that("results that are not known yet are kept and never read as 0", {
  units <- cohort_import(unit_rows(c(1, NA, 0, NA)))
  expect_identical(units$missing_ids, c("002", "004"))
  expect_equal(
    units$totals[[1]][c("events", "trials", "missing")],
    list(events = 1, trials = 2, missing = 2)
  )
  totals <- cohort_import(cohort_rows(events = c(4, NA), trials = c(10, 30)))
  expect_identical(totals$missing_ids, "c2")
  expect_equal(
    totals$totals[[1]][c("events", "trials", "missing")],
    list(events = 4, trials = 10, missing = 30)
  )
  # A column of only missing values is still a column of results.
  expect_length(cohort_import(unit_rows(c(NA, NA)))$missing_ids, 2)
})

test_that("each offer and population has its own totals", {
  rows <- unit_rows(c(1, 0, 1, 1, 0), offer = c("A", "A", "B", "B", "B"))
  rows$eligible_population <- c("new", "old", "new", "new", "old")
  x <- cohort_import(rows)
  expect_equal(
    x$totals,
    list(
      list(offer = "A", events = 1, trials = 2, missing = 0),
      list(offer = "B", events = 2, trials = 3, missing = 0)
    )
  )
  groups <- cohort_groups("unit", x$rows)
  expect_equal(groups$events, c(1, 0, 2, 0))
  expect_equal(groups$trials, c(1, 1, 2, 1))
})

test_that("a CSV file keeps its IDs and is identified", {
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(unit_rows(c(1, 0, NA)), path, row.names = FALSE, na = "")
  x <- cohort_import(path)
  expect_identical(x$rows$unit_id, c("001", "002", "003"))
  expect_equal(x$rows$outcome, c(1, 0, NA))
  expect_identical(nchar(x$file_hash), 64L)
  expect_error(cohort_import(paste0(path, "-gone")), class = "suppose_io")
  utils::write.csv(
    transform(cohort_rows(), events = c("14", "nine")),
    path,
    row.names = FALSE
  )
  expect_error(cohort_import(path), "events must hold numbers")
})

test_that("interviews are kept for exploration and nothing else", {
  said <- function(role, exposure = "unseen") {
    cohort_import(
      evidence_kind = "interview_or_survey",
      role = role,
      exposure = exposure
    )
  }
  expect_identical(said("exploration", "prior")$role, "exploration")
  for (role in c("update", "assessment")) {
    expect_error(said(role), "exploration", class = "suppose_evidence_kind")
  }
})

test_that("results that shaped the belief cannot be used again", {
  for (exposure in c("prior", "unknown")) {
    expect_error(
      cohort_import(role = "update", exposure = exposure),
      class = "suppose_exposure"
    )
    # They can still be kept.
    kept <- cohort_import(role = "exploration", exposure = exposure)
    expect_identical(kept$exposure, exposure)
  }
  expect_error(
    cohort_import(role = "assessment", exposure = "explored"),
    class = "suppose_exposure"
  )
})

test_that("impossible counts, outcomes, IDs and times are refused", {
  expect_error(cohort_import(cohort_rows(events = 11, trials = 10)), "more")
  expect_error(
    cohort_import(cohort_rows(events = 0.2, trials = 10)),
    "whole numbers"
  )
  expect_error(cohort_import(cohort_rows(-1, 10)), "whole numbers")
  expect_error(cohort_import(cohort_rows(1, NA)), "may be missing")
  expect_error(cohort_import(unit_rows(c(1, 2))), "1 if the person did it")
  expect_error(cohort_import(unit_rows(c(0.5, 1))), "1 if the person did it")
  twice <- unit_rows(c(1, 0))
  twice$unit_id <- "001"
  expect_error(cohort_import(twice), class = "suppose_duplicate")
  late <- cohort_rows()
  late$observed_at[2] <- "2026-02-30T00:00:00Z"
  expect_error(cohort_import(late), "valid UTC")
  expect_error(cohort_import(cohort_rows()[-1]), "one of these layouts")
  expect_error(
    cohort_import(transform(cohort_rows(), batch = "b1")),
    "one of these layouts"
  )
})

test_that("changed rows, totals and declarations are noticed", {
  x <- cohort_import()
  edited <- x
  edited$rows$events[1] <- 60
  expect_error(validate_cohorts(edited), class = "suppose_integrity")
  # Sealing the change again does not hide it.
  expect_error(validate_cohorts(reseal(edited)), "disagree")
  said <- cohort_import(
    evidence_kind = "interview_or_survey",
    role = "exploration"
  )
  said$role <- "update"
  expect_error(
    validate_cohorts(reseal(said)),
    class = "suppose_evidence_kind"
  )
})

test_that("printed results say whether people did it or said it", {
  expect_snapshot({
    cohort_import(cohort_rows(events = c(14, NA), trials = c(60, 55)))
    cohort_import(
      unit_rows(c(1, 1, 0)),
      evidence_kind = "interview_or_survey",
      role = "exploration",
      exposure = "prior",
      source = "Customer interviews"
    )
  })
})
