test_that("one outcome updates support by Bayes' rule from the published belief", {
  frozen <- blind_frozen_fixture(c(H2 = 0.7, H1 = 0.3))
  choice <- blind_choice_fixture(frozen)
  fit <- update_support(frozen, choice, blind_outcome_fixture(frozen, choice))
  # Counts of 160 and 10 in 200, three outcomes, pseudo-count of one half.
  p <- c(H1 = 160.5, H2 = 10.5) / 201.5
  expect_equal(
    unlist(fit$support),
    c(H1 = 0.3, H2 = 0.7) * p / sum(c(0.3, 0.7) * p),
    tolerance = 1e-12
  )
  # The planner reads the same probabilities from the file it is given.
  belief <- jsonlite::parse_json(frozen$belief_json)
  expect_identical(belief$version, "blind-measurement-belief/1")
  expect_equal(
    unlist(belief$probability$HMBC$H2),
    c(H1 = 10.5, H2 = 150.5, unresolved = 40.5) / 201.5,
    tolerance = 1e-14
  )
  expect_identical(frozen$belief_sha256, evidence_hash(frozen$belief_json))
  expect_identical(fit$review_sha256, strrep("e", 64))
  expect_identical(fit$receipt_id, "00000000-0000-0000-0000-000000000001")
  expect_identical(fit$diagnostics$status, "not_flagged")
})

test_that("per-experiment outcomes work for cross-technique batch release", {
  prior <- c(target_ester = 0.60, acid_isomer = 0.35, byproduct_f2 = 0.05)
  frozen <- commit_support(
    batch_identity_offer_fixture(),
    prior,
    author = "Synthetic analyst",
    reason = "Batch history favors ester."
  )
  choice <- blind_choice_fixture(frozen, experiment = "FTIR")
  fit <- update_support(
    frozen,
    choice,
    blind_outcome_fixture(
      frozen,
      choice,
      outcome = "ester_band",
      experiment = "FTIR"
    )
  )
  p <- c(target_ester = 880.5, acid_isomer = 40.5, byproduct_f2 = 840.5) /
    1001.5
  expect_equal(
    unlist(fit$support),
    prior * p / sum(prior * p),
    tolerance = 1e-12
  )
  expect_equal(fit$support$target_ester, 0.9038, tolerance = 1e-3)
  expect_equal(fit$support$acid_isomer, 0.0243, tolerance = 1e-2)
  expect_equal(fit$support$byproduct_f2, 0.0719, tolerance = 1e-2)
  # An outcome belonging to HRMS cannot be accepted for an FTIR choice.
  expect_error(
    update_support(
      frozen,
      choice,
      blind_outcome_fixture(
        frozen,
        choice,
        outcome = "mass_F1",
        experiment = "FTIR"
      )
    ),
    class = "suppose_reference"
  )
})

test_that("an outcome the simulation never produced cannot rule out a hypothesis", {
  frozen <- blind_frozen_fixture()
  choice <- blind_choice_fixture(frozen)
  fit <- update_support(
    frozen,
    choice,
    blind_outcome_fixture(frozen, choice, "H2")
  )
  expect_gt(fit$support$H1, 0)
  expect_gt(fit$support$H2, 0.99)
  expect_identical(fit$diagnostics$status, "some_candidates_flagged")
})

test_that("a failed run and an uninformative run both leave support unchanged", {
  frozen <- blind_frozen_fixture(c(H1 = 0.3, H2 = 0.7))
  choice <- blind_choice_fixture(frozen)
  failed <- update_support(
    frozen,
    choice,
    blind_outcome_fixture(frozen, choice, NULL, "failed")
  )
  expect_identical(failed$support, failed$starting)
  expect_identical(failed$diagnostics$status, "not_applicable")
  choice <- blind_choice_fixture(frozen, "COSY")
  flat <- update_support(
    frozen,
    choice,
    blind_outcome_fixture(frozen, choice, "unresolved", experiment = "COSY")
  )
  expect_equal(flat$support, flat$starting, tolerance = 1e-12)
})

test_that("high support is reported beside a poor fit of every candidate", {
  row <- function(...) stats::setNames(list(...), c("H1", "H2", "unresolved"))
  frozen <- blind_frozen_fixture(
    counts = list(
      HMBC = list(H1 = row(990, 0, 10), H2 = row(10, 1990, 0)),
      COSY = list(H1 = row(0, 0, 200), H2 = row(0, 0, 200))
    )
  )
  choice <- blind_choice_fixture(frozen)
  fit <- update_support(
    frozen,
    choice,
    blind_outcome_fixture(frozen, choice, "unresolved"),
    diagnostic_level = 0.05
  )
  expect_gt(fit$support$H1, 0.95)
  expect_identical(fit$diagnostics$status, "no_candidate_fits")
  expect_message(print(fit), "least bad")
})

test_that("the files must chain from the outcome back to the frozen belief", {
  frozen <- blind_frozen_fixture()
  choice <- blind_choice_fixture(frozen)
  outcome <- blind_outcome_fixture(frozen, choice)
  refused <- function(choice, outcome, class = "suppose_reference") {
    expect_error(update_support(frozen, choice, outcome), class = class)
  }
  # A belief revised after the choice was made.
  revised <- blind_frozen_fixture(c(H1 = 0.9, H2 = 0.1))
  expect_error(
    update_support(revised, choice, outcome),
    class = "suppose_reference"
  )
  refused(paste0(choice, "\n"), outcome)
  refused(choice, blind_outcome_fixture(frozen, choice, experiment = "COSY"))
  refused(choice, blind_outcome_fixture(frozen, choice, "H9"))
  refused(choice, blind_outcome_fixture(frozen, choice, NULL))
  refused(choice, blind_outcome_fixture(frozen, choice, "H1", "failed"))
  refused(choice, blind_outcome_fixture(frozen, choice, review_sha256 = "bad"))
  refused(choice, blind_outcome_fixture(frozen, choice, receipt_id = " "))
  missing <- blind_choice_fixture(frozen, policy = NULL)
  refused(missing, blind_outcome_fixture(frozen, missing), "suppose_record")
  refused(
    choice,
    blind_outcome_fixture(frozen, choice, receipt_id = NULL),
    "suppose_record"
  )
  refused(
    choice,
    blind_outcome_fixture(frozen, choice, review_sha256 = NULL),
    "suppose_record"
  )
  none <- blind_choice_fixture(frozen, "none")
  refused(none, blind_outcome_fixture(frozen, none, experiment = "none"))
  refused(
    choice,
    blind_outcome_fixture(frozen, choice, synthetic = FALSE),
    "suppose_source"
  )
  frozen$belief_json <- sub("0.5", "0.9", frozen$belief_json, fixed = TRUE)
  refused(choice, outcome, "suppose_integrity")
})

test_that("an offer that leaks, omits or miscounts is refused before freezing", {
  freeze <- function(..., weights = c(H1 = 0.5, H2 = 0.5)) {
    blind_frozen_fixture(weights, ...)
  }
  expect_error(freeze(truth = "H1"), class = "suppose_exposure")
  expect_error(freeze(synthetic = FALSE), class = "suppose_source")
  expect_error(freeze(version = "coating-evidence/1"), class = "suppose_source")
  expect_error(freeze(assumptions = NULL), class = "suppose_record")
  expect_error(freeze(question = " "), class = "suppose_input")
  candidates <- list(list(id = "H1", label = "One"), list(id = "H2"))
  expect_error(freeze(hypotheses = candidates), class = "suppose_input")
  expect_error(
    freeze(
      experiments = list(
        list(
          id = "HMBC",
          resources = list(minutes = 60),
          feasible = TRUE,
          outcomes = list("H1", "H2")
        ),
        list(
          id = "COSY",
          resources = list(minutes = 10),
          feasible = TRUE,
          outcomes = list("H1", "H2", "unresolved")
        )
      )
    ),
    class = "suppose_input"
  )
  row <- function(...) stats::setNames(list(...), c("H1", "H2", "unresolved"))
  counts <- function(first) {
    list(
      HMBC = list(H1 = first, H2 = row(10, 150, 40)),
      COSY = list(H1 = row(0, 0, 200), H2 = row(0, 0, 200))
    )
  }
  expect_no_error(freeze(counts = counts(row(160, 0, 40))))
  for (bad in list(
    row(0.8, 0, 0.2),
    row(-1, 1, 200),
    row(0, 0, 0),
    row(TRUE, 1, 2),
    row(list(1), 1, 2)
  )) {
    expect_error(freeze(counts = counts(bad)), class = "suppose_input")
  }
  expect_error(freeze(counts = counts(NULL)), class = "suppose_input")
  expect_error(freeze(weights = c(H1 = 1, H2 = 0)), class = "suppose_input")
  expect_error(freeze(weights = c(H1 = 0.5, H3 = 0.5)), class = "suppose_input")
})

test_that("a commitment saved as JSON gives the same update in a later session", {
  frozen <- blind_frozen_fixture(c(H1 = 1 / 3, H2 = 2 / 3))
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(json_data(frozen), path, useBytes = TRUE)
  reopened <- jsonlite::fromJSON(path, simplifyDataFrame = FALSE)
  choice <- blind_choice_fixture(frozen)
  outcome <- blind_outcome_fixture(frozen, choice)
  expect_identical(
    update_support(reopened, choice, outcome)$support,
    update_support(frozen, choice, outcome)$support
  )
})

test_that("a saved synthetic result reopens on its original claim revision", {
  original <- claim(
    "One candidate accounts for the simulated reading.",
    "Analyst"
  )
  x <- elicitation_record(original, "Synthetic example")
  frozen <- blind_frozen_fixture()
  choice <- blind_choice_fixture(frozen)
  outcome <- blind_outcome_fixture(frozen, choice, "unresolved")
  fit <- update_support(frozen, choice, outcome)
  saved <- record_support(
    x,
    frozen,
    fit,
    "Reviewer",
    "Keep the inconclusive run."
  )
  revised <- revise_claim(
    original,
    "Analyst",
    "Expand scope",
    scope = "Two runs"
  )
  saved <- record_revision(saved, revised, reason = "Consider a second offer.")
  path <- withr::local_tempfile()
  write_record(saved, path)
  out <- read_record(path)
  expect_identical(x$schema_version, 1L)
  expect_null(x$support_updates)
  expect_identical(out$schema_version, 22L)
  expect_null(out$observations)
  expect_identical(json_data(out), json_data(saved))
  entry <- out$support_updates[[1]]
  expect_s3_class(entry, "suppose_support_entry")
  expect_identical(entry$claim_id, original$id)
  expect_identical(entry$author, "Reviewer")
  expect_identical(entry$reason, "Keep the inconclusive run.")
  expect_identical(entry$commitment, frozen)
  expect_s3_class(entry$result, "suppose_support_update")
  expect_identical(entry$result$outcome_json, outcome)
  expect_identical(entry$result$choice_json, choice)
  expect_equal(entry$result$support, fit$support, tolerance = 1e-12)
  expect_message(print(out), "Synthetic measurement results")

  keep <- function(f, result) {
    record_support(out, f, result, "Reviewer", "Retry")
  }
  expect_error(keep(frozen, fit), class = "suppose_duplicate")
  conflict <- blind_outcome_fixture(frozen, choice, "H2")
  expect_error(
    keep(frozen, update_support(frozen, choice, conflict)),
    class = "suppose_duplicate"
  )
  other <- blind_choice_fixture(frozen, "COSY")
  changed <- blind_outcome_fixture(frozen, other, experiment = "COSY")
  expect_error(
    keep(frozen, update_support(frozen, other, changed)),
    class = "suppose_duplicate"
  )
  fresh <- blind_frozen_fixture(assumptions = list(note = "New simulation"))
  next_choice <- blind_choice_fixture(fresh)
  next_fit <- update_support(
    fresh,
    next_choice,
    blind_outcome_fixture(fresh, next_choice)
  )
  second <- keep(fresh, next_fit)
  expect_length(second$support_updates, 2L)
  expect_identical(second$support_updates[[1]], entry)
  expect_identical(second$support_updates[[2]]$claim_id, revised$id)
  expect_error(keep(fresh, fit), class = "suppose_reference")
  expect_error(
    record_support(x, frozen, fit, "", "No author"),
    class = "suppose_input"
  )
})

test_that("a failed run consumes its offer even though weights do not change", {
  x <- elicitation_record(claim("A simulated run.", "A"))
  frozen <- blind_frozen_fixture()
  choice <- blind_choice_fixture(frozen)
  failed <- blind_outcome_fixture(frozen, choice, NULL, "failed")
  saved <- record_support(
    x,
    frozen,
    update_support(frozen, choice, failed),
    "A",
    "Failure"
  )
  path <- withr::local_tempfile()
  write_record(saved, path)
  out <- read_record(path)
  fit <- out$support_updates[[1]]$result
  expect_identical(fit$status, "failed")
  expect_null(fit$outcome)
  expect_identical(fit$support, fit$starting)
  success <- update_support(
    frozen,
    choice,
    blind_outcome_fixture(frozen, choice)
  )
  expect_error(
    record_support(out, frozen, success, "A", "Replacement"),
    class = "suppose_duplicate"
  )
})

test_that("bundle validation catches duplicate, damaged or unrelated results", {
  x <- elicitation_record(claim("A simulated run.", "A"))
  frozen <- blind_frozen_fixture()
  choice <- blind_choice_fixture(frozen)
  fit <- update_support(frozen, choice, blind_outcome_fixture(frozen, choice))
  saved <- record_support(x, frozen, fit, "Reviewer", "First run")
  path <- withr::local_tempfile()
  reopen <- function(entries, version = 22L) {
    saved$support_updates <- entries
    saved$schema_version <- version
    writeLines(json_data(saved), path)
    read_record(path)
  }
  e <- saved$support_updates[[1]]
  expect_error(reopen(list(e), 21L), class = "suppose_record")
  expect_error(reopen(list(e, e)), class = "suppose_duplicate")
  damaged <- e
  damaged$result$support$H1 <- 0
  expect_error(reopen(list(damaged)), class = "suppose_integrity")
  swapped <- e
  swapped$claim_id <- "other claim"
  expect_error(reopen(list(reseal(swapped))), class = "suppose_revision")
  mismatch <- e
  mismatch$result$outcome <- "H2"
  mismatch$result <- reseal(mismatch$result)
  expect_error(reopen(list(reseal(mismatch))), class = "suppose_reference")
  e$result$choice_json <- paste0(choice, " ")
  e$result <- reseal(e$result)
  expect_error(reopen(list(reseal(e))), class = "suppose_reference")
})

test_that("only feasible experiments can supply a new result", {
  menu <- evidence_json(blind_offer_fixture())$experiments
  menu[[1]]$feasible <- 1
  expect_error(
    blind_frozen_fixture(experiments = menu),
    class = "suppose_input"
  )
  menu[[1]]$feasible <- FALSE
  frozen <- blind_frozen_fixture(experiments = menu)
  choice <- blind_choice_fixture(frozen)
  expect_error(
    update_support(frozen, choice, blind_outcome_fixture(frozen, choice)),
    class = "suppose_reference"
  )
  for (bad in list(list(), list(minutes = -1), list(minutes = TRUE))) {
    menu[[1]]$resources <- bad
    expect_error(
      blind_frozen_fixture(experiments = menu),
      class = "suppose_input"
    )
  }
})

test_that("historical NMR records reopen without admitting unapproved new results", {
  saved <- read_record(test_path("nmr-blind-step", "record.json"))
  entry <- saved$support_updates[[1]]
  fit <- entry$result
  expect_identical(fit$experiment, "HMBC")
  expect_identical(fit$outcome, "unresolved")
  expect_null(fit$receipt_id)
  path <- withr::local_tempfile()
  write_record(saved, path)
  expect_identical(read_record(path)$support_updates, saved$support_updates)

  old <- entry$commitment
  expect_error(
    commit_support(old$offer_json, unlist(fit$starting), "A", "Retry"),
    class = "suppose_source"
  )
  expect_error(
    update_support(old, fit$choice_json, fit$outcome_json),
    class = "suppose_source"
  )
  expect_error(
    record_support(saved, old, fit, "A", "Retry"),
    class = "suppose_reference"
  )

  frozen <- blind_frozen_fixture()
  choice <- blind_choice_fixture(frozen)
  outcome <- blind_outcome_fixture(frozen, choice)
  update <- update_support(frozen, choice, outcome)
  mixed <- record_support(saved, frozen, update, "Reviewer", "New offer")
  write_record(mixed, path, overwrite = TRUE)
  expect_identical(read_record(path)$support_updates[[1]], entry)

  entry$result$outcome_json <- outcome
  entry$result <- reseal(entry$result)
  saved$support_updates[[1]] <- reseal(entry)
  writeLines(json_data(saved), path)
  expect_error(read_record(path), class = "suppose_source")
})
