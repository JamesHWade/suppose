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
  expect_equal(
    unlist(belief$probability$HMBC$H2),
    c(H1 = 10.5, H2 = 150.5, unresolved = 40.5) / 201.5,
    tolerance = 1e-14
  )
  expect_identical(frozen$belief_sha256, evidence_hash(frozen$belief_json))
  expect_identical(fit$diagnostics$status, "not_flagged")
})

test_that("an outcome the simulation never produced cannot rule out a structure", {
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
  expect_error(freeze(outcomes = list("H1", "H2")), class = "suppose_input")
  row <- function(...) stats::setNames(list(...), c("H1", "H2", "unresolved"))
  counts <- function(first) {
    list(
      HMBC = list(H1 = first, H2 = row(10, 150, 40)),
      COSY = list(H1 = row(0, 0, 200), H2 = row(0, 0, 200))
    )
  }
  expect_no_error(freeze(counts = counts(row(160, 0, 40))))
  for (bad in list(row(0.8, 0, 0.2), row(-1, 1, 200), row(0, 0, 0))) {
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

test_that("files written by the simulator and the planner still join", {
  # Exact bytes from one synthetic run: measure-service wrote the offer and the
  # outcome, the planner wrote the choice. The hidden answer is not among them.
  read <- function(name) {
    path <- test_path("nmr-blind-step", name)
    rawToChar(readBin(path, "raw", file.size(path)))
  }
  prior <- c(H1 = 0.25, H2 = 0.25, H3 = 0.25, H4 = 0.25)
  freeze <- function(prior) {
    commit_support(
      read("offer.json"),
      prior,
      author = "Synthetic check",
      reason = "Equal starting weights. No earlier evidence is used."
    )
  }
  # The choice names a digest, so the belief must be rebuilt byte for byte.
  frozen <- freeze(prior)
  choice <- read("choice.json")
  expect_identical(
    jsonlite::parse_json(choice)$belief_sha256,
    frozen$belief_sha256
  )
  fit <- update_support(frozen, choice, read("outcome.json"))
  unresolved <- c(H1 = 887, H2 = 1454, H3 = 280, H4 = 1375) + 0.5
  expect_equal(
    unlist(fit$support),
    unresolved / sum(unresolved),
    tolerance = 1e-12
  )
  # Weights revised after the choice cannot use its outcome.
  later <- freeze(c(H1 = 0.1, H2 = 0.7, H3 = 0.1, H4 = 0.1))
  expect_error(
    update_support(later, choice, read("outcome.json")),
    class = "suppose_reference"
  )
})
