# One blind step crosses three packages as files. The simulator writes the offer
# and the outcome, the planner writes the choice, and this file writes the belief
# between them. Each file names the digest of the one before it, taken over its
# exact bytes, so nobody has to reproduce another language's number formatting.
# Digests show order and detect edits. They cannot show who wrote a file.

blind_file <- function(json, version, fields, call = rlang::caller_env()) {
  if (rlang::is_string(json) && nchar(json, type = "bytes") > 1e6) {
    abort_suppose("The {version} file exceeds 1 MB.", call = call)
  }
  x <- evidence_json(json)
  if (!is.list(x) || !identical(x[["version"]], version)) {
    abort_suppose("Expected a {version} file.", "source", call = call)
  }
  missing <- setdiff(c("version", fields), names(x))
  if (length(missing) || anyDuplicated(names(x))) {
    abort_suppose(
      "The {version} file has repeated fields or lacks {.field {missing}}.",
      "record",
      call = call
    )
  }
  if ("synthetic" %in% fields && !isTRUE(x[["synthetic"]])) {
    abort_suppose(
      "Only files marked synthetic are accepted. Measured data need calibrated rates that this exchange does not carry.",
      "source",
      call = call
    )
  }
  x
}

blind_ids <- function(x, arg, least, call = rlang::caller_env()) {
  ids <- if (is.list(x)) x
  if (
    !is.null(names(ids)) ||
      length(ids) < least ||
      !all(vapply(ids, rlang::is_string, NA)) ||
      !all(nzchar(trimws(unlist(ids)))) ||
      anyDuplicated(unlist(ids))
  ) {
    abort_suppose(
      "The offer needs at least {least} distinct {arg}.",
      call = call
    )
  }
  unlist(ids)
}

blind_offer <- function(json, legacy = FALSE, call = rlang::caller_env()) {
  fields <- c(
    "synthetic",
    if (legacy) "outcomes" else "question",
    "hypotheses",
    "experiments",
    "counts",
    "assumptions",
    "commitments"
  )
  version <- if (legacy) "nmr-blind-offer/1" else "blind-measurement-offer/1"
  x <- blind_file(json, version, fields, call = call)
  # An unexpected field could carry the answer that the step has to hide.
  extra <- setdiff(names(x), c("version", fields))
  if (length(extra)) {
    abort_suppose(
      "The offer has unexpected field{?s} {.field {extra}}. Nothing was frozen.",
      "exposure",
      call = call
    )
  }
  if (
    !legacy && (!rlang::is_string(x$question) || !nzchar(trimws(x$question)))
  ) {
    abort_suppose("The offer needs a non-empty question.", call = call)
  }
  id <- function(rows) lapply(rows, function(r) if (is.list(r)) r[["id"]])
  hypotheses <- blind_ids(id(x$hypotheses), "hypotheses", 2L, call = call)
  experiments <- blind_ids(id(x$experiments), "experiments", 1L, call = call)
  if (any(experiments %in% c("none", "answer"))) {
    abort_suppose(
      "The experiment names {.val none} and {.val answer} are reserved.",
      call = call
    )
  }
  outcomes <- stats::setNames(
    lapply(x$experiments, function(e) {
      blind_ids(
        if (legacy) x$outcomes else e[["outcomes"]],
        "outcomes",
        2L,
        call = call
      )
    }),
    experiments
  )
  matches <- function(z, names) {
    is.list(z) && !anyDuplicated(names(z)) && setequal(names(z), names)
  }
  amount <- function(n) {
    is.numeric(n) && length(n) == 1L && is.finite(n) && n >= 0
  }
  if (!legacy) {
    valid_experiment <- function(e) {
      r <- e[["resources"]]
      rlang::is_bool(e[["feasible"]]) &&
        is.list(r) &&
        length(r) > 0L &&
        !is.null(names(r)) &&
        !anyDuplicated(names(r)) &&
        all(nzchar(trimws(names(r)))) &&
        all(vapply(r, amount, NA))
    }
    if (!all(vapply(x$experiments, valid_experiment, NA))) {
      abort_suppose(
        "Each experiment needs a feasibility flag and nonnegative resource amounts.",
        call = call
      )
    }
    for (h in x$hypotheses) {
      check_text(h[["label"]], "hypothesis label")
    }
  }
  # Check each scalar before unlist() can coerce a boolean or flatten a list.
  count <- function(n) amount(n) && n == floor(n)
  valid_counts <- function(exp) {
    rows <- x$counts[[exp]]
    valid_row <- function(row) {
      matches(row, outcomes[[exp]]) &&
        all(vapply(row, count, NA)) &&
        sum(unlist(row)) > 0
    }
    matches(rows, hypotheses) && all(vapply(rows, valid_row, NA))
  }
  complete <- matches(x$counts, experiments) &&
    all(vapply(experiments, valid_counts, NA))
  if (!complete) {
    abort_suppose(
      "Every experiment needs a whole-number count of each outcome under each hypothesis.",
      call = call
    )
  }
  list(
    question = x$question,
    hypotheses = hypotheses,
    experiments = experiments,
    feasible = if (legacy) {
      experiments
    } else {
      experiments[vapply(x$experiments, `[[`, NA, "feasible")]
    },
    outcomes = outcomes,
    counts = x$counts
  )
}

#' Weigh competing hypotheses against one synthetic blind measurement outcome
#'
#' `commit_support()` freezes what is believed before a measurement is chosen: a
#' starting weight for each competing hypothesis, and the probability of each
#' outcome if that hypothesis were correct. Each offered experiment may declare
#' its own set of observable outcomes. A planner chooses a measurement from
#' those same numbers. `update_support()` then applies Bayes' rule to the one
#' outcome: each weight is multiplied by the probability its hypothesis gave
#' that outcome, and the products are rescaled to sum to one.
#'
#' Outcome probabilities come from the simulated or declared counts in the
#' offer, as `(count + pseudo_count) / (total + pseudo_count * outcomes)`. The
#' pseudo-count stops an outcome that never occurred in a finite simulation from
#' ruling out a hypothesis for good. It is a modeling assumption, as are the
#' rates behind the counts. Neither is a calibrated detection probability.
#'
#' Support is relative to the listed candidates. One candidate can approach a
#' weight of one while every candidate predicts the outcome badly, so the result
#' also gives a tail area for each: the total probability of outcomes no more
#' likely than the one observed. Read the two together.
#'
#' A failed run leaves the weights unchanged, on the assumption that failure does
#' not depend on the hypothesis. A completed run that settles nothing is an
#' outcome and does update them.
#'
#' The outcome names the choice, the choice names the frozen belief, and the
#' belief names the offer. That chain shows the order of the files. It does not
#' show that nobody had seen the answer. Use [record_support()] to keep one
#' outcome per offer in a record. A further step needs its own offer and reasons
#' to treat the outcomes as independent given the hypothesis.
#'
#' @param offer One string holding the exact text of a
#'   `blind-measurement-offer/1` file. Digests cover the UTF-8 bytes, so don't
#'   reformat it.
#' @param weights Named numeric vector with a positive starting weight for each
#'   hypothesis, summing to one. A ranking score is not a probability.
#' @param author,reason Who chose the weights, and why.
#' @param pseudo_count Positive number added to every count.
#' @param commitment A result of `commit_support()`, or the same object read back
#'   from JSON.
#' @param choice One string holding the exact text of the planner's
#'   `blind-measurement-choice/1` file, which must include `belief_sha256`.
#' @param outcome One string holding the exact text of the
#'   `blind-measurement-outcome/1` file. The simulator verifies approval with
#'   the planner before revealing a result. Suppose checks and retains the
#'   outcome's `review_sha256` and `receipt_id` references offline.
#' @param diagnostic_level Tail area below which a candidate is flagged.
#' @return `commit_support()` returns a sealed `suppose_support_commitment`. Its
#'   `belief_json` is the exact `blind-measurement-belief/1` text for the
#'   planner, with digest `belief_sha256`. `update_support()` returns a sealed
#'   `suppose_support_update` with starting and updated weights and a check for
#'   each candidate. Neither changes a record, chooses a measurement or
#'   authorizes one.
#' @export
commit_support <- function(
  offer,
  weights,
  author,
  reason,
  pseudo_count = 0.5
) {
  check_text(author, "author")
  check_text(reason, "reason")
  check_number(pseudo_count, "pseudo_count", 0)
  if (pseudo_count == 0) {
    abort_suppose("{.arg pseudo_count} must be above zero.")
  }
  o <- blind_offer(offer)
  if (
    !is.numeric(weights) ||
      length(weights) != length(o$hypotheses) ||
      !setequal(names(weights), o$hypotheses) ||
      any(!is.finite(weights) | weights <= 0) ||
      abs(sum(weights) - 1) > 1e-9
  ) {
    abort_suppose(
      "Give each hypothesis ({o$hypotheses}) one positive starting weight, summing to one."
    )
  }
  probability <- stats::setNames(
    lapply(o$experiments, function(exp) {
      outs <- o$outcomes[[exp]]
      rows <- o$counts[[exp]]
      lapply(rows[o$hypotheses], function(row) {
        n <- unlist(row)[outs] + pseudo_count
        as.list(n / sum(n))
      })
    }),
    o$experiments
  )
  json <- enc2utf8(as.character(jsonlite::toJSON(
    list(
      version = "blind-measurement-belief/1",
      synthetic = TRUE,
      offer_sha256 = evidence_hash(offer),
      prior = as.list(weights[o$hypotheses]),
      pseudo_count = pseudo_count,
      probability = probability,
      author = author,
      reason = reason
    ),
    auto_unbox = TRUE,
    digits = NA
  )))
  seal(
    list(
      offer_json = enc2utf8(offer),
      belief_json = json,
      belief_sha256 = evidence_hash(json),
      created_at = now_utc()
    ),
    "suppose_support_commitment"
  )
}

check_support_receipt <- function(seen) {
  if (
    !rlang::is_string(seen[["review_sha256"]]) ||
      !grepl("^[0-9a-f]{64}$", seen[["review_sha256"]]) ||
      !rlang::is_string(seen[["receipt_id"]]) ||
      !nzchar(trimws(seen[["receipt_id"]]))
  ) {
    abort_suppose(
      "The outcome lacks a valid approval receipt reference. Nothing was updated.",
      "reference"
    )
  }
}

# Validate the file chain both at calculation time and when reopening a record.
support_files <- function(commitment, choice, outcome, legacy = FALSE) {
  check_seal(commitment, "suppose_support_commitment")
  family <- if (legacy) "nmr-blind-" else "blind-measurement-"
  offer <- blind_offer(commitment$offer_json, legacy = legacy)
  # The planner scored these bytes, so the update reads the same ones.
  belief <- blind_file(
    commitment$belief_json,
    paste0(family, "belief/1"),
    c("synthetic", "offer_sha256", "prior", "probability")
  )
  if (
    !identical(belief$offer_sha256, evidence_hash(commitment$offer_json)) ||
      !identical(
        commitment$belief_sha256,
        evidence_hash(commitment$belief_json)
      )
  ) {
    abort_suppose("The frozen belief and offer disagree.", "reference")
  }
  chosen <- blind_file(
    choice,
    paste0(family, "choice/1"),
    c(
      "offer_sha256",
      "belief_sha256",
      "experiment",
      if (!legacy) c("policy", "reason")
    )
  )
  seen <- blind_file(
    outcome,
    paste0(family, "outcome/1"),
    c(
      "synthetic",
      "offer_sha256",
      "choice_sha256",
      if (!legacy) c("review_sha256", "receipt_id"),
      "experiment",
      "status",
      "outcome"
    )
  )
  if (!legacy) {
    check_text(chosen[["policy"]], "choice policy")
    check_text(chosen[["reason"]], "choice reason")
    check_support_receipt(seen)
  }
  if (
    !identical(chosen[["offer_sha256"]], belief[["offer_sha256"]]) ||
      !identical(chosen[["belief_sha256"]], commitment$belief_sha256)
  ) {
    abort_suppose(
      "The choice was not made from this frozen belief. Nothing was updated.",
      "reference"
    )
  }
  if (
    !identical(seen[["offer_sha256"]], belief[["offer_sha256"]]) ||
      !identical(seen[["choice_sha256"]], evidence_hash(choice)) ||
      !identical(seen[["experiment"]], chosen[["experiment"]])
  ) {
    abort_suppose(
      "The outcome does not answer this choice. Nothing was updated.",
      "reference"
    )
  }
  experiment <- seen[["experiment"]]
  if (!rlang::is_string(experiment) || !experiment %in% offer$feasible) {
    abort_suppose(
      "The choice names no feasible offered experiment, so there is nothing to learn from.",
      "reference"
    )
  }
  status <- seen[["status"]]
  result <- seen[["outcome"]]
  completed <- identical(status, "completed") &&
    rlang::is_string(result) &&
    result %in% offer$outcomes[[experiment]]
  if (!completed && !(identical(status, "failed") && is.null(result))) {
    abort_suppose(
      "Expected a completed run with an offered outcome, or a failed run without one. Nothing was updated.",
      "reference"
    )
  }
  list(offer = offer, belief = belief, seen = seen)
}

#' @rdname commit_support
#' @export
update_support <- function(
  commitment,
  choice,
  outcome,
  diagnostic_level = 0.01
) {
  check_number(diagnostic_level, "diagnostic_level", 0, 1)
  step <- support_files(commitment, choice, outcome)
  offer <- step$offer
  belief <- step$belief
  experiment <- step$seen$experiment
  status <- step$seen$status
  result <- step$seen$outcome
  prior <- unlist(belief$prior)[offer$hypotheses]
  support <- prior
  likelihood <- tail_area <- NULL
  check <- "not_applicable"
  if (status == "completed") {
    rows <- lapply(belief$probability[[experiment]][offer$hypotheses], unlist)
    likelihood <- vapply(rows, `[[`, 0, result)
    score <- log(prior) + log(likelihood)
    score <- exp(score - max(score))
    support <- score / sum(score)
    tail_area <- vapply(
      rows,
      function(p) min(1, sum(p[p <= p[[result]] * (1 + 1e-9)])),
      0
    )
    flagged <- tail_area < diagnostic_level
    check <- if (all(flagged)) {
      "no_candidate_fits"
    } else if (any(flagged)) {
      "some_candidates_flagged"
    } else {
      "not_flagged"
    }
  }
  seal(
    list(
      commitment_id = commitment$id,
      belief_sha256 = commitment$belief_sha256,
      review_sha256 = step$seen$review_sha256,
      receipt_id = step$seen$receipt_id,
      choice_json = enc2utf8(choice),
      outcome_json = enc2utf8(outcome),
      experiment = experiment,
      status = status,
      outcome = result,
      starting = as.list(prior),
      likelihood = as.list(likelihood),
      support = as.list(support),
      diagnostics = list(
        level = diagnostic_level,
        tail_area = as.list(tail_area),
        status = check,
        interpretation = "Support compares the listed candidates only. Tail areas are checks against the frozen simulation, not probabilities that a hypothesis is correct."
      ),
      method = "discrete-outcome-counts-v1",
      created_at = now_utc()
    ),
    "suppose_support_update"
  )
}

#' @export
print.suppose_support_update <- function(x, ...) {
  check_seal(x, "suppose_support_update")
  cli::cli_h2("Support among the listed candidates")
  cli::cli_text(
    "Synthetic {.val {x$experiment}} run {x$status}{if (!is.null(x$outcome)) paste0(': ', x$outcome)}."
  )
  for (id in names(x$support)) {
    area <- x$diagnostics$tail_area[[id]]
    cli::cli_text(
      "{id}: {round(x$starting[[id]], 3)} to {round(x$support[[id]], 3)}{if (!is.null(area)) paste0(' (tail area ', signif(area, 2), ')')}"
    )
  }
  if (identical(x$diagnostics$status, "no_candidate_fits")) {
    cli::cli_alert_warning(
      "Every candidate predicted this outcome badly. The weights only say which was least bad."
    )
  }
  invisible(x)
}

#' Save one synthetic blind measurement result with its frozen belief
#'
#' Attach a simulation result to the current claim revision. The entry keeps the
#' exact offer, belief, choice and outcome, separate from measured observations.
#' Each record permits one result per offer across all revisions. A failed run
#' counts, as does an unresolved outcome. This matches the simulator's limit of
#' one reveal per offer, even if the planner issues a different choice.
#'
#' [update_support()] remains a calculation. The duplicate check applies to the
#' record passed here, including one reopened with [read_record()]. Separate
#' copies of a record do not share a history of later writes.
#'
#' [read_record()] also opens historical `nmr-blind-*/1` results. These predate
#' approval receipts. New entries require the `blind-measurement-*/1` files.
#'
#' @param x An elicitation record.
#' @param commitment The result of [commit_support()] used for the choice.
#' @param update The result of [update_support()] for this commitment.
#' @param author,reason Who retained this result and why.
#' @return A new record with an entry in `support_updates`. Its `commitment`
#'   holds the offer and belief. Its `result` holds the choice, outcome,
#'   candidate weights and diagnostics. Use [write_record()] to save it.
#' @export
record_support <- function(x, commitment, update, author, reason) {
  validate_record(x)
  check_seal(commitment, "suppose_support_commitment")
  check_seal(update, "suppose_support_update")
  check_support_receipt(update)
  i <- length(x$revisions)
  entry <- seal(
    list(
      record_id = x$record_id,
      revision = i,
      claim_id = x$revisions[[i]]$claim$id,
      commitment = commitment,
      result = update,
      author = author,
      reason = reason,
      created_at = now_utc()
    ),
    "suppose_support_entry"
  )
  x$support_updates <- c(x$support_updates, list(entry))
  x$schema_version <- max(x$schema_version, 22L)
  validate_record(x)
  x
}

validate_support_updates <- function(x) {
  entries <- x$support_updates
  if (is.null(entries)) {
    return(invisible(x))
  }
  if (x$schema_version < 22L || !is.list(entries)) {
    abort_suppose("Invalid synthetic blind measurement results.", "record")
  }
  offers <- vapply(
    entries,
    function(entry) {
      check_seal(entry, "suppose_support_entry")
      check_count(
        entry$revision,
        "support revision",
        upper = length(x$revisions)
      )
      check_text(entry$author, "author")
      check_text(entry$reason, "reason")
      if (
        !identical(entry$record_id, x$record_id) ||
          !identical(entry$claim_id, x$revisions[[entry$revision]]$claim$id)
      ) {
        abort_suppose(
          "The blind measurement result belongs to a different claim or record.",
          "revision"
        )
      }
      frozen <- entry$commitment
      fit <- entry$result
      check_seal(fit, "suppose_support_update")
      # Only old, already sealed entries can use the pre-approval NMR format.
      # Require all four files to belong to that family and preserve their bytes.
      legacy <- !any(c("review_sha256", "receipt_id") %in% names(fit))
      step <- support_files(
        frozen,
        fit$choice_json,
        fit$outcome_json,
        legacy = legacy
      )
      if (
        !identical(fit$commitment_id, frozen$id) ||
          !identical(fit$belief_sha256, frozen$belief_sha256) ||
          !identical(fit$review_sha256, step$seen$review_sha256) ||
          !identical(fit$receipt_id, step$seen$receipt_id) ||
          !identical(fit$experiment, step$seen$experiment) ||
          !identical(fit$status, step$seen$status) ||
          !identical(fit$outcome, step$seen$outcome)
      ) {
        abort_suppose(
          "The blind measurement result disagrees with its commitment or outcome.",
          "reference"
        )
      }
      step$belief$offer_sha256
    },
    character(1)
  )
  if (anyDuplicated(offers)) {
    abort_suppose(
      "This record already has a result for that blind measurement offer.",
      "duplicate"
    )
  }
  invisible(x)
}
