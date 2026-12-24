#' Learn about a rate from what cohorts did
#'
#' Adds the observed events and non-events to the belief. Starting from
#' `Beta(alpha, beta)`, `k` events in `n` trials give `Beta(alpha + k, beta + n - k)`
#' exactly. The original belief is not changed: the result refers to it.
#'
#' Supply every cohort in one call, starting from the original belief. An update
#' cannot be updated again, so no result is counted twice.
#'
#' Results that are not known yet are left out and reported. That is safe only if
#' those people would turn out like the rest.
#' @section Checks:
#' Two checks look for signs that the model does not suit the data. They are
#' warnings, not proof.
#'
#' * `prior_predictive_conflict` asks how surprising the total is under the
#'   original belief.
#' * `common_rate` asks whether the cohorts for one offer differ by more than
#'   chance, using a chi-squared test. It reports `insufficient_data` with one
#'   cohort, or when the expected counts are too small for the test: any below
#'   1, or more than a fifth below 5.
#' @param x A result of [rate_prior()].
#' @param cohorts One [import_cohorts()] result, or a list of them in the order
#'   they arrived. All must be behavioral observations with the role `update`.
#' @param offers Named character vector matching the offers in the data to those
#'   in the belief, such as `c(standard = "Migration service at $5,000")`. Not
#'   needed when they are written the same way.
#' @param independent Set to `TRUE` to confirm that people decided independently
#'   and that nobody is counted twice.
#' @param diagnostic_level Tail area below which a check is flagged.
#' @return A sealed `suppose_rate_update`. Pass it to [predict_rate()] or
#'   [rate_scenario()] to see what the updated belief implies.
#' @export
#' @examples
#' adoption <- claim(
#'   "At least 20% of eligible accounts will buy the migration service.",
#'   author = "Product lead",
#'   target = "Share of eligible accounts that buy within 60 days",
#'   scope = "Accounts on the legacy plan, offered the service at $5,000",
#'   threshold = 0.2
#' )
#' prior <- rate_prior(adoption, rate_judgment(
#'   "Migration service at $5,000",
#'   values = c(0.10, 0.30),
#'   probabilities = c(0.05, 0.95),
#'   author = "Product lead",
#'   answer = "Between 10% and 30%, with 90% probability."
#' ))
#' orders <- import_cohorts(
#'   data.frame(
#'     cohort_id = c("march", "april"),
#'     events = c(14, 9),
#'     trials = c(60, 55),
#'     eligible_population = "Accounts on the legacy plan",
#'     offer = "Migration service at $5,000",
#'     observed_at = c("2026-04-30T00:00:00Z", "2026-05-31T00:00:00Z")
#'   ),
#'   source = "Synthetic orders export",
#'   protocol = "Paid orders within 60 days of the offer",
#'   author = "Analyst",
#'   evidence_kind = "behavioral_observation",
#'   role = "update",
#'   exposure = "unseen"
#' )
#' updated <- update_rate(prior, orders, independent = TRUE)
#' updated
#' predict_rate(updated, cohort_size = 120)
update_rate <- function(
  x,
  cohorts,
  offers = NULL,
  independent = FALSE,
  diagnostic_level = 0.01
) {
  if (is.list(x) && identical(x$type, "suppose_rate_update")) {
    abort_suppose(
      "Start from the original belief and supply all the cohorts together, so that no result is counted twice.",
      "revision"
    )
  }
  check_seal(x, "suppose_rate_prior")
  if (!isTRUE(independent)) {
    abort_suppose(
      "Set {.code independent = TRUE} to confirm that people decided independently and that nobody is counted twice.",
      "independence"
    )
  }
  check_number(diagnostic_level, "diagnostic_level", 0, 1)
  if (diagnostic_level %in% c(0, 1)) {
    abort_suppose(
      "Choose a {.arg diagnostic_level} strictly between 0 and 1."
    )
  }
  if (is.list(cohorts) && identical(cohorts$type, "suppose_cohorts")) {
    cohorts <- list(cohorts)
  }
  if (!is.list(cohorts) || !length(cohorts)) {
    abort_suppose("Supply the results of {.fn import_cohorts}.")
  }
  settled <- check_update_cohorts(cohorts)
  known_offers <- vapply(x$offers, `[[`, character(1), "offer")
  groups <- do.call(
    rbind,
    lapply(settled, function(o) cohort_groups(o$layout, o$rows))
  )
  offers <- match_rate_offers(unique(groups$offer), known_offers, offers)
  groups$offer <- unname(offers[groups$offer])
  if (sum(groups$trials) == 0) {
    abort_suppose(
      "None of these results are known yet, so there is nothing to learn from.",
      "incomplete"
    )
  }
  updated <- lapply(x$offers, function(prior) {
    mine <- groups[groups$offer == prior$offer, ]
    k <- sum(mine$events)
    n <- sum(mine$trials)
    if (n > rate_max_cohort) {
      abort_suppose(
        "An update can use at most {format_count(rate_max_cohort)} trials for one offer.",
        "unsupported"
      )
    }
    posterior <- list(
      offer = prior$offer,
      alpha = prior$alpha + k,
      beta = prior$beta + n - k
    )
    c(
      posterior,
      list(
        prior = prior[c("alpha", "beta")],
        cohorts = sum(mine$trials > 0),
        events = k,
        trials = n,
        missing = sum(mine$missing),
        prior_rate = rate_summary(prior, x$claim$threshold),
        rate = rate_summary(posterior, x$claim$threshold),
        prior_predictive_conflict = rate_conflict(
          prior,
          k,
          n,
          diagnostic_level
        ),
        common_rate = common_rate_check(
          mine$events,
          mine$trials,
          diagnostic_level
        )
      )
    )
  })
  populations <- unique(groups$population)
  missing <- sum(groups$missing)
  seal(
    list(
      prior_id = x$id,
      claim_id = x$claim$id,
      threshold = x$claim$threshold,
      cohort_ids = vapply(cohorts, `[[`, character(1), "id"),
      offer_map = as.list(offers),
      independent = TRUE,
      diagnostic_level = diagnostic_level,
      offers = updated,
      eligible_populations = populations,
      notes = c(
        if (missing > 0) {
          sprintf(
            "%s not known yet and left out. That is safe only if they would turn out like the rest.",
            if (missing == 1) {
              "1 outcome is"
            } else {
              paste(format_count(missing), "outcomes are")
            }
          )
        },
        if (length(populations) > 1L) {
          sprintf(
            "The results cover %d eligible populations, treated here as one. Check that the claim is about all of them.",
            length(populations)
          )
        }
      ) %||%
        character(),
      interpretation = "Checks are not probabilities that the model is true. A check that is not flagged does not show that the model fits; with few results it can miss a real problem.",
      method = "beta-binomial-conjugate-v1",
      created_at = now_utc()
    ),
    "suppose_rate_update"
  )
}

check_update_cohorts <- function(cohorts, call = rlang::caller_env()) {
  layouts <- character()
  for (o in cohorts) {
    validate_cohorts(o)
    if (o$evidence_kind != "behavioral_observation") {
      abort_suppose(
        c(
          "Only what people did can update a rate.",
          "x" = "{.val {o$source}} holds interview or survey answers."
        ),
        "evidence_kind",
        call = call
      )
    }
    if (o$role != "update" || !o$exposure %in% c("unseen", "explored")) {
      abort_suppose(
        c(
          "Use only results designated for updating, which did not already shape the belief.",
          "x" = "{.val {o$source}} has the role {.val {o$role}} and the exposure {.val {o$exposure}}."
        ),
        "exposure",
        call = call
      )
    }
    # Totals and single units from one source describe the same people.
    if (o$source %in% names(layouts) && layouts[[o$source]] != o$layout) {
      abort_suppose(
        c(
          "{.val {o$source}} was supplied both as totals and as single units, which would count people twice.",
          "i" = "Use one layout for each source."
        ),
        "duplicate",
        call = call
      )
    }
    layouts[[o$source]] <- o$layout
  }
  settle_cohorts(
    cohorts,
    "The same result was supplied more than once.",
    call = call
  )
}

match_rate_offers <- function(
  labels,
  known,
  offers,
  call = rlang::caller_env()
) {
  if (is.null(offers)) {
    offers <- stats::setNames(labels, labels)
  } else {
    check_strings(offers, "offers")
    if (is.null(names(offers)) || anyDuplicated(names(offers))) {
      abort_suppose(
        "Name each of {.arg offers} once, with the offer as written in the data.",
        call = call
      )
    }
  }
  unmatched <- c(
    setdiff(labels, names(offers)),
    names(offers)[!offers %in% known]
  )
  if (length(unmatched)) {
    abort_suppose(
      c(
        "Match every offer in the data to one in the belief, using {.arg offers}.",
        "x" = "Not matched: {.val {unique(unmatched)}}.",
        "i" = "The belief covers {.val {known}}."
      ),
      "offer",
      call = call
    )
  }
  offers[labels]
}

rate_conflict <- function(prior, events, trials, level) {
  if (trials == 0) {
    return(list(status = "insufficient_data"))
  }
  p <- cohort_probabilities(prior, trials)
  k <- seq.int(0, trials)
  tail_area <- min(1, 2 * min(sum(p[k <= events]), sum(p[k >= events])))
  list(
    tail_area = tail_area,
    status = if (tail_area < level) "prior_data_conflict" else "not_flagged"
  )
}

common_rate_check <- function(events, trials, level) {
  events <- events[trials > 0]
  trials <- trials[trials > 0]
  if (length(trials) < 2L) {
    return(list(status = "insufficient_data"))
  }
  rate <- sum(events) / sum(trials)
  expected <- c(trials * rate, trials * (1 - rate))
  if (min(expected) < 1 || mean(expected < 5) > 0.2) {
    return(list(status = "insufficient_data"))
  }
  statistic <- sum((c(events, trials - events) - expected)^2 / expected)
  df <- length(trials) - 1
  tail_area <- stats::pchisq(statistic, df, lower.tail = FALSE)
  list(
    statistic = statistic,
    df = df,
    tail_area = tail_area,
    status = if (tail_area < level) "cohorts_differ" else "not_flagged"
  )
}

#' Keep a judgment, a belief, an update or a scenario about a rate
#'
#' Results are added and never replaced, so an update leaves the belief it
#' started from in the record. Keep that belief first, then the cohort results
#' with [record_cohorts()], then the update. A scenario needs the belief or
#' update it explores.
#' @param x A local record.
#' @param result A result of [rate_judgment()], [rate_prior()], [update_rate()]
#'   or [rate_scenario()], about the record's current claim. A judgment is worth
#'   keeping by itself when it cannot be fitted, such as an answer in words.
#' @param author Person who reviewed the result.
#' @param reason Why it is worth keeping.
#' @param reviewed Set to `TRUE` to confirm that the author reviewed the result:
#'   how well a belief matches the answers, or the checks and notes of an update.
#' @param form_draft Optional chat draft of the form that led to the result, kept
#'   to show what was suggested and what the author changed.
#' @return A schema-16 record with the result in a separate collection.
#' @export
record_rate <- function(
  x,
  result,
  author,
  reason,
  reviewed = FALSE,
  form_draft = NULL
) {
  validate_record(x)
  kind <- rate_entry_kind(result)
  # A belief may start a new revision of the claim first, so its draft can be
  # about the record before that.
  check_forecast_draft(
    form_draft,
    kind,
    if (kind == "scenario") proposal_basis_id(x)
  )
  check_text(author, "author")
  check_text(reason, "reason")
  if (!isTRUE(reviewed)) {
    abort_suppose(
      "Review the result, then set {.code reviewed = TRUE} to keep it.",
      "review"
    )
  }
  if (kind == "belief" && !isTRUE(result$fit_ok)) {
    abort_suppose(
      c(
        "This belief does not match the stated rates closely enough to keep.",
        "i" = "Ask again, or fit it with a {.arg tolerance} you accept."
      ),
      "fit"
    )
  }
  if (result$id %in% rate_result_ids(x)) {
    abort_suppose("This result is already in the record.", "duplicate")
  }
  index <- length(x$revisions)
  entry <- seal(
    list(
      kind = kind,
      result = result,
      revision = index,
      author = author,
      reason = reason,
      form_draft = form_draft,
      created_at = now_utc()
    ),
    "suppose_rate_entry"
  )
  check_rate_references(x, entry, x$rates)
  x$rates <- c(x$rates, list(entry))
  x$schema_version <- max(x$schema_version, 16L)
  validate_record(x)
  x
}

rate_entry_kind <- function(result, call = rlang::caller_env()) {
  kinds <- c(
    suppose_rate_judgment = "judgment",
    suppose_rate_prior = "belief",
    suppose_rate_update = "update",
    suppose_rate_scenario = "scenario"
  )
  type <- if (is.list(result)) result$type
  if (!rlang::is_string(type, names(kinds))) {
    abort_suppose(
      "Supply a result of {.fn rate_judgment}, {.fn rate_prior}, {.fn update_rate} or {.fn rate_scenario}.",
      call = call
    )
  }
  check_seal(result, type)
  kinds[[type]]
}

rate_result_ids <- function(x) {
  vapply(x$rates, function(e) e$result$id, character(1))
}

# Checks that what a result refers to is in the record, before it. Returns those
# things, so a saved result can be recomputed from them.
check_rate_references <- function(
  x,
  entry,
  earlier,
  call = rlang::caller_env()
) {
  result <- entry$result
  # A judgment stands on its own, and takes the claim of the entry that keeps it.
  if (entry$kind == "judgment") {
    return(NULL)
  }
  claim_id <- if (entry$kind == "belief") result$claim$id else result$claim_id
  if (!identical(x$revisions[[entry$revision]]$claim$id, claim_id)) {
    abort_suppose(
      "The result must be about the record's current claim.",
      "revision",
      call = call
    )
  }
  basis_id <- switch(
    entry$kind,
    update = result$prior_id,
    scenario = result$basis_id
  )
  if (is.null(basis_id)) {
    return(NULL)
  }
  basis <- Filter(
    function(e) {
      identical(e$result$id, basis_id) &&
        e$kind %in% c("belief", if (entry$kind == "scenario") "update")
    },
    earlier
  )
  if (!length(basis)) {
    abort_suppose(
      "Keep the belief this {entry$kind} starts from first.",
      "revision",
      call = call
    )
  }
  cohorts <- if (entry$kind == "update") {
    attached <- Filter(
      function(a) {
        a$data$id %in% result$cohort_ids && identical(a$claim_id, claim_id)
      },
      x$cohorts
    )
    ids <- vapply(attached, function(a) a$data$id, character(1))
    if (!setequal(ids, result$cohort_ids)) {
      abort_suppose(
        "Attach the update's cohort results to this claim first, with {.fn record_cohorts}.",
        "revision",
        call = call
      )
    }
    lapply(attached[match(result$cohort_ids, ids)], `[[`, "data")
  }
  list(basis = basis[[1]]$result, cohorts = cohorts)
}

validate_rates <- function(x) {
  if (is.null(x$rates)) {
    return(invisible(x))
  }
  if (x$schema_version < 16L || !is.list(x$rates)) {
    abort_suppose("Invalid rate collection.", "record")
  }
  for (i in seq_along(x$rates)) {
    entry <- x$rates[[i]]
    check_seal(entry, "suppose_rate_entry")
    if (!identical(entry$kind, rate_entry_kind(entry$result))) {
      abort_suppose("Malformed rate entry.", "record")
    }
    check_text(entry$author, "rate author")
    check_text(entry$reason, "rate reason")
    check_forecast_draft(entry$form_draft, entry$kind)
    check_count(entry$revision, "rate revision", upper = length(x$revisions))
    used <- check_rate_references(x, entry, x$rates[seq_len(i - 1L)])
    check_rate_result(entry$kind, entry$result, used)
  }
  if (anyDuplicated(rate_result_ids(x))) {
    abort_suppose("A rate result is retained twice.", "record")
  }
  invisible(x)
}

# A seal shows that a result was not edited by accident. This shows that its
# numbers follow from the inputs in the record.
check_rate_result <- function(kind, result, used) {
  rebuilt <- switch(
    kind,
    judgment = rate_judgment(
      result$offer,
      values = result$values,
      probabilities = result$probabilities,
      author = result$author,
      answer = result$answer,
      rationale = result$rationale,
      source = result$source,
      observed = if (length(result$observed)) result$observed
    ),
    belief = rebuild_rate_fit(result),
    update = update_rate(
      used$basis,
      used$cohorts,
      offers = unlist(result$offer_map),
      independent = result$independent,
      diagnostic_level = result$diagnostic_level
    ),
    scenario = rate_scenario(
      used$basis,
      result$label,
      cohort_size = result$cohort$size,
      offer = result$offer,
      conditions = unlist(result$conditions),
      assumed_rate = result$assumed_rate,
      threshold = result$threshold
    )
  )
  ignored <- c("id", "created_at")
  if (
    !same_as_saved(
      result[setdiff(names(result), ignored)],
      rebuilt[setdiff(names(rebuilt), ignored)]
    )
  ) {
    abort_suppose(
      "The saved {kind} does not match the inputs in the record.",
      "record"
    )
  }
}

# Compares two results as a file would keep them, since JSON does not keep every
# R type, and allows for rounding on another machine.
same_as_saved <- function(a, b) {
  as_saved <- function(z) {
    jsonlite::fromJSON(
      json_data(z),
      simplifyDataFrame = FALSE,
      simplifyMatrix = FALSE
    )
  }
  isTRUE(all.equal(as_saved(a), as_saved(b), tolerance = 1e-6))
}

# Recomputes what follows from the saved alpha and beta. The search for them is
# not repeated: it may end at slightly different values on another machine.
rebuild_rate_fit <- function(x) {
  check_seal(x$claim, "suppose_claim")
  if (length(x$judgments) != length(x$offers) || !length(x$offers) %in% 1:2) {
    abort_suppose("Malformed belief about a rate.", "record")
  }
  for (i in seq_along(x$offers)) {
    j <- x$judgments[[i]]
    fit <- x$offers[[i]]
    check_seal(j, "suppose_rate_judgment")
    for (shape in c("alpha", "beta")) {
      check_number(fit[[shape]], shape, 0)
    }
    implied <- stats::qbeta(j$probabilities, fit$alpha, fit$beta)
    x$offers[[i]] <- list(
      offer = j$offer,
      alpha = fit$alpha,
      beta = fit$beta,
      implied = implied,
      residual = implied - j$values,
      worth_outcomes = fit$alpha + fit$beta
    )
  }
  x$max_error <- max(abs(unlist(lapply(x$offers, `[[`, "residual"))))
  x$fit_ok <- x$max_error <= x$tolerance
  x
}

rate_inventory <- function(x) {
  lapply(x$rates, function(e) {
    r <- e$result
    offers <- switch(
      e$kind,
      belief = lapply(r$offers, function(o) {
        c(
          o[c("offer", "alpha", "beta")],
          list(rate = rate_summary(o, r$claim$threshold))
        )
      }),
      update = r$offers
    )
    c(
      list(
        id = r$id,
        kind = e$kind,
        revision = e$revision,
        author = e$author,
        reason = e$reason
      ),
      if (e$kind == "judgment") {
        r[c("offer", "answer", "values", "probabilities", "issues")]
      } else if (e$kind == "scenario") {
        r[c(
          "basis_id",
          "label",
          "offer",
          "conditions",
          "assumed_rate",
          "threshold",
          "rate",
          "cohort",
          "statement"
        )]
      } else {
        list(
          prior_id = r$prior_id,
          threshold = r$threshold %||% r$claim$threshold,
          offers = offers,
          notes = r$notes
        )
      }
    )
  })
}

#' @export
print.suppose_rate_update <- function(x, ...) {
  check_seal(x, "suppose_rate_update")
  cli::cli_h2("Updated belief about a rate")
  for (offer in x$offers) {
    if (offer$trials == 0) {
      cli::cli_text("{offer$offer}: no results, so the belief is unchanged.")
      next
    }
    before <- offer$prior_rate
    after <- offer$rate
    cli::cli_text(
      "{offer$offer}: {format_count(offer$events)} of {format_count(offer$trials)} moved the rate from {format_rate(before$median)} to {format_rate(after$median)}, central 90% interval {format_rate(after$lower)} to {format_rate(after$upper)}. The chance it is at least {format_rate(x$threshold)} went from {format_chance(before$probability_at_least)} to {format_chance(after$probability_at_least)}."
    )
    if (offer$prior_predictive_conflict$status == "prior_data_conflict") {
      cli::cli_text(
        "The results are surprising under the original belief (tail area {signif(offer$prior_predictive_conflict$tail_area, 2)}). Look again at both before relying on the update."
      )
    }
    if (offer$common_rate$status == "cohorts_differ") {
      cli::cli_text(
        "The cohorts differ by more than chance (tail area {signif(offer$common_rate$tail_area, 2)}), so one shared rate may be too certain."
      )
    }
  }
  for (note in x$notes) {
    cli::cli_text("{note}")
  }
  invisible(x)
}
