# Forecasts of a cohort's result. A forecast is frozen before the outcomes exist
# and assessed after its deadline, from every result its source has provided.

forecast_method <- "cohort-forecast-v1"

#' Freeze a forecast of a cohort before its outcomes exist
#'
#' Fixes what is predicted, for whom, by when, and how it will be judged. Nothing
#' that happens later changes it: a revised claim, a new belief or another
#' deadline needs a new forecast. To correct a plan before its deadline, while its
#' outcomes are still unseen, freeze another one with `replaces`. Once the record
#' holds results for a forecast, it can only be assessed.
#'
#' The forecast can rest on a belief or an update kept with [record_rate()]. It
#' can also rest on a model world of a yes-or-no outcome, kept with
#' [record_model_world()], at one of its scenarios. Each simulated rate from the
#' model then stands for one possible rate of the cohort.
#'
#' A [rate_scenario()] cannot be frozen. It answers a what-if question, and says
#' nothing about what will happen.
#' @section Which results will count:
#' Every result that `source` provides for assessment after the freeze counts, so
#' a favorable part cannot be picked later. If the source also holds other
#' cohorts, name the ones you mean: use `unit_ids` for the people or accounts, or
#' `cohort_ids` for whole cohorts.
#' @param x A local record.
#' @param basis_id ID of the belief, update or model world to forecast from. A
#'   belief or update must be about the record's current claim.
#' @param eligible_population Who the cohort is drawn from, written as it will be
#'   in the results.
#' @param offer What they are offered, written as it will be in the results. Not
#'   needed for a belief about one offer.
#' @param cohort_size How many people or accounts the cohort has. Leave it out
#'   with `unit_ids`.
#' @param source Source identifier of the future results, as in
#'   [import_cohorts()].
#' @param protocol How the results will be collected, as in [import_cohorts()].
#' @param horizon Deadline as a UTC ISO 8601 timestamp.
#' @param author Person making the forecast.
#' @param reason Why this forecast is worth testing.
#' @param unit_ids,cohort_ids Optional IDs of the people or accounts, or of the
#'   cohorts, that the forecast is about. Supply one or neither.
#' @param scenario For a model world, the number of the scenario to use.
#' @param threshold Rate to test, by default the claim's own.
#' @param coverage Probability that the prediction interval should hold.
#' @param independent Set to `TRUE` to confirm that people decide independently.
#' @param outcomes_unseen Set to `TRUE` to confirm that nobody has seen any of
#'   these outcomes.
#' @param replaces Optional ID of an earlier forecast that this one corrects.
#' @param form_draft Optional chat draft of the form that led to the forecast,
#'   kept to show what was suggested and what the author changed.
#' @return A schema-17 record with a sealed `suppose_forecast` in `forecasts`.
#' @seealso [assess_forecast()] once the deadline has passed.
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
#' record <- elicitation_record(adoption) |>
#'   record_rate(prior, "Product lead", "What we expect", reviewed = TRUE) |>
#'   commit_forecast(
#'     prior$id,
#'     eligible_population = "Accounts on the legacy plan",
#'     cohort_size = 120,
#'     source = "Orders export",
#'     protocol = "Paid orders within 60 days of the offer",
#'     horizon = "2099-03-31T00:00:00Z",
#'     author = "Product lead",
#'     reason = "The first full cohort",
#'     independent = TRUE,
#'     outcomes_unseen = TRUE
#'   )
#' record$forecasts[[1]]
commit_forecast <- function(
  x,
  basis_id,
  eligible_population,
  offer = NULL,
  cohort_size = NULL,
  source,
  protocol,
  horizon,
  author,
  reason,
  unit_ids = NULL,
  cohort_ids = NULL,
  scenario = NULL,
  threshold = NULL,
  coverage = 0.9,
  independent = FALSE,
  outcomes_unseen = FALSE,
  replaces = NULL,
  form_draft = NULL
) {
  validate_record(x)
  check_forecast_draft(form_draft, "forecast", proposal_basis_id(x))
  for (arg in c(
    "basis_id",
    "eligible_population",
    "source",
    "protocol",
    "horizon",
    "author",
    "reason"
  )) {
    check_text(get(arg), arg)
  }
  check_text(offer, "offer", TRUE)
  check_text(replaces, "replaces", TRUE)
  if (!isTRUE(independent) || !isTRUE(outcomes_unseen)) {
    abort_suppose(
      "Confirm that people decide independently and that nobody has seen these outcomes, with {.code independent = TRUE} and {.code outcomes_unseen = TRUE}.",
      "commitment"
    )
  }
  created_at <- now_utc()
  if (utc_seconds(horizon, "horizon") <= utc_seconds(created_at)) {
    abort_suppose(
      "The deadline must be in the future when a forecast is frozen.",
      "horizon"
    )
  }
  index <- length(x$revisions)
  claim <- x$revisions[[index]]$claim
  basis <- forecast_basis(x, claim$id, basis_id, offer, scenario)
  cohort <- forecast_cohort(cohort_size, unit_ids, cohort_ids)
  threshold <- threshold %||% claim$threshold
  if (is.null(threshold)) {
    abort_suppose(
      "Give a {.arg threshold}, since the claim has none.",
      "incomplete"
    )
  }
  check_rate_threshold(threshold, "The threshold")
  check_number(coverage, "coverage", 0, 1)
  if (coverage %in% c(0, 1)) {
    abort_suppose("{.arg coverage} must lie strictly between 0 and 1.")
  }
  check_forecast_unseen(x, source, cohort)
  if (!is.null(replaces)) {
    check_forecast_replaced(x, replaces)
  }
  forecast <- seal(
    list(
      record_id = x$record_id,
      revision = index,
      claim_id = claim$id,
      basis = basis$reference,
      eligible_population = eligible_population,
      offer = basis$offer,
      cohort = cohort,
      source = source,
      protocol = protocol,
      horizon = horizon,
      prediction = forecast_prediction(
        basis$rate,
        cohort$size,
        threshold,
        coverage
      ),
      rule = list(
        method = forecast_method,
        threshold = threshold,
        coverage = coverage,
        comparison = "inclusive_central_prediction_interval",
        missing = "exact_bounds_without_imputation",
        selection = "every_designated_result_from_the_source"
      ),
      independent = TRUE,
      outcomes_unseen = TRUE,
      author = author,
      reason = reason,
      replaces = replaces,
      form_draft = form_draft,
      created_at = created_at
    ),
    "suppose_forecast"
  )
  x$forecasts <- c(x$forecasts, list(forecast))
  x$schema_version <- max(x$schema_version, 17L)
  validate_record(x)
  x
}

# Seconds since 1970, for UTC timestamps. With a name, checks one first.
utc_seconds <- function(x, name = NULL) {
  if (!is.null(name)) {
    test_time(x, name)
  }
  as.numeric(as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
}

# The rate a forecast rests on: a Beta distribution, or draws from a model.
forecast_basis <- function(
  x,
  claim_id,
  basis_id,
  offer,
  scenario,
  call = rlang::caller_env()
) {
  entry <- Filter(function(e) identical(e$result$id, basis_id), x$rates)
  if (length(entry)) {
    return(rate_forecast_basis(entry[[1]], claim_id, offer, scenario, call))
  }
  world <- Filter(function(w) identical(w$id, basis_id), x$model_worlds)
  if (!length(world)) {
    abort_suppose(
      "Keep the belief, update or model world in this record first, then use its ID as {.arg basis_id}.",
      "revision",
      call = call
    )
  }
  world_forecast_basis(world[[1]], offer, scenario, call)
}

rate_forecast_basis <- function(entry, claim_id, offer, scenario, call) {
  if (entry$kind == "scenario") {
    abort_suppose(
      c(
        "A scenario is not a forecast, so it cannot be frozen.",
        "i" = "Use the ID of the belief or update that says what you expect."
      ),
      "scenario",
      call = call
    )
  }
  if (entry$kind == "judgment") {
    abort_suppose(
      "Turn this judgment into a belief with {.fn rate_prior} first.",
      "judgment",
      call = call
    )
  }
  if (!is.null(scenario)) {
    abort_suppose(
      "{.arg scenario} is only for a model world.",
      call = call
    )
  }
  basis <- rate_basis(entry$result)
  if (!identical(basis$claim_id, claim_id)) {
    abort_suppose(
      "The {entry$kind} must be about the record's current claim.",
      "revision",
      call = call
    )
  }
  offers <- vapply(basis$offers, `[[`, character(1), "offer")
  if (is.null(offer) && length(offers) == 1L) {
    offer <- offers
  }
  if (is.null(offer) || !offer %in% offers) {
    abort_suppose(
      "{.arg offer} must be one that the {entry$kind} covers: {.val {offers}}.",
      "offer",
      call = call
    )
  }
  list(
    reference = list(kind = entry$kind, id = basis$id),
    offer = offer,
    rate = basis$offers[[match(offer, offers)]]
  )
}

# A yes-or-no model describes a rate, unless its outcome was truncated.
world_has_rate <- function(w) {
  w$family %in% c("binomial", "bernoulli") && is.null(w$truncation_bounds)
}

world_forecast_basis <- function(w, offer, scenario, call) {
  if (!world_has_rate(w)) {
    abort_suppose(
      "This model world does not predict yes-or-no outcomes, so it has no rate to forecast from.",
      "unsupported",
      call = call
    )
  }
  if (is.null(offer)) {
    abort_suppose(
      "Say which {.arg offer} the model's scenario describes.",
      "offer",
      call = call
    )
  }
  if (
    !rlang::is_integerish(scenario, n = 1, finite = TRUE) ||
      scenario < 1 ||
      scenario > length(w$scenarios)
  ) {
    abort_suppose(
      "Choose a {.arg scenario} from 1 to {length(w$scenarios)}.",
      call = call
    )
  }
  scenario <- as.integer(scenario)
  p <- vapply(w$expected, function(draw) draw[[scenario]], numeric(1))
  if (identical(world_outcome_type(w), "count")) {
    p <- p / w$trials[[scenario]]
  }
  list(
    reference = list(
      kind = "model_world",
      id = w$id,
      title = w$title,
      scenario = scenario,
      conditions = w$scenarios[[scenario]]
    ),
    offer = offer,
    # Rounding can leave a rate a hair outside 0 to 1.
    rate = list(draws = pmin(pmax(p, 0), 1))
  )
}

forecast_cohort <- function(
  size,
  unit_ids,
  cohort_ids,
  call = rlang::caller_env()
) {
  if (!is.null(unit_ids) && !is.null(cohort_ids)) {
    abort_suppose(
      "Name people with {.arg unit_ids} or whole cohorts with {.arg cohort_ids}, not both.",
      call = call
    )
  }
  ids <- unit_ids %||% cohort_ids
  if (!is.null(ids)) {
    check_strings(ids, if (is.null(unit_ids)) "cohort_ids" else "unit_ids")
    if (!length(ids) || anyDuplicated(ids)) {
      abort_suppose(
        "Each planned ID must appear once.",
        "duplicate",
        call = call
      )
    }
  }
  if (!is.null(unit_ids)) {
    if (!is.null(size) && !identical(as.numeric(size), length(ids) + 0)) {
      abort_suppose(
        "{.arg cohort_size} must match the {length(ids)} planned {.arg unit_ids}, or be left out.",
        call = call
      )
    }
    size <- length(ids)
  }
  if (is.null(size)) {
    abort_suppose(
      "Give the {.arg cohort_size}, or the {.arg unit_ids} the forecast is about.",
      "incomplete",
      call = call
    )
  }
  list(
    size = rate_cohort_sizes(unname(size), "cohort", call = call),
    named_by = if (!is.null(unit_ids)) {
      "unit"
    } else if (!is.null(cohort_ids)) {
      "cohort"
    },
    ids = ids
  )
}

forecast_prediction <- function(rate, size, threshold, coverage) {
  cohort <- cohort_summary(rate, size, threshold, coverage)
  c(
    cohort,
    list(rate = rate_summary(rate, threshold, coverage)),
    if (!is.null(rate$draws)) {
      # The chance is an average over draws, so it has sampling error.
      each <- stats::pbinom(
        cohort$events_needed - 1,
        size,
        rate$draws,
        lower.tail = FALSE
      )
      list(
        draws = length(rate$draws),
        simulation_error = stats::sd(each) / sqrt(length(each))
      )
    }
  )
}

check_forecast_unseen <- function(
  x,
  source,
  cohort,
  call = rlang::caller_env()
) {
  if (is.null(cohort$ids)) {
    return(invisible())
  }
  known <- unlist(lapply(x$cohorts, function(a) {
    d <- a$data
    # What someone said they would do is not yet an outcome.
    if (
      d$evidence_kind == "behavioral_observation" &&
        identical(d$source, source) &&
        identical(d$layout, cohort$named_by)
    ) {
      d$rows[[1]][cohort_known(d)]
    }
  }))
  seen <- intersect(cohort$ids, known)
  if (length(seen)) {
    abort_suppose(
      c(
        "This record already holds results for part of the planned cohort.",
        "x" = "Already known: {.val {utils::head(seen, 5)}}.",
        "i" = "Results that exist cannot test a forecast."
      ),
      "exposure",
      call = call
    )
  }
}

check_forecast_replaced <- function(x, id, call = rlang::caller_env()) {
  old <- find_forecast(x, id, call = call)
  assessed <- vapply(
    x$forecast_assessments,
    `[[`,
    character(1),
    "commitment_id"
  )
  if (id %in% c(assessed, replaced_forecasts(x))) {
    abort_suppose(
      "A forecast that was already assessed or replaced cannot be replaced.",
      "revision",
      call = call
    )
  }
  if (utc_seconds(now_utc()) >= utc_seconds(old$horizon)) {
    abort_suppose(
      "The deadline of that forecast has passed, so assess it instead of replacing it.",
      "horizon",
      call = call
    )
  }
  if (any(vapply(x$cohorts, forecast_outcome_seen, logical(1), old))) {
    abort_suppose(
      c(
        "This record already holds results for the forecast you want to replace.",
        "i" = "Assess it after its deadline, {old$horizon}. You can still freeze another forecast without {.arg replaces}."
      ),
      "exposure",
      call = call
    )
  }
}

# Whether attached results tell something about the outcomes of a forecast.
forecast_outcome_seen <- function(entry, forecast) {
  d <- entry$data
  if (
    !identical(d$source, forecast$source) ||
      d$evidence_kind != "behavioral_observation"
  ) {
    return(FALSE)
  }
  known <- cohort_known(d)
  cohort <- forecast$cohort
  if (identical(d$layout, cohort$named_by)) {
    return(any(known & d$rows[[1]] %in% cohort$ids))
  }
  # Nothing says which rows are the cohort's. Those settled after the freeze may
  # be.
  frozen <- utc_seconds(forecast$created_at)
  at <- d$rows$observed_at
  undated <- at == "unknown"
  later <- rep(utc_seconds(d$created_at) > frozen, length(at))
  later[!undated] <- utc_seconds(at[!undated]) > frozen
  any(known & later)
}

replaced_forecasts <- function(x) {
  unlist(lapply(x$forecasts, `[[`, "replaces"))
}

find_forecast <- function(x, id, call = rlang::caller_env()) {
  found <- Filter(function(f) identical(f$id, id), x$forecasts)
  if (length(found) != 1L) {
    abort_suppose(
      "Choose the ID of a forecast in this record.",
      "commitment",
      call = call
    )
  }
  found[[1]]
}

#' Assess a forecast after its deadline
#'
#' Compares the frozen forecast with every result its source has provided for
#' assessment. It never changes the forecast, and it never fills in an outcome.
#' There are three possible results:
#'
#' * `completed`: every outcome is known, for the cohort that was forecast. The
#'   count is compared with the prediction interval and the threshold.
#' * `incomplete_coverage`: some outcomes are not known. The result gives exact
#'   bounds: the worst case if none of them happened, and the best case if all of
#'   them did. It says whether the comparison would come out the same either way.
#' * `population_shifted`: the results are not about the cohort that was forecast.
#'   The population, offer or protocol is written differently, results settled
#'   after the deadline or at an unknown time, or there are more people than
#'   planned. The numbers are kept but not compared, because a different cohort
#'   neither supports nor contradicts the forecast.
#'
#' If a shifted cohort also has unknown outcomes, the result is
#' `population_shifted` and still gives the bounds.
#'
#' Fewer people than planned count as unknown outcomes: the results do not say
#' what became of the rest. Someone who is known not to have acted by the deadline
#' is a known outcome of 0, settled at the deadline.
#' @section Results that cannot count:
#' Attach results with [record_cohorts()] first. They must be behavioral
#' observations with the role `assessment` and the exposure `unseen`, imported
#' after the forecast was frozen. Other results from the same source are listed
#' as excluded, with the reason. An outcome that was settled before the forecast
#' was frozen stops the assessment, because it could have been known.
#' @param x A local record.
#' @param commitment_id ID of the frozen forecast.
#' @param author Person reviewing the assessment.
#' @param reason What this assessment is for.
#' @return A record with a sealed `suppose_forecast_assessment` in
#'   `forecast_assessments`. Results that arrive later can be assessed again. The
#'   earlier assessment is kept.
#' @export
#' @seealso [commit_forecast()]
assess_forecast <- function(x, commitment_id, author, reason) {
  validate_record(x)
  for (arg in c("commitment_id", "author", "reason")) {
    check_text(get(arg), arg)
  }
  forecast <- find_forecast(x, commitment_id)
  if (commitment_id %in% replaced_forecasts(x)) {
    abort_suppose(
      "This forecast was replaced. Assess the one that replaced it.",
      "revision"
    )
  }
  assessed_at <- now_utc()
  if (utc_seconds(assessed_at) < utc_seconds(forecast$horizon)) {
    abort_suppose(
      "This forecast can be assessed after its deadline, {forecast$horizon}.",
      "horizon"
    )
  }
  considered <- Filter(
    function(a) identical(a$data$source, forecast$source),
    x$cohorts
  )
  result <- evaluate_forecast(forecast, considered, assessed_at)
  earlier <- Filter(
    function(a) identical(a$commitment_id, commitment_id),
    x$forecast_assessments
  )
  latest <- if (length(earlier)) utils::tail(earlier, 1)[[1]]
  if (
    !is.null(latest) &&
      identical(latest$considered_ids, result$considered_ids)
  ) {
    abort_suppose(
      "These results are already assessed. Attach new ones first.",
      "duplicate"
    )
  }
  assessment <- seal(
    c(
      result,
      list(author = author, reason = reason, supersedes = latest$id)
    ),
    "suppose_forecast_assessment"
  )
  x$forecast_assessments <- c(x$forecast_assessments, list(assessment))
  x$schema_version <- max(x$schema_version, 17L)
  validate_record(x)
  x
}

# Why results from the right source cannot count, or NULL if they can.
forecast_exclusion <- function(forecast, d) {
  if (d$evidence_kind != "behavioral_observation") {
    return("It holds what people said, not what they did.")
  }
  if (d$role != "assessment" || d$exposure != "unseen") {
    return(sprintf(
      "It was imported for %s, with the exposure %s.",
      d$role,
      d$exposure
    ))
  }
  if (utc_seconds(d$created_at) <= utc_seconds(forecast$created_at)) {
    return("It was imported before the forecast was frozen.")
  }
  if (
    !is.null(forecast$cohort$named_by) && d$layout != forecast$cohort$named_by
  ) {
    return(
      if (d$layout == "cohort") {
        "It holds totals, but the forecast names people or accounts."
      } else {
        "It holds single people or accounts, but the forecast names cohorts."
      }
    )
  }
  NULL
}

evaluate_forecast <- function(
  forecast,
  considered,
  assessed_at,
  call = rlang::caller_env()
) {
  if (!length(considered)) {
    abort_suppose(
      "Attach results from {.val {forecast$source}} with {.fn record_cohorts} first.",
      "incomplete",
      call = call
    )
  }
  reasons <- lapply(considered, function(a) {
    forecast_exclusion(forecast, a$data)
  })
  excluded <- !vapply(reasons, is.null, logical(1))
  if (all(excluded)) {
    said <- vapply(
      considered,
      function(a) a$data$evidence_kind != "behavioral_observation",
      logical(1)
    )
    why <- unique(unlist(reasons))
    abort_suppose(
      c(
        "None of the results from {.val {forecast$source}} can test this forecast.",
        stats::setNames(why, rep("x", length(why))),
        "i" = "Import behavioral observations with the role {.val assessment} and the exposure {.val unseen}."
      ),
      if (all(said)) "evidence_kind" else "exposure",
      call = call
    )
  }
  used <- lapply(considered[!excluded], `[[`, "data")
  if (length(unique(vapply(used, `[[`, character(1), "layout"))) > 1L) {
    abort_suppose(
      "The source provided both totals and single units, which would count people twice.",
      "duplicate",
      call = call
    )
  }
  rows <- forecast_rows(forecast, used, call)
  counted <- rows[rows$designated, ]
  check_forecast_times(forecast, counted, assessed_at, call)

  size <- forecast$cohort$size
  resolved <- sum(counted$trials)
  events <- sum(counted$events)
  waiting <- sum(counted$missing)
  # People who are planned but do not appear are unresolved too.
  unresolved <- max(size - resolved, waiting)
  total <- resolved + unresolved
  worst <- events
  best <- events + unresolved
  changes <- forecast_changes(forecast, counted, resolved + waiting)
  status <- if (length(changes)) {
    "population_shifted"
  } else if (unresolved > 0) {
    "incomplete_coverage"
  } else {
    "completed"
  }
  p <- forecast$prediction
  list(
    commitment_id = forecast$id,
    status = status,
    observed = list(
      events = events,
      resolved = resolved,
      unresolved = unresolved,
      rate = if (resolved > 0) events / resolved
    ),
    bounds = list(
      worst = list(events = worst, rate = worst / total),
      best = list(events = best, rate = best / total)
    ),
    comparison = if (status != "population_shifted") {
      list(
        interval = if (worst >= p$lower && best <= p$upper) {
          "inside"
        } else if (best < p$lower || worst > p$upper) {
          "outside"
        } else {
          "not_settled"
        },
        threshold = if (worst >= p$events_needed) {
          "reached"
        } else if (best < p$events_needed) {
          "not_reached"
        } else {
          "not_settled"
        }
      )
    },
    changes = changes,
    considered_ids = vapply(considered, `[[`, character(1), "id"),
    excluded = unname(Map(
      function(a, reason) list(id = a$id, reason = reason),
      considered[excluded],
      reasons[excluded]
    )),
    other_rows = sum(!rows$designated),
    interpretation = switch(
      status,
      completed = "This compares one cohort with the frozen forecast. It does not show whether the claim is true.",
      incomplete_coverage = "Unknown outcomes are not counted as 0 or 1. The bounds hold whatever they turn out to be.",
      population_shifted = "These results are not about the cohort that was forecast. They neither support nor contradict the forecast."
    ),
    assessed_at = assessed_at
  )
}

# One line for each cohort or unit that still counts, once late results have
# replaced missing ones.
forecast_rows <- function(forecast, used, call) {
  settled <- settle_cohorts(
    used,
    "The same result was attached more than once.",
    call = call
  )
  do.call(
    rbind,
    lapply(settled, function(o) {
      rows <- o$rows
      known <- cohort_known(o)
      n <- length(known)
      unit <- o$layout == "unit"
      data.frame(
        designated = if (is.null(forecast$cohort$ids)) {
          rep(TRUE, n)
        } else {
          rows[[1]] %in% forecast$cohort$ids
        },
        offer = rows$offer,
        eligible_population = rows$eligible_population,
        protocol = rep(o$protocol, n),
        observed_at = rows$observed_at,
        events = ifelse(known, if (unit) rows$outcome else rows$events, 0),
        trials = ifelse(known, if (unit) 1 else rows$trials, 0),
        missing = ifelse(known, 0, if (unit) 1 else rows$trials)
      )
    })
  )
}

check_forecast_times <- function(forecast, rows, assessed_at, call) {
  known <- rows$trials > 0 & rows$observed_at != "unknown"
  at <- utc_seconds(rows$observed_at[known])
  early <- sum(at <= utc_seconds(forecast$created_at))
  if (early) {
    abort_suppose(
      c(
        "{early} result{?s} {?was/were} settled before the forecast was frozen, so {?it/they} cannot test it.",
        "i" = "Freeze a new forecast for outcomes that do not exist yet."
      ),
      "exposure",
      call = call
    )
  }
  if (any(at > utc_seconds(assessed_at))) {
    abort_suppose(
      "Some results are dated in the future. Check {.field observed_at}.",
      "time",
      call = call
    )
  }
}

# How the results differ from the cohort that was forecast.
forecast_changes <- function(forecast, rows, people) {
  change <- function(condition, committed, observed) {
    list(condition = condition, committed = committed, observed = observed)
  }
  wording <- lapply(
    c("eligible_population", "offer", "protocol"),
    function(field) {
      other <- setdiff(rows[[field]], forecast[[field]])
      if (length(other)) {
        change(field, forecast[[field]], utils::head(other, 20L))
      }
    }
  )
  known <- rows[rows$trials > 0, ]
  undated <- known$observed_at == "unknown"
  late <- sum(
    utc_seconds(known$observed_at[!undated]) > utc_seconds(forecast$horizon)
  )
  timing <- c(
    if (late) paste(format_count(late), "settled after the deadline"),
    if (any(undated)) {
      paste(format_count(sum(undated)), "settled at an unknown time")
    }
  )
  size <- forecast$cohort$size
  Filter(
    length,
    c(
      wording,
      list(
        if (length(timing)) change("horizon", forecast$horizon, timing),
        if (people > size) {
          change("cohort_size", format_count(size), format_count(people))
        }
      )
    )
  )
}

validate_forecasts <- function(x) {
  if (is.null(x$forecasts) && is.null(x$forecast_assessments)) {
    return(invisible(x))
  }
  if (
    x$schema_version < 17L ||
      !is.list(x$forecasts) ||
      !(is.null(x$forecast_assessments) || is.list(x$forecast_assessments))
  ) {
    abort_suppose("Invalid forecast collection.", "record")
  }
  seen <- character()
  for (f in x$forecasts) {
    check_forecast(x, f, seen)
    seen <- c(seen, f$id)
  }
  replaced <- replaced_forecasts(x)
  assessed <- vapply(
    x$forecast_assessments,
    `[[`,
    character(1),
    "commitment_id"
  )
  if (anyDuplicated(replaced) || any(assessed %in% replaced)) {
    abort_suppose(
      "A forecast was replaced twice, or both replaced and assessed.",
      "revision"
    )
  }
  latest <- list()
  for (a in x$forecast_assessments) {
    check_seal(a, "suppose_forecast_assessment")
    check_text(a$author, "assessment author")
    check_text(a$reason, "assessment reason")
    forecast <- find_forecast(x, a$commitment_id)
    considered <- Filter(function(e) e$id %in% a$considered_ids, x$cohorts)
    if (
      !identical(a$supersedes, latest[[forecast$id]]) ||
        utc_seconds(a$assessed_at, "assessment time") <
          utc_seconds(forecast$horizon) ||
        length(considered) != length(a$considered_ids)
    ) {
      abort_suppose(
        "A forecast assessment disagrees with the record.",
        "revision"
      )
    }
    rebuilt <- evaluate_forecast(forecast, considered, a$assessed_at)
    if (!same_as_saved(a[names(rebuilt)], rebuilt)) {
      abort_suppose(
        "A saved forecast assessment does not match its results.",
        "record"
      )
    }
    latest[[forecast$id]] <- a$id
  }
  invisible(x)
}

check_forecast <- function(x, f, seen) {
  check_seal(f, "suppose_forecast")
  for (field in c(
    "eligible_population",
    "offer",
    "source",
    "protocol",
    "author",
    "reason"
  )) {
    check_text(f[[field]], field)
  }
  check_forecast_draft(f$form_draft, "forecast")
  check_count(f$revision, "forecast revision", upper = length(x$revisions))
  if (
    !identical(f$record_id, x$record_id) ||
      !identical(x$revisions[[f$revision]]$claim$id, f$claim_id) ||
      f$id %in% seen ||
      !all(f$replaces %in% seen) ||
      utc_seconds(f$horizon, "horizon") <=
        utc_seconds(f$created_at, "commitment time") ||
      !isTRUE(f$independent) ||
      !isTRUE(f$outcomes_unseen) ||
      !identical(f$rule$method, forecast_method)
  ) {
    abort_suppose("A frozen forecast disagrees with the record.", "revision")
  }
  basis <- forecast_basis(
    x,
    f$claim_id,
    f$basis$id,
    f$offer,
    f$basis$scenario
  )
  cohort <- forecast_cohort(
    f$cohort$size,
    if (identical(f$cohort$named_by, "unit")) f$cohort$ids,
    if (identical(f$cohort$named_by, "cohort")) f$cohort$ids
  )
  prediction <- forecast_prediction(
    basis$rate,
    cohort$size,
    f$rule$threshold,
    f$rule$coverage
  )
  if (
    !same_as_saved(
      f[c("basis", "cohort", "prediction")],
      list(basis = basis$reference, cohort = cohort, prediction = prediction)
    )
  ) {
    abort_suppose(
      "A frozen prediction does not match what it was based on.",
      "record"
    )
  }
}

forecast_inventory <- function(x) {
  lapply(x$forecasts, function(f) {
    results <- Filter(
      function(a) identical(a$commitment_id, f$id),
      x$forecast_assessments
    )
    # A long list of IDs says no more than their number.
    f$cohort$ids <- NULL
    list(
      forecast = plain(f),
      assessments = length(results),
      latest_assessment = if (length(results)) {
        plain(utils::tail(results, 1)[[1]])
      }
    )
  })
}

forecast_status_text <- function(a) {
  o <- a$observed
  counts <- paste(format_count(o$events), "of", format_count(o$resolved))
  if (o$unresolved > 0) {
    counts <- paste0(
      counts,
      " known outcomes, ",
      format_count(o$unresolved),
      " not known"
    )
  }
  label <- switch(
    a$status,
    completed = "Complete",
    incomplete_coverage = "Incomplete",
    population_shifted = "Not the cohort that was forecast"
  )
  paste0(label, ": ", counts)
}

# What the comparison says, or NULL when the cohort is not compared.
forecast_verdict_text <- function(a) {
  if (is.null(a$comparison)) {
    return(NULL)
  }
  interval <- switch(
    a$comparison$interval,
    inside = "Inside the prediction interval",
    outside = "Outside the prediction interval",
    not_settled = "The unknown outcomes decide whether it is inside the prediction interval"
  )
  if (all(unlist(a$comparison) == "not_settled")) {
    return(
      "The unknown outcomes decide whether it is inside the prediction interval, and whether the threshold is reached."
    )
  }
  threshold <- switch(
    a$comparison$threshold,
    reached = "The threshold was reached",
    not_reached = "The threshold was not reached",
    not_settled = "The unknown outcomes decide whether the threshold is reached"
  )
  paste0(interval, ". ", threshold, ".")
}

# One line for each way the cohort differs from the one that was forecast.
forecast_change_text <- function(a) {
  vapply(
    a$changes,
    function(change) {
      sprintf(
        "%s: forecast for %s; results say %s",
        switch(
          change$condition,
          eligible_population = "Population",
          offer = "Offer",
          protocol = "Protocol",
          horizon = "Deadline",
          cohort_size = "Cohort size"
        ),
        change$committed,
        paste(change$observed, collapse = "; ")
      )
    },
    character(1)
  )
}

#' @export
print.suppose_forecast <- function(x, ...) {
  check_seal(x, "suppose_forecast")
  p <- x$prediction
  cli::cli_h2("Frozen forecast")
  cli::cli_text(
    "{x$offer}, for {format_count(x$cohort$size)} from: {x$eligible_population}"
  )
  cli::cli_text("Frozen {x$created_at}. Deadline {x$horizon}.")
  if (x$basis$kind == "model_world") {
    at <- paste(
      names(x$basis$conditions),
      unlist(x$basis$conditions),
      sep = " = ",
      collapse = ", "
    )
    cli::cli_text("Based on the model {x$basis$title}, at {at}.")
  } else {
    cli::cli_text("Based on the {x$basis$kind} {substr(x$basis$id, 1, 12)}.")
  }
  cli::cli_text(
    "{format_rate(x$rule$coverage)} prediction interval: {format_count(p$lower)} to {format_count(p$upper)} events, median {format_count(p$median)}."
  )
  cli::cli_text(
    "Chance of at least {format_count(p$events_needed)}, the fewest that reach {format_rate(x$rule$threshold)}: {format_chance(p$probability_at_least)}."
  )
  cli::cli_text("Results will come from {x$source}.")
  invisible(x)
}

#' @export
print.suppose_forecast_assessment <- function(x, ...) {
  check_seal(x, "suppose_forecast_assessment")
  cli::cli_h2("Forecast assessment")
  cli::cli_text("{forecast_status_text(x)}.")
  if (x$observed$unresolved > 0) {
    cli::cli_text(
      "Worst case {format_count(x$bounds$worst$events)} events ({format_rate(x$bounds$worst$rate)}), best case {format_count(x$bounds$best$events)} ({format_rate(x$bounds$best$rate)})."
    )
  }
  verdict <- forecast_verdict_text(x)
  if (!is.null(verdict)) {
    cli::cli_text("{verdict}")
  }
  for (change in forecast_change_text(x)) {
    cli::cli_text("{change}.")
  }
  for (item in x$excluded) {
    cli::cli_text("Left out {substr(item$id, 1, 12)}: {item$reason}")
  }
  cli::cli_text("{x$interpretation}")
  invisible(x)
}
