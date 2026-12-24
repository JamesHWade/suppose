# Results from groups of people or accounts, as totals for each cohort or as one
# row for each unit. Unlike measurements, they need no batch or specimen.

cohort_columns <- list(
  cohort = c(
    "cohort_id",
    "events",
    "trials",
    "eligible_population",
    "offer",
    "observed_at"
  ),
  unit = c(
    "unit_id",
    "outcome",
    "eligible_population",
    "offer",
    "observed_at"
  )
)

#' Import what a cohort did, or said it would do
#'
#' Accepts a data frame or CSV file in one of two layouts, with exactly these
#' columns:
#'
#' * One row for each cohort: `cohort_id`, `events`, `trials`,
#'   `eligible_population`, `offer` and `observed_at`. `events` counts how many
#'   of the `trials` did it. Leave `events` missing while a cohort's result is
#'   not known.
#' * One row for each person or account: `unit_id`, `outcome`,
#'   `eligible_population`, `offer` and `observed_at`. `outcome` is 1, 0, or
#'   missing while it is not known.
#'
#' `eligible_population` says who could have taken the offer, such as "Accounts
#' on the legacy plan", and `offer` says what they were offered. Times use UTC
#' ISO 8601, for example `2026-09-08T12:00:00Z`, or `unknown`.
#'
#' `observed_at` is when the outcome was settled, not when the file was made.
#'
#' Missing results are kept and listed. They are never counted as 0. Once such a
#' result is known, import the same ID again, and it replaces the missing one.
#' @section What people did and what they said:
#' `evidence_kind = "behavioral_observation"` is for what people actually did.
#' `"interview_or_survey"` is for what they said, including "I would buy this".
#' Interviews can shape a belief, so they are kept with the record, but only for
#' `exploration`. They can never update a rate or test a claim about behavior.
#' @param data A data frame or path to a CSV file.
#' @param source Stable source identifier, such as a dataset URI.
#' @param protocol How the results were collected.
#' @param author Person declaring provenance and evidence exposure.
#' @param evidence_kind `"behavioral_observation"` or `"interview_or_survey"`.
#' @param role Intended use: `exploration`, `update`, or `assessment`.
#' @param exposure Prior exposure: `unknown`, `unseen`, `explored`, or `prior`
#'   (already used to form the belief). Updating needs `unseen` or `explored`,
#'   and assessment needs `unseen`.
#' @return A sealed `suppose_cohorts` object with the original columns, the total
#'   for each offer, and the IDs of missing results.
#' @seealso [record_cohorts()] to attach the results to a record, and
#'   [update_rate()] to learn from them.
#' @export
#' @examples
#' import_cohorts(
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
import_cohorts <- function(
  data,
  source,
  protocol,
  author,
  evidence_kind,
  role,
  exposure
) {
  for (arg in c("source", "protocol", "author")) {
    check_text(get(arg), arg)
  }
  evidence_kind <- rlang::arg_match(
    evidence_kind,
    c("behavioral_observation", "interview_or_survey")
  )
  role <- rlang::arg_match(role, c("exploration", "update", "assessment"))
  exposure <- rlang::arg_match(
    exposure,
    c("unknown", "unseen", "explored", "prior")
  )
  if (evidence_kind == "interview_or_survey" && role != "exploration") {
    abort_suppose(
      c(
        "Interviews and surveys can only be used for exploration.",
        "i" = "What people say they would do is not an observation of what they did."
      ),
      "evidence_kind"
    )
  }
  check_evidence_use(role, exposure)
  file_hash <- NULL
  if (is.character(data) && length(data) == 1L && !is.na(data)) {
    file_hash <- digest_file(data)
    data <- read_evidence_csv(data, c("events", "trials", "outcome"))
  }
  layout <- if (is.data.frame(data) && !anyDuplicated(names(data))) {
    names(Filter(function(v) setequal(names(data), v), cohort_columns))
  }
  if (!length(layout) || nrow(data) < 1L || nrow(data) > 100000L) {
    abort_suppose(
      c(
        "Supply 1 to 100000 rows in one of these layouts:",
        "*" = "One row for each cohort, with exactly {.field {cohort_columns$cohort}}.",
        "*" = "One row for each person or account, with exactly {.field {cohort_columns$unit}}."
      )
    )
  }
  numbers <- intersect(c("events", "trials", "outcome"), names(data))
  for (field in setdiff(names(data), numbers)) {
    check_strings(data[[field]], field)
  }
  for (field in numbers) {
    # A column of only missing values is logical.
    if (is.logical(data[[field]])) {
      data[[field]] <- as.numeric(data[[field]])
    }
  }
  if (layout == "cohort") {
    check_cohort_counts(data$events, data$trials)
  } else if (!is.numeric(data$outcome) || !all(data$outcome %in% c(0, 1, NA))) {
    abort_suppose(
      "{.field outcome} must be 1 if the person did it, 0 if not, or NA while it is not known."
    )
  }
  id <- paste0(layout, "_id")
  if (anyDuplicated(data[[id]])) {
    abort_suppose(
      "Each {.field {id}} must be unique within a source.",
      "duplicate"
    )
  }
  check_observed_at(data$observed_at)
  rows <- lapply(as.list(data)[cohort_columns[[layout]]], unname)
  result <- if (layout == "cohort") rows$events else rows$outcome
  seal(
    list(
      source = source,
      protocol = protocol,
      author = author,
      evidence_kind = evidence_kind,
      role = role,
      exposure = exposure,
      layout = layout,
      file_hash = file_hash,
      rows = rows,
      totals = cohort_offer_totals(layout, rows),
      missing_ids = rows[[id]][is.na(result)],
      created_at = now_utc()
    ),
    "suppose_cohorts"
  )
}

check_cohort_counts <- function(events, trials, call = rlang::caller_env()) {
  whole <- function(x) is.finite(x) & x >= 0 & x == floor(x)
  if (
    !is.numeric(events) ||
      !is.numeric(trials) ||
      !all(whole(trials)) ||
      any(is.nan(events)) ||
      !all(whole(events[!is.na(events)]))
  ) {
    abort_suppose(
      "{.field events} and {.field trials} must be whole numbers. Only {.field events} may be missing.",
      call = call
    )
  }
  if (any(events > trials, na.rm = TRUE)) {
    abort_suppose(
      "A cohort cannot have more {.field events} than {.field trials}.",
      call = call
    )
  }
}

# One line for each cohort, or for each offer and population when the rows are
# people. `missing` counts people whose outcome is not known.
cohort_groups <- function(layout, rows) {
  if (layout == "cohort") {
    known <- !is.na(rows$events)
    return(data.frame(
      offer = rows$offer,
      population = rows$eligible_population,
      events = ifelse(known, rows$events, 0),
      trials = ifelse(known, rows$trials, 0),
      missing = ifelse(known, 0, rows$trials)
    ))
  }
  key <- paste(
    match(rows$offer, unique(rows$offer)),
    match(rows$eligible_population, unique(rows$eligible_population))
  )
  first <- !duplicated(key)
  count <- function(x) as.numeric(tapply(x, factor(key, unique(key)), sum))
  known <- !is.na(rows$outcome)
  data.frame(
    offer = rows$offer[first],
    population = rows$eligible_population[first],
    events = count(ifelse(known, rows$outcome, 0)),
    trials = count(known),
    missing = count(!known)
  )
}

cohort_offer_totals <- function(layout, rows) {
  groups <- cohort_groups(layout, rows)
  lapply(unique(groups$offer), function(offer) {
    mine <- groups[groups$offer == offer, ]
    list(
      offer = offer,
      events = sum(mine$events),
      trials = sum(mine$trials),
      missing = sum(mine$missing)
    )
  })
}

#' Attach cohort results to the current claim
#'
#' Keeps the results with the exact claim they were gathered for. Earlier
#' revisions are unchanged. A cohort or unit whose result is already attached from
#' the same source is refused, even under another role, so it cannot be counted
#' twice. One that was attached without a result can be attached again with it.
#' @param x A local record.
#' @param cohorts An object from [import_cohorts()].
#' @param reason Why these results belong with this claim.
#' @return A schema-16 record with the results in a separate collection.
#' @export
record_cohorts <- function(x, cohorts, reason) {
  validate_record(x)
  validate_cohorts(cohorts)
  check_text(reason, "reason")
  index <- length(x$revisions)
  attachment <- seal(
    list(
      data = cohorts,
      claim_id = x$revisions[[index]]$claim$id,
      revision = index,
      reason = reason,
      created_at = now_utc()
    ),
    "suppose_cohort_evidence"
  )
  x$cohorts <- c(x$cohorts, list(attachment))
  x$schema_version <- max(x$schema_version, 16L)
  validate_record(x)
  x
}

validate_cohorts <- function(x, call = rlang::caller_env()) {
  check_seal(x, "suppose_cohorts")
  columns <- if (rlang::is_string(x$layout, names(cohort_columns))) {
    cohort_columns[[x$layout]]
  }
  if (
    is.null(columns) ||
      !is.list(x$rows) ||
      !identical(names(x$rows), columns) ||
      length(unique(lengths(x$rows))) != 1L
  ) {
    abort_suppose("Malformed cohort results.", "record", call = call)
  }
  rebuilt <- import_cohorts(
    as.data.frame(x$rows, stringsAsFactors = FALSE),
    source = x$source,
    protocol = x$protocol,
    author = x$author,
    evidence_kind = x$evidence_kind,
    role = x$role,
    exposure = x$exposure
  )
  for (field in c("rows", "totals", "missing_ids")) {
    if (!identical(json_data(x[[field]]), json_data(rebuilt[[field]]))) {
      abort_suppose(
        "Cohort totals disagree with the retained rows.",
        "record",
        call = call
      )
    }
  }
  invisible(x)
}

# What someone said and what they did are two results, even with the same ID.
cohort_keys <- function(x) {
  id <- x$rows[[paste0(x$layout, "_id")]]
  paste(object_id(list(x$source, x$layout, x$evidence_kind)), id)
}

cohort_known <- function(x) {
  !is.na(if (x$layout == "cohort") x$rows$events else x$rows$outcome)
}

# Takes the results in the order they were attached. A result that is known may
# not appear again. A row without one gives way to a later row with the same ID.
# Returns the rows of each result that still count.
settle_cohorts <- function(cohorts, message, call = rlang::caller_env()) {
  known <- character()
  for (o in cohorts) {
    keys <- cohort_keys(o)
    if (any(keys %in% known)) {
      abort_suppose(message, "duplicate", call = call)
    }
    known <- c(known, keys[cohort_known(o)])
  }
  later <- character()
  for (i in rev(seq_along(cohorts))) {
    o <- cohorts[[i]]
    keys <- cohort_keys(o)
    keep <- !keys %in% later
    later <- c(later, keys)
    cohorts[[i]]$rows <- lapply(o$rows, `[`, keep)
  }
  cohorts
}

validate_cohort_evidence <- function(x) {
  if (is.null(x$cohorts)) {
    return(invisible(x))
  }
  if (x$schema_version < 16L || !is.list(x$cohorts)) {
    abort_suppose("Invalid cohort collection.", "record")
  }
  for (a in x$cohorts) {
    check_seal(a, "suppose_cohort_evidence")
    validate_cohorts(a$data)
    check_text(a$reason, "cohort reason")
    check_count(a$revision, "cohort revision", upper = length(x$revisions))
    if (!identical(x$revisions[[a$revision]]$claim$id, a$claim_id)) {
      abort_suppose("Cohort results reference a different claim.", "revision")
    }
  }
  settle_cohorts(
    lapply(x$cohorts, `[[`, "data"),
    "Some of these results are already attached from the same source. Attaching them again would count them twice."
  )
  invisible(x)
}

cohort_inventory <- function(x) {
  lapply(x$cohorts, function(a) {
    d <- a$data
    list(
      id = d$id,
      revision = a$revision,
      claim_id = a$claim_id,
      source = d$source,
      protocol = d$protocol,
      evidence_kind = d$evidence_kind,
      role = d$role,
      exposure = d$exposure,
      rows_are = if (d$layout == "cohort") "cohorts" else "people or accounts",
      rows = length(d$rows[[1]]),
      totals = d$totals,
      rows_without_a_result = length(d$missing_ids),
      eligible_populations = utils::head(
        unique(d$rows$eligible_population),
        20L
      ),
      note = if (d$evidence_kind == "interview_or_survey") {
        "What people said, kept for exploration. It cannot update a rate or test a claim about behavior."
      } else {
        "What people did. Attaching results fits nothing; see rates for updates."
      }
    )
  })
}

#' @export
print.suppose_cohorts <- function(x, ...) {
  validate_cohorts(x)
  said <- x$evidence_kind == "interview_or_survey"
  cli::cli_h2("Cohort results")
  cli::cli_text(
    "{cohort_row_count(x)} from {x$source}. {if (said) 'What people said, not what they did.' else 'What people did.'}"
  )
  for (total in x$totals) {
    cli::cli_text(
      "{total$offer}: {format_count(total$events)} of {format_count(total$trials)}{if (total$missing > 0) paste0('; ', format_count(total$missing), ' not known yet') else ''}."
    )
  }
  cli::cli_text("Use: {x$role}. Prior exposure: {x$exposure}.")
  invisible(x)
}

cohort_row_count <- function(x) {
  n <- length(x$rows[[1]])
  name <- if (x$layout == "cohort") {
    c("cohort", "cohorts")
  } else {
    c("person or account", "people or accounts")
  }
  paste(format_count(n), name[[if (n == 1L) 1L else 2L]])
}
