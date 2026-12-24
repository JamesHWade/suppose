# What the forms of the rate drawer hold, and what each would add to the record.
# These functions know nothing about Shiny. Percentages are typed as such: 20
# means 20%. A blank number is NULL.

forecast_form_defaults <- function(record, step) {
  claim <- utils::tail(record$revisions, 1)[[1]]$claim
  known <- c("belief", "scenario", "learn")
  if (!rlang::is_string(step, known)) {
    abort_suppose("{.arg step} must be one of {.val {known}}.")
  }
  threshold <- claim$threshold
  is_rate <- !is.null(threshold) && threshold > 0 && threshold < 1
  basis <- names(rate_basis_choices(
    record,
    if (step == "learn") "belief" else c("belief", "update")
  ))
  switch(
    step,
    belief = list(
      offer = "",
      lower_percent = NULL,
      upper_percent = NULL,
      probability_percent = 90,
      answer = "",
      second_offer = "",
      second_lower_percent = NULL,
      second_upper_percent = NULL,
      second_answer = "",
      observed = "",
      threshold_percent = if (is_rate) signif(100 * threshold, 12),
      cohort_size = 100,
      reason = ""
    ),
    scenario = list(
      basis_id = utils::tail(basis, 1),
      offer = "",
      label = "",
      conditions = "",
      assumed_percent = NULL,
      cohort_size = 100,
      reason = ""
    ),
    learn = list(
      basis_id = utils::tail(basis, 1),
      cohort_ids = character(),
      independent = FALSE,
      reason = ""
    )
  )
}

# What a form would add to the record. Returns the new record, the plot that
# explains it, and lines to read beside the plot.
forecast_form_build <- function(record, step, values, author) {
  if (is.null(record)) {
    abort_suppose(
      "First keep an interpretation that says what you would observe.",
      "incomplete"
    )
  }
  switch(
    step,
    belief = build_rate_belief(record, values, author),
    scenario = build_rate_scenario(record, values, author),
    results = build_cohort_results(record, values, author),
    learn = build_rate_update(record, values, author)
  )
}

build_rate_belief <- function(record, v, author) {
  form_need(v$offer, "Say what people are offered.")
  form_need(v$answer, "Write your answer in your own words.")
  form_need(v$reason, "Say why you expect this.")
  if (nzchar(v$second_offer %||% "")) {
    form_need(
      v$second_answer,
      "Write your answer about the second offer in your own words."
    )
  }
  judge <- function(prefix) {
    field <- function(name) v[[paste0(prefix, name)]]
    limits <- c(field("lower_percent"), field("upper_percent"))
    if (length(limits) == 1L) {
      abort_suppose(
        "Give both ends of the range, or leave both blank to keep your answer in words.",
        "judgment"
      )
    }
    level <- v$probability_percent
    if (length(limits)) {
      check_percent(limits, "Each end of the range")
      if (limits[1] >= limits[2]) {
        abort_suppose("The lowest rate must be below the highest.", "judgment")
      }
      if (!is.null(level)) check_percent(level, "The probability")
    }
    rate_judgment(
      field("offer"),
      values = if (length(limits)) limits / 100,
      probabilities = if (length(limits) && !is.null(level)) {
        c(100 - level, 100 + level) / 200
      },
      author = author,
      answer = field("answer"),
      observed = form_lines(v$observed)
    )
  }
  judgments <- list(
    judge(""),
    if (nzchar(v$second_offer %||% "")) judge("second_")
  )
  judgments <- Filter(Negate(is.null), judgments)
  if (any(lengths(lapply(judgments, `[[`, "issues")) > 0)) {
    for (j in judgments) {
      record <- record_rate(record, j, author, v$reason, reviewed = TRUE)
    }
    return(list(
      record = record,
      plot = NULL,
      lines = c(
        "Your answer is kept in your words. It is not fitted, because it does not say how likely the range is.",
        "Give a range and a probability to turn it into a belief."
      )
    ))
  }
  claim <- utils::tail(record$revisions, 1)[[1]]$claim
  threshold <- v$threshold_percent
  if (is.null(threshold)) {
    abort_suppose("Say which rate matters to you, in percent.", "incomplete")
  }
  check_percent(threshold, "The rate that matters")
  changed <- !isTRUE(all.equal(claim$threshold, threshold / 100))
  if (changed) {
    claim <- revise_claim(
      claim,
      author,
      "State the rate that matters",
      threshold = threshold / 100
    )
    record <- record_revision(
      record,
      claim,
      reason = "State the rate that matters"
    )
  }
  prior <- rate_prior(claim, judgments)
  list(
    record = record_rate(record, prior, author, v$reason, reviewed = TRUE),
    plot = plot_rate(predict_rate(prior, v$cohort_size)),
    lines = c(
      vapply(
        prior$offers,
        function(o) {
          sprintf(
            "%s: as certain as about %s earlier outcomes would make you.",
            o$offer,
            format_count(signif(o$worth_outcomes, 2))
          )
        },
        character(1)
      ),
      unlist(prior$notes),
      if (changed) {
        "Keeping it also starts a new revision of the claim, with this rate as its threshold. Beliefs and results about the earlier wording stay with that wording."
      }
    )
  )
}

build_rate_scenario <- function(record, v, author) {
  basis <- find_rate_basis(record, v$basis_id)
  form_need(v$label, "Name the scenario.")
  form_need(v$cohort_size, "Say how many are offered it.")
  form_need(v$reason, "Say why you want to look at this scenario.")
  if (!is.null(v$assumed_percent)) {
    check_number(v$assumed_percent, "assumed_percent", 0, 100)
  }
  scenario <- rate_scenario(
    basis,
    v$label,
    v$cohort_size,
    offer = if (nzchar(v$offer %||% "")) v$offer,
    conditions = form_conditions(v$conditions),
    assumed_rate = if (!is.null(v$assumed_percent)) v$assumed_percent / 100
  )
  list(
    record = record_rate(record, scenario, author, v$reason, reviewed = TRUE),
    plot = plot_rate(scenario),
    lines = unlist(scenario$statement)
  )
}

build_cohort_results <- function(record, v, author) {
  if (is.null(v$path)) {
    abort_suppose("Choose a CSV file first.", "incomplete")
  }
  form_need(v$source, "Say where the results come from.")
  form_need(v$protocol, "Say how the results were collected.")
  form_need(v$reason, "Say why you attach these results.")
  results <- import_cohorts(
    v$path,
    source = v$source,
    protocol = v$protocol,
    author = author,
    evidence_kind = v$evidence_kind,
    role = v$role,
    exposure = v$exposure
  )
  list(
    record = record_cohorts(record, results, v$reason),
    plot = NULL,
    lines = cohort_result_lines(results)
  )
}

build_rate_update <- function(record, v, author) {
  belief <- find_rate_basis(record, v$basis_id, "belief")
  form_need(v$cohort_ids, "Choose the results to learn from.")
  if (!isTRUE(v$independent)) {
    abort_suppose(
      "Confirm that people decided independently of each other. If they did not, this update would be too certain.",
      "independence"
    )
  }
  form_need(v$reason, "Say why you want to learn from these results.")
  chosen <- Filter(function(a) a$data$id %in% v$cohort_ids, record$cohorts)
  if (length(chosen) != length(v$cohort_ids)) {
    abort_suppose("These results are no longer in the record.", "stale")
  }
  updated <- update_rate(
    belief,
    lapply(chosen, `[[`, "data"),
    independent = v$independent
  )
  list(
    record = record_rate(record, updated, author, v$reason, reviewed = TRUE),
    plot = plot_rate(updated),
    lines = rate_update_lines(updated)
  )
}

cohort_result_lines <- function(x) {
  c(
    paste0(
      cohort_row_count(x),
      ". ",
      if (x$evidence_kind == "interview_or_survey") {
        "This is what people said, not what they did. It can shape a belief, but never update one or test a forecast."
      } else {
        "This is what people did."
      }
    ),
    vapply(
      x$totals,
      function(t) {
        paste0(
          t$offer,
          ": ",
          format_count(t$events),
          " of ",
          format_count(t$trials),
          if (t$missing > 0) {
            paste0("; ", format_count(t$missing), " not known yet")
          },
          "."
        )
      },
      character(1)
    )
  )
}

# Beliefs and updates about the current claim, as labels named by their IDs.
rate_basis_choices <- function(record, kinds = c("belief", "update")) {
  if (is.null(record)) {
    return(character())
  }
  current <- utils::tail(record$revisions, 1)[[1]]$claim$id
  entries <- Filter(
    function(e) {
      e$kind %in% kinds && identical(rate_basis(e$result)$claim_id, current)
    },
    record$rates
  )
  stats::setNames(
    vapply(
      entries,
      function(e) {
        paste0(
          if (e$kind == "belief") "Belief: " else "Update: ",
          e$reason
        )
      },
      character(1)
    ),
    vapply(entries, function(e) e$result$id, character(1))
  )
}

find_rate_basis <- function(
  record,
  id,
  kinds = c("belief", "update"),
  call = rlang::caller_env()
) {
  if (!rlang::is_string(id, names(rate_basis_choices(record, kinds)))) {
    abort_suppose(
      "Keep a belief about the current claim first, then choose it here.",
      "incomplete",
      call = call
    )
  }
  Filter(function(e) identical(e$result$id, id), record$rates)[[1]]$result
}

form_need <- function(value, message, call = rlang::caller_env()) {
  if (!length(value) || (is.character(value) && !any(nzchar(trimws(value))))) {
    abort_suppose(message, "incomplete", call = call)
  }
}

check_percent <- function(x, what, call = rlang::caller_env()) {
  if (
    !is.numeric(x) || anyNA(x) || !all(is.finite(x)) || any(x <= 0 | x >= 100)
  ) {
    abort_suppose(
      "{what} must be a percentage between 0 and 100, such as 20.",
      "rate",
      call = call
    )
  }
}

form_lines <- function(text) {
  lines <- trimws(strsplit(text %||% "", "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines)) lines
}

# One condition per line, as in "price = $6,500".
form_conditions <- function(text, call = rlang::caller_env()) {
  lines <- form_lines(text)
  if (is.null(lines)) {
    return(NULL)
  }
  parts <- regmatches(lines, regexpr("=", lines, fixed = TRUE), invert = TRUE)
  if (any(lengths(parts) != 2L)) {
    abort_suppose(
      "Write one condition per line, as in {.val price = $6,500}.",
      call = call
    )
  }
  stats::setNames(
    trimws(vapply(parts, `[[`, character(1), 2L)),
    trimws(vapply(parts, `[[`, character(1), 1L))
  )
}
