# What the forms of the rate drawer hold, and what each would add to the record.
# These functions know nothing about Shiny. Percentages are typed as such: 20
# means 20%. A blank number is NULL.

forecast_form_defaults <- function(record, step) {
  claim <- utils::tail(record$revisions, 1)[[1]]$claim
  known <- c("belief", "scenario", "learn", "freeze", "assess")
  if (!rlang::is_string(step, known)) {
    abort_suppose("{.arg step} must be one of {.val {known}}.")
  }
  threshold <- claim$threshold
  is_rate <- !is.null(threshold) && threshold > 0 && threshold < 1
  threshold_percent <- if (is_rate) signif(100 * threshold, 12)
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
      probability_percent = NULL,
      answer = "",
      second_offer = "",
      second_lower_percent = NULL,
      second_upper_percent = NULL,
      second_answer = "",
      observed = "",
      threshold_percent = threshold_percent,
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
    ),
    freeze = list(
      basis_id = utils::tail(names(forecast_basis_choices(record)), 1),
      world_scenario = NULL,
      offer = "",
      eligible_population = "",
      cohort_size = 100,
      planned_ids = "",
      planned_ids_are = "unit",
      source = "",
      protocol = "",
      deadline = format(Sys.Date() + 30),
      threshold_percent = threshold_percent,
      coverage_percent = 90,
      replaces = "",
      reason = ""
    ),
    assess = list(
      commitment_id = utils::tail(names(forecast_choices(record)), 1),
      reason = ""
    )
  )
}

# What a form would add to the record. Returns the new record, the plot that
# explains it, and lines to read beside the plot. `draft` is the chat draft that
# the form started from, if any.
forecast_form_build <- function(record, step, values, author, draft = NULL) {
  if (is.null(record)) {
    abort_suppose(
      "First keep an interpretation that says what you would observe.",
      "incomplete"
    )
  }
  switch(
    step,
    belief = build_rate_belief(record, values, author, draft),
    scenario = build_rate_scenario(record, values, author, draft),
    results = build_cohort_results(record, values, author),
    learn = build_rate_update(record, values, author),
    freeze = build_forecast(record, values, author, draft),
    assess = build_forecast_assessment(record, values, author)
  )
}

build_rate_belief <- function(record, v, author, draft = NULL) {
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
      record <- record_rate(record, j, author, v$reason, TRUE, draft)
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
    record = record_rate(record, prior, author, v$reason, TRUE, draft),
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

build_rate_scenario <- function(record, v, author, draft = NULL) {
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
    record = record_rate(record, scenario, author, v$reason, TRUE, draft),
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

# The person confirms independence and unseen outcomes beside the button that
# freezes the forecast. A preview does not ask yet.
build_forecast <- function(record, v, author, draft = NULL) {
  form_need(v$basis_id, "Keep a belief first, then forecast from it.")
  form_need(v$eligible_population, "Say who is eligible.")
  form_need(v$source, "Say where the results will come from.")
  form_need(v$protocol, "Say how the results will be collected.")
  form_need(v$threshold_percent, "Say which rate matters to you, in percent.")
  form_need(v$coverage_percent, "Say how sure the interval should be.")
  form_need(v$reason, "Say why this forecast is worth testing.")
  check_percent(v$threshold_percent, "The rate that matters")
  check_percent(v$coverage_percent, "The probability of the interval")
  day <- as.character(v$deadline)
  if (!rlang::is_string(day) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", day)) {
    abort_suppose("Choose the day by which the results settle.", "time")
  }
  ids <- form_lines(v$planned_ids)
  units <- !is.null(ids) && identical(v$planned_ids_are, "unit")
  out <- commit_forecast(
    record,
    v$basis_id,
    eligible_population = v$eligible_population,
    offer = if (nzchar(v$offer %||% "")) v$offer,
    cohort_size = if (!units) v$cohort_size,
    source = v$source,
    protocol = v$protocol,
    horizon = paste0(day, "T23:59:59Z"),
    author = author,
    reason = v$reason,
    unit_ids = if (units) ids,
    cohort_ids = if (!units) ids,
    scenario = if (
      length(v$world_scenario) && !identical(v$world_scenario, "")
    ) {
      as.numeric(v$world_scenario)
    },
    threshold = v$threshold_percent / 100,
    coverage = v$coverage_percent / 100,
    independent = TRUE,
    outcomes_unseen = TRUE,
    replaces = if (nzchar(v$replaces %||% "")) v$replaces,
    form_draft = draft
  )
  forecast <- utils::tail(out$forecasts, 1)[[1]]
  list(
    record = out,
    plot = preview_forecast_plot(forecast),
    lines = forecast_lines(forecast)
  )
}

# Until it is kept, the description must not say that it was frozen.
preview_forecast_plot <- function(x) {
  plot <- plot_forecast(x)
  alt <- ggplot2::get_alt_text(plot)
  alt <- sub("Frozen forecast:", "Not frozen yet:", alt, fixed = TRUE)
  alt <- sub(paste0(" Frozen ", x$created_at, "."), "", alt, fixed = TRUE)
  plot + ggplot2::labs(alt = alt)
}

forecast_lines <- function(x) {
  c(
    sprintf(
      "%s, for %s from: %s.",
      x$offer,
      format_count(x$cohort$size),
      x$eligible_population
    ),
    sprintf(
      "The results must settle by %s.",
      # What this drawer writes for a whole day.
      sub("^(.{10})T23:59:59Z$", "the end of \\1 (UTC)", x$horizon)
    ),
    if (x$basis$kind == "model_world") {
      sprintf(
        "Based on the model %s, at %s.",
        x$basis$title,
        condition_text(x$basis$conditions)
      )
    },
    sprintf(
      "Every result attached from %s for testing a forecast will count. %s",
      x$source,
      switch(
        x$cohort$named_by %||% "none",
        none = "None can be left out.",
        unit = "Only the named people or accounts are part of it.",
        cohort = "Only the named cohorts are part of it."
      )
    )
  )
}

build_forecast_assessment <- function(record, v, author) {
  form_need(v$commitment_id, "Freeze a forecast first.")
  form_need(v$reason, "Say why you record this assessment.")
  out <- assess_forecast(record, v$commitment_id, author, v$reason)
  a <- utils::tail(out$forecast_assessments, 1)[[1]]
  list(
    record = out,
    plot = plot_forecast(find_forecast(out, a$commitment_id), a),
    lines = forecast_assessment_lines(a)
  )
}

forecast_assessment_lines <- function(a) {
  c(
    paste0(forecast_status_text(a), "."),
    forecast_verdict_text(a),
    if (length(a$changes)) paste0(forecast_change_text(a), "."),
    vapply(
      a$excluded,
      function(e) paste("One set of results was left out.", e$reason),
      character(1)
    ),
    a$interpretation
  )
}

# A CSV to fill in once the results are known. The wording already matches the
# forecast, so that no result looks like it came from another cohort.
forecast_template <- function(x) {
  cohort <- x$cohort
  shared <- list(
    eligible_population = x$eligible_population,
    offer = x$offer,
    observed_at = ""
  )
  rows <- if (identical(cohort$named_by, "unit")) {
    list(unit_id = unlist(cohort$ids), outcome = "")
  } else {
    ids <- unlist(cohort$ids) %||% "cohort-1"
    list(
      cohort_id = ids,
      events = "",
      trials = if (length(ids) == 1L) cohort$size else ""
    )
  }
  as.data.frame(c(rows, shared), stringsAsFactors = FALSE)
}

condition_text <- function(x) {
  paste(names(x), unlist(x), sep = " = ", collapse = ", ")
}

# What a forecast can rest on, as labels named by ID.
forecast_basis_choices <- function(record) {
  worlds <- Filter(world_has_rate, record$model_worlds)
  c(
    stats::setNames(
      vapply(worlds, function(w) paste("Model:", w$title), character(1)),
      vapply(worlds, `[[`, character(1), "id")
    ),
    rate_basis_choices(record)
  )
}

# Forecasts that were not replaced, as labels named by ID.
forecast_choices <- function(record, open = FALSE) {
  done <- replaced_forecasts(record)
  if (open) {
    done <- c(
      done,
      vapply(
        record$forecast_assessments,
        `[[`,
        character(1),
        "commitment_id"
      )
    )
  }
  kept <- Filter(function(f) !f$id %in% done, record$forecasts)
  stats::setNames(
    vapply(kept, forecast_title, character(1)),
    vapply(kept, `[[`, character(1), "id")
  )
}

forecast_title <- function(x) {
  sprintf(
    "%s, %s from %s, by %s",
    x$offer,
    format_count(x$cohort$size),
    x$source,
    substr(x$horizon, 1, 10)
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

# The offers of a belief or update, named by themselves.
rate_offer_choices <- function(record, basis_id) {
  entry <- Filter(function(e) identical(e$result$id, basis_id), record$rates)
  offers <- if (length(entry)) entry[[1]]$result$offers
  offers <- vapply(offers, `[[`, character(1), "offer")
  stats::setNames(offers, offers)
}

# The scenarios of a model, as labels named by their numbers.
world_scenario_choices <- function(record, basis_id) {
  world <- Filter(function(w) identical(w$id, basis_id), record$model_worlds)
  scenarios <- if (length(world)) world[[1]]$scenarios
  if (!length(scenarios)) {
    return(stats::setNames("Not needed", ""))
  }
  stats::setNames(
    vapply(scenarios, condition_text, character(1)),
    seq_along(scenarios)
  )
}

# What the drawer itself fills in once a basis is chosen, so that a draft holds
# the same values as the form that shows it.
settle_forecast_form <- function(record, step, values) {
  offers <- rate_offer_choices(record, values$basis_id)
  if (step == "scenario" && !nzchar(values$offer %||% "") && length(offers)) {
    values$offer <- offers[[1]]
  }
  if (step == "freeze") {
    if (length(offers) == 1L && !nzchar(values$offer %||% "")) {
      values$offer <- offers[[1]]
    }
    scenarios <- names(world_scenario_choices(record, values$basis_id))
    if (identical(scenarios, "")) {
      values$world_scenario <- ""
    }
  }
  values
}
