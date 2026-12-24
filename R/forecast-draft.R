# What chat can prepare in the rates drawer: a belief, a scenario, and a forecast
# to freeze. It fills in a form. It cannot keep, freeze or assess anything, or
# say for the person that people decide independently and that nobody has seen
# the outcomes.

forecast_draft_steps <- c("belief", "scenario", "freeze")

forecast_draft_form <- function(step) {
  paste0("forecast_", step)
}

# The step a form belongs to, or NULL for a form of another drawer.
forecast_draft_step <- function(form) {
  step <- match(form, forecast_draft_form(forecast_draft_steps))
  if (!is.na(step)) forecast_draft_steps[[step]]
}

# The values of a draft, checked against the step and the person's own words.
# `existing` is what the form holds now.
forecast_draft_values <- function(
  record,
  step,
  values,
  quote,
  messages,
  existing = list()
) {
  if (!rlang::is_string(step, forecast_draft_steps)) {
    abort_suppose("{.arg step} must be one of {.val {forecast_draft_steps}}.")
  }
  # The reason and the answers have arguments of their own.
  known <- setdiff(
    names(forecast_form_defaults(record, step)),
    c("reason", "answer", "second_answer")
  )
  if (step == "belief") {
    known <- c(known, "probability_quote", "second_quote")
  }
  extra <- setdiff(names(values), known)
  if (length(extra)) {
    abort_suppose(
      "The {.val {step}} step has no {.arg {extra}}. It takes {.arg {known}}."
    )
  }
  if (step == "belief") {
    return(belief_draft_values(values, quote, messages, existing))
  }
  if (!is.null(values$world_scenario)) {
    values$world_scenario <- as.character(values$world_scenario)
  }
  # The offer and scenario of the last basis mean nothing to another one.
  if (
    !is.null(values$basis_id) && !identical(values$basis_id, existing$basis_id)
  ) {
    values$offer <- values$offer %||% ""
    if (step == "freeze") {
      values$world_scenario <- values$world_scenario %||% ""
    }
  }
  values
}

# A belief is the person's. Its numbers must be in the words they used, which
# become the answer. A range and its probability belong together, so a new range
# never borrows the probability of the last one, or of an untouched form.
belief_draft_values <- function(values, quote, messages, existing) {
  field <- function(name) stats::setNames(list(values[[name]]), name)
  range <- c("lower_percent", "upper_percent")
  out <- values[setdiff(names(values), c("probability_quote", "second_quote"))]
  how_sure <- values$probability_quote %||% quote
  check_stated_percent(how_sure, messages, values$probability_percent)
  if (any(c("offer", range) %in% names(values))) {
    check_stated_percent(quote, messages, unlist(values[range]))
    out[c(range, "probability_percent")] <- c(
      field("lower_percent"),
      field("upper_percent"),
      field("probability_percent")
    )
    out$answer <- paste(unique(c(quote, how_sure)), collapse = " / ")
  } else if (!is.null(values$probability_percent)) {
    said <- existing$answer
    out$answer <- paste(
      unique(c(if (nzchar(said %||% "")) said, how_sure)),
      collapse = " / "
    )
  }
  range <- paste0("second_", range)
  if (any(c("second_offer", "second_quote", range) %in% names(values))) {
    if (!nzchar(values$second_offer %||% existing$second_offer %||% "")) {
      abort_suppose("Say what the second offer is, with {.arg second_offer}.")
    }
    second <- values$second_quote %||% quote
    check_stated_percent(second, messages, unlist(values[range]))
    out[range] <- c(field(range[1]), field(range[2]))
    out$second_answer <- second
    # One probability covers both offers, so it must be stated for this range too.
    if (any(range %in% names(values))) {
      out["probability_percent"] <- field("probability_percent")
    }
  }
  out
}

# People say 20% or 0.2.
check_stated_percent <- function(quote, messages, percents) {
  check_quote(quote, messages)
  for (p in percents) {
    tryCatch(
      check_quote(quote, messages, p),
      suppose_source = function(e) {
        tryCatch(
          check_quote(quote, messages, p / 100),
          suppose_source = function(other) rlang::cnd_signal(e)
        )
      }
    )
  }
}

# A kept result may say which chat draft it came from. `base_id` is the state of
# the record that the draft must be about.
check_forecast_draft <- function(
  draft,
  kind,
  base_id = NULL,
  call = rlang::caller_env()
) {
  if (is.null(draft)) {
    return(invisible(NULL))
  }
  check_seal(draft, "suppose_form_draft")
  step <- switch(
    kind,
    judgment = ,
    belief = "belief",
    scenario = "scenario",
    forecast = "freeze"
  )
  if (is.null(step) || !identical(draft$form, forecast_draft_form(step))) {
    abort_suppose(
      "This form draft belongs to a different kind of result.",
      "reference",
      call = call
    )
  }
  if (!is.null(base_id) && !identical(draft$base_id, base_id)) {
    abort_suppose(
      "This form draft was made for another state of the record.",
      "reference",
      call = call
    )
  }
  invisible(draft)
}

# What the assistant learns from a draft. It never sees more than the person.
forecast_draft_preview <- function(step, built) {
  list(
    summary = built$lines,
    plot = if (!is.null(built$plot)) ggplot2::get_alt_text(built$plot),
    status = switch(
      step,
      belief = if (is.null(built$plot)) {
        "This is an answer in words, not a belief with numbers. Ask for what is missing."
      } else {
        "Preview only. The person checks that it says what they believe, and keeps it."
      },
      scenario = "Preview only. A scenario is not a forecast, and the person decides whether to keep it.",
      freeze = "Not frozen. Only the person can confirm that people decide independently and that nobody has seen the outcomes, and freeze it."
    )
  )
}

forecast_form_tool <- function(id, guard, state, receipt) {
  ellmer::tool(
    function(
      step,
      source_quote,
      reason,
      offer = NULL,
      lower_percent = NULL,
      upper_percent = NULL,
      probability_percent = NULL,
      probability_quote = NULL,
      second_offer = NULL,
      second_lower_percent = NULL,
      second_upper_percent = NULL,
      second_quote = NULL,
      observed = NULL,
      threshold_percent = NULL,
      cohort_size = NULL,
      basis_id = NULL,
      label = NULL,
      conditions = NULL,
      assumed_percent = NULL,
      world_scenario = NULL,
      eligible_population = NULL,
      source = NULL,
      protocol = NULL,
      deadline = NULL,
      coverage_percent = NULL,
      planned_ids = NULL,
      planned_ids_are = NULL,
      replaces = NULL
    ) {
      guard(id)
      fields <- setdiff(
        names(formals(sys.function())),
        c("step", "source_quote", "reason")
      )
      values <- Filter(Negate(is.null), mget(fields))
      form <- forecast_draft_form(step)
      filled <- forecast_draft_values(
        state$request$base,
        step,
        values,
        source_quote,
        state$messages,
        state$request$form_state[[form]]$values
      )
      result <- stage_workbench_form(
        state,
        form,
        c(filled, list(reason = reason)),
        source_quote,
        reason
      )
      receipt(
        "draft_forecast",
        c(
          list(step = step, source_quote = source_quote, reason = reason),
          values
        ),
        result
      )
    },
    "Fill in one form of the /forecast drawer, for the share of people or accounts that do something, such as buy. Step belief turns a range and how sure the person is into a belief about the rate. Use only numbers the person stated, quoted exactly; never suggest a range or a probability, and ask if one is missing. Step scenario explores named conditions from a kept belief or update; an assumed rate is an assumption, not a forecast. Step freeze prepares a forecast of one future cohort for the person to freeze. It needs a kept belief, update or yes-or-no model, and the eligible group, offer, source, protocol and deadline as the results will state them; ask for what is missing. Fields you omit keep what the form holds. Percentages are numbers from 0 to 100. This is a preview: only the person keeps, freezes or assesses anything, and only the person can say that people decide independently and that nobody has seen the outcomes.",
    arguments = list(
      step = ellmer::type_enum(
        forecast_draft_steps,
        "The form to fill in. Each takes only its own fields."
      ),
      source_quote = ellmer::type_string(
        "Exact words of the person. For a belief, the words that state the range; they are kept as the answer."
      ),
      reason = ellmer::type_string(
        "Why this is worth doing, for the person to check and edit."
      ),
      offer = ellmer::type_string(
        "What people are offered, as in: Migration at $5,000. Freeze: must match the belief, and later the results.",
        required = FALSE
      ),
      lower_percent = ellmer::type_number(
        "Belief: lowest plausible rate the person stated.",
        required = FALSE
      ),
      upper_percent = ellmer::type_number(
        "Belief: highest plausible rate the person stated.",
        required = FALSE
      ),
      probability_percent = ellmer::type_number(
        "Belief: how sure the person said they are that the rate is in the range. Omit it if they did not say. It covers both offers, so give it again with a second range, if they said it of that one too.",
        required = FALSE
      ),
      probability_quote = ellmer::type_string(
        "Belief: exact words that say how sure they are, if not in source_quote.",
        required = FALSE
      ),
      second_offer = ellmer::type_string(
        "Belief: another offer to compare.",
        required = FALSE
      ),
      second_lower_percent = ellmer::type_number(required = FALSE),
      second_upper_percent = ellmer::type_number(required = FALSE),
      second_quote = ellmer::type_string(
        "Belief: exact words about the second offer, if not in source_quote.",
        required = FALSE
      ),
      observed = ellmer::type_string(
        "Belief: what the person said they had already seen, one per line.",
        required = FALSE
      ),
      threshold_percent = ellmer::type_number(
        "Belief, freeze: the rate that matters to the person. Default: the claim's threshold.",
        required = FALSE
      ),
      cohort_size = ellmer::type_number(
        "How many people or accounts.",
        required = FALSE
      ),
      basis_id = ellmer::type_string(
        "Scenario, freeze: ID of a kept belief or update. Freeze also takes the ID of a model world. Default: the latest.",
        required = FALSE
      ),
      label = ellmer::type_string(
        "Scenario: a short name.",
        required = FALSE
      ),
      conditions = ellmer::type_string(
        "Scenario: what differs, one per line, as in: price = $6,500",
        required = FALSE
      ),
      assumed_percent = ellmer::type_number(
        "Scenario: the rate assumed under these conditions. Omit it to show the offer's rate unchanged.",
        required = FALSE
      ),
      world_scenario = ellmer::type_number(
        "Freeze from a model world: the number of the scenario, counted from 1.",
        required = FALSE
      ),
      eligible_population = ellmer::type_string(
        "Freeze: who is eligible.",
        required = FALSE
      ),
      source = ellmer::type_string(
        "Freeze: where the results will come from.",
        required = FALSE
      ),
      protocol = ellmer::type_string(
        "Freeze: how the results will be collected, including what counts and for how long.",
        required = FALSE
      ),
      deadline = ellmer::type_string(
        "Freeze: the day by which the results settle, as YYYY-MM-DD.",
        required = FALSE
      ),
      coverage_percent = ellmer::type_number(
        "Freeze: probability of the prediction interval. Default 90.",
        required = FALSE
      ),
      planned_ids = ellmer::type_string(
        "Freeze: IDs of the planned people, accounts or cohorts, one per line, if the source will also hold others.",
        required = FALSE
      ),
      planned_ids_are = ellmer::type_enum(
        c("unit", "cohort"),
        "Freeze: whether planned_ids name people or accounts, or whole cohorts.",
        required = FALSE
      ),
      replaces = ellmer::type_string(
        "Freeze: ID of an earlier forecast that this one corrects.",
        required = FALSE
      )
    ),
    name = "draft_forecast",
    annotations = inquiry_draft_annotations()
  )
}
