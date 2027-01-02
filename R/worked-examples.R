worked_examples <- function() {
  list(
    meetings = list(
      title = "1. Turn a hunch into a question",
      tag = "Qualitative",
      panel = "edit-panel",
      description = "Clarify a workplace belief, preserve the original words, and decide what would challenge it. No numerical model needed.",
      provenance = "Fictional workplace scenario; no measured outcomes.",
      steps = c(
        "Open Record and read Retained interpretation. The original hunch became a question about task completion time for one team over four weeks; meeting count and coordination quality remain open questions.",
        "Open History and conversation and inspect the two revisions. The first wording is preserved. A clearer question is not evidence that fewer meetings will help.",
        "Try it: open Edit the interpretation yourself, change the target or scope, explain your reason, and retain the revision. Then use Review and accept to state what could change your mind. Your review is separate from the tutorial setup.",
        "Check your understanding: what would you measure, and what alternative explanation could make the apparent effect misleading? Save conversation and record to keep your changes."
      )
    ),
    strength = list(
      title = "2. Explore beliefs through possible outcomes",
      tag = "Prior draws",
      panel = "model_card",
      description = "Compare independent and correlated prior beliefs, then step through plausible means and future measurements.",
      provenance = "Invented strength judgments; no observed data.",
      steps = c(
        "Open Record > Optional model and its consequences > Possible outcomes. Use Next realization and Previous realization to inspect the two means, two future measurements, and their differences together.",
        "Read the probability dots and exact probability of a mean improvement greater than 5 MPa. Each dot represents 1% of a distribution. One future measurement at each condition has more uncertainty than the mean contrast.",
        "Open History and conversation and compare the two numerical revisions: independent means first, correlation 0.8 second. Marginal intervals are unchanged, but shared uncertainty changes the contrast probability. Return to the latest revision before editing.",
        "Check your understanding: why can the two means move together while their difference stays comparatively stable? Why can a future measurement contrast miss 5 MPa even when the mean contrast exceeds it? These draws express beliefs, not evidence."
      )
    ),
    plants = list(
      title = "3. Learn from measurements",
      tag = "Observations",
      panel = "learning-panel",
      description = "Follow a PlantGrowth update from prior to posterior, then inspect sensitivity to prior and likelihood strength.",
      provenance = "Public R PlantGrowth measurements. Retrospective analysis with an illustrative prior and fixed measurement SD of 0.6 weight units.",
      steps = c(
        "Open Record > Measured observations to inspect the control and treatment-2 outcomes and their source. The dataset's physical weight units are not specified; this example uses weight units. These outcomes were already available when the tutorial prior was chosen.",
        "Open Learn from measurements > Update of revision 2. Compare the prior and posterior for treatment 2 minus control and read the probability of exceeding 0.5 weight units. The update assumes independent normal measurements with SD fixed at 0.6; it does not estimate that SD.",
        "Open Check sensitivity and expand the retained Sensitivity result. Inspect how the mean estimate and threshold probability change when prior strength or likelihood weight changes. This does not check every possible model assumption.",
        "Try it: preview another sensitivity comparison with a different change threshold. Explain what change would matter scientifically before retaining it. These explored outcomes cannot become an independent prospective test by relabeling them."
      )
    ),
    regression = list(
      title = "4. Find what a model misses",
      tag = "Regression",
      panel = "regression-panel",
      description = "Inspect a temperature-only model, add duration, and compare predictive performance on the same synthetic measurements.",
      provenance = "40 synthetic preparations with a deliberately constructed duration effect. Tutorial reviews are attributed to the Tutorial analyst, not to you.",
      steps = c(
        "Open Record > Measured observations for the synthetic outcomes, then Fit and compare models. Expand the first Reviewed regression (neither): the temperature-only model misses the duration effect built into these data.",
        "Expand the second Reviewed regression (extended). Compare its residual patterns, predictive checks, and leave-one-out score with the baseline. Both models use the same rows. A positive extended-minus-baseline score favors the extended model's held-out prediction, but does not prove it adequate.",
        "This regression uses an explicit normal/inverse-gamma prior and estimates a common noise variance. It does not silently convert the two-condition elicitation into regression coefficients.",
        "Try it: inspect Adjust regression priors, preview the prior consequences, then fit and check before recording your own review. Explain which residual pattern matters, rather than choosing a model from its score alone. These synthetic data provide no evidence about a real coating."
      )
    ),
    migration = list(
      title = "5. Forecast a rate and test it",
      tag = "Rates and forecasts",
      panel = "forecast-panel",
      description = "Test an adoption forecast, then open Workspace to decide whether to launch, pilot or defer the migration service.",
      provenance = "Invented accounts, orders and dates. No company's data, and no evidence about any real service.",
      steps = c(
        "Open Record > Rates and forecasts and look under Kept in the record. Expand the Belief, then the Update. The analyst expected 10% to 30% of accounts to buy a migration service at $5,000. In a pilot, 14 of 60 did. The results from interviews stay apart: 9 of 12 accounts said they would buy, but what people say never updates the rate.",
        "Expand the Scenario, not a forecast. At $6,500 the analyst assumed that 12% would buy. The model does not know what a price does, so this is a what-if with no deadline. It cannot be tested.",
        "Expand the three forecasts, frozen before anyone had an offer. In May, 13 of 80 accounts bought. That is inside the prediction interval, yet below the 20% the analyst hoped for: a forecast can hold while a hope does not. In June, 10 outcomes are not known. The 20% is reached whatever they turn out to be, but the interval is not settled. In July, 31 of 80 bought, but they were offered $4,000. That is another cohort, so it counts neither for nor against the forecast.",
        "Open **Workspace** to replay the April decision. Set the cost of an hour to 0.25 points and compare the checks. Would another order count or a staffing warning change your choice?",
        "Try it: open Freeze a forecast and freeze one of your own, with a deadline in the future. Check your understanding: why can the 31 sales in July not confirm the forecast, however good they look? What would you need to forecast the rate at $4,000?"
      )
    )
  )
}

#' Open a worked learning record
#'
#' These records include a guided conversation and attributed tutorial setup.
#' They can be explored without a model provider using [suppose_app()].
#' Meetings and strength are fictional; plants uses public `datasets::PlantGrowth`
#' outcomes retrospectively with an illustrative prior and fixed measurement SD.
#' Regression uses synthetic data with a deliberately omitted predictor.
#' Migration follows an invented service from a belief to three tested forecasts;
#' its accounts, orders and dates are all made up.
#' Tutorial reviews are not the user's acceptance. Save changes with [write_record()].
#' @param example One of `"meetings"`, `"strength"`, `"plants"`, `"regression"`,
#'   or `"migration"`.
#' @param seed Nonnegative integer simulation seed.
#' @return A validated `suppose_record` with a guided conversation.
#' @export
#' @examples
#' record <- suppose_worked_example("meetings")
#' if (interactive()) suppose_app(record)
suppose_worked_example <- function(
  example = c("meetings", "strength", "plants", "regression", "migration"),
  seed = 47L
) {
  example <- match.arg(example)
  check_count(seed, "seed", 0, .Machine$integer.max)
  out <- switch(
    example,
    meetings = worked_meetings(),
    strength = suppose_example(seed),
    plants = worked_plants(seed),
    regression = worked_regression(seed),
    migration = worked_migration()
  )
  text <- worked_lesson(worked_examples()[[example]])
  record_conversation(
    out,
    list(list(
      role = "assistant",
      text = text,
      status = "complete",
      created_at = now_utc()
    ))
  )
}

worked_lesson <- function(lesson) {
  paste0(
    "## ",
    lesson$title,
    "\n\n",
    lesson$provenance,
    "\n\nThis is your own example copy. Explore and edit it; other sessions are unchanged. Use Save conversation and record to keep your changes before closing.\n\n",
    paste(
      paste0(seq_along(lesson$steps), ". ", lesson$steps),
      collapse = "\n\n"
    )
  )
}

worked_meetings <- function() {
  original <- claim(
    "Fewer recurring meetings might help our team finish work sooner.",
    "Tutorial analyst"
  )
  revised <- revise_claim(
    original,
    "Tutorial analyst",
    "Define an observable outcome and a bounded comparison",
    target = "Time from starting a task to completing it, comparing weeks with fewer recurring meetings against usual practice",
    units = "days",
    scope = "One team; comparable task types",
    horizon = "Next four weeks",
    expectations = "Less meeting time may leave more uninterrupted work time",
    assumptions = "Coordination remains effective and task difficulty is comparable",
    unresolved = c(
      "Which meetings are useful?",
      "How will task difficulty and staffing changes be accounted for?",
      "What change in completion time would matter?"
    )
  )
  record_revision(
    elicitation_record(original, "Fewer meetings, clearer question"),
    revised,
    reason = "Keep the original hunch while making the question inspectable"
  )
}

worked_plants <- function(seed) {
  belief <- claim(
    "Does treatment 2 increase mean dried weight by more than 0.5 weight units?",
    "Tutorial analyst",
    target = "Mean dried weight for trt2 minus ctrl",
    units = "weight units",
    threshold = 0.5,
    scope = "PlantGrowth; group codes 0 = ctrl and 1 = trt2",
    assumptions = "Independent normal measurements; SD fixed at 0.6 for illustration",
    unresolved = "Retrospective example; independence and causal meaning need justification"
  )
  judgments <- lapply(0:1, function(condition) {
    judgment(
      condition,
      c(4, 6),
      c(0.05, 0.95),
      units = "weight units",
      condition_units = "group code",
      author = "Tutorial analyst",
      answer = "Illustrative central 90% interval for the population mean: [4, 6]",
      source = "Analyst-selected tutorial prior",
      observed = "Public PlantGrowth outcomes already available"
    )
  })
  prior <- fit_prior(belief, judgments, correlation = 0, batch_sd = c(0.6, 0.6))
  out <- record_revision(
    elicitation_record(belief, "PlantGrowth retrospective update"),
    belief,
    prior,
    predict_prior(prior, seed = seed),
    reason = "Illustrative retrospective prior, not prospectively elicited"
  )
  plants <- datasets::PlantGrowth[
    datasets::PlantGrowth$group %in% c("ctrl", "trt2"),
  ]
  ids <- paste0("plant-", seq_len(nrow(plants)))
  observations <- import_observations(
    data.frame(
      observation_id = ids,
      condition = as.character(plants$group),
      outcome = plants$weight,
      batch = ids,
      specimen = ids,
      observed_at = "unknown"
    ),
    source = "R datasets::PlantGrowth; ctrl and trt2",
    protocol = "Published dried plant weights; independence assumed for tutorial",
    author = "Tutorial analyst",
    units = "weight units",
    role = "update",
    exposure = "explored"
  )
  out <- record_observations(
    out,
    observations,
    reason = "Retain public outcomes with prior exposure declared"
  )
  updated <- update_prior(
    prior,
    observations,
    condition_map = c(ctrl = 0, trt2 = 1),
    independent = TRUE
  )
  out <- record_update(
    out,
    updated,
    reason = "Retrospective update under fixed SD assumptions"
  )
  sensitivity <- sensitivity_analysis(
    out,
    out$updates[[1]]$id,
    quantities = c("estimate", "probability"),
    estimate_change = 0.1,
    probability_change = 0.05
  )
  record_sensitivity(
    out,
    sensitivity,
    "Tutorial comparison of prior and likelihood strength"
  )
}

coating_example <- function(x) {
  length(x$observations) == 1L &&
    length(x$regressions) == 2L &&
    identical(x$observations[[1]]$data$source, "synthetic:worked-example") &&
    identical(
      x$regressions[[2]]$result$spec$predictor_units,
      list(temperature = "degC", duration = "minutes")
    )
}

coating_design_values <- function(x) {
  v <- research_design_defaults(x)
  v$purpose <- "decide"
  v$threshold <- 7
  v$preference <- "Require 7 MPa more strength for the hotter protocol."
  v$rationale <- "Compare independent preparations after 60 minutes. Each alternative costs 0.01 MPa equivalent in total."
  v$contrast_csv <- "temperature,duration\n140,60\n160,60"
  v$candidates_csv <- paste(
    "candidate_id,temperature,duration,repeats,cost,feasible",
    "low-1,140,60,1,0.01,TRUE",
    "high-1,160,60,1,0.01,TRUE",
    "low-6,140,60,6,0.01,TRUE",
    "high-6,160,60,6,0.01,TRUE",
    sep = "\n"
  )
  v
}

worked_regression <- function(seed) {
  temperature <- rep(c(140, 150, 160, 150), length.out = 40)
  duration <- rep(c(50, 50, 70, 70, 60), length.out = 40)
  strength <- 54 +
    0.4 * (temperature - 150) +
    1.8 * (duration - 60) +
    rep(c(-1, 1, -2, 2, 0), length.out = 40)
  ids <- paste0("preparation-", seq_along(strength))
  observations <- import_observations(
    data.frame(
      observation_id = ids,
      condition = as.character(temperature),
      outcome = strength,
      batch = ids,
      specimen = ids,
      observed_at = "unknown"
    ),
    source = "synthetic:worked-example",
    protocol = "Invented independent preparations",
    author = "Tutorial analyst",
    units = "MPa",
    role = "update",
    exposure = "explored"
  )
  out <- record_observations(
    suppose_example(seed),
    observations,
    "Inspect the synthetic measurements"
  )
  predictors <- regression_predictors(
    out,
    out$observations[[1]]$id,
    data.frame(observation_id = ids, temperature, duration),
    units = c(temperature = "degC", duration = "minutes"),
    source = "synthetic:worked-example-predictors",
    author = "Tutorial analyst"
  )
  out <- record_predictors(out, predictors)
  for (spec_pair in list(
    list(baseline = regression_model("temperature"), extended = NULL),
    list(
      baseline = regression_model("temperature"),
      extended = regression_model(c("temperature", "duration"))
    )
  )) {
    prior <- regression_prior(
      out,
      predictors$id,
      baseline = spec_pair$baseline,
      extended = spec_pair$extended,
      location = 54,
      intercept_sd = 10,
      effect_sd = 20,
      noise_sd = 3
    )
    fit <- fit_regression(
      out,
      prior,
      independent = TRUE,
      reviewed = TRUE,
      seed = seed
    )
    extended <- !is.null(spec_pair$extended)
    out <- record_regression(
      out,
      fit,
      choice = if (extended) "extended" else "neither",
      author = "Tutorial analyst",
      reason = if (extended) {
        "Duration addresses the constructed omission; this is an exploratory synthetic example."
      } else {
        "The temperature-only model misses the constructed duration effect."
      },
      reviewed = TRUE
    )
  }
  out
}

# An invented story, told on invented dates.
worked_migration <- function() {
  analyst <- "Tutorial analyst"
  service <- "Migration service at $5,000"
  eligible <- "Accounts on the legacy plan"
  within <- "Paid orders within 60 days"
  orders <- function(cohort, events, trials, at, offer = service) {
    data.frame(
      cohort_id = cohort,
      events = events,
      trials = trials,
      eligible_population = eligible,
      offer = offer,
      observed_at = at
    )
  }

  at_story_time("2025-01-07T09:00:00Z", {
    adoption <- claim(
      "At least 20% of eligible accounts will buy the migration service.",
      analyst,
      target = "Share of eligible accounts that buy within 60 days",
      scope = "Accounts on the legacy plan, offered the service at $5,000",
      threshold = 0.2,
      assumptions = "Accounts decide independently of each other",
      unresolved = "What would another price do to the rate?"
    )
    prior <- rate_prior(
      adoption,
      rate_judgment(
        service,
        values = c(0.1, 0.3),
        probabilities = c(0.05, 0.95),
        author = analyst,
        answer = "Between 10% and 30% will buy, and I am 90% sure.",
        observed = "Sales of an earlier service to similar accounts"
      )
    )
    out <- elicitation_record(adoption, "Migration service") |>
      record_rate(prior, analyst, "What we expect before any sale", TRUE)
  })

  at_story_time("2025-01-20T09:00:00Z", {
    said <- import_cohorts(
      data.frame(
        unit_id = sprintf("account-%02d", 1:12),
        outcome = rep(c(1, 0), c(9, 3)),
        eligible_population = eligible,
        offer = service,
        observed_at = "2025-01-17T12:00:00Z"
      ),
      source = "Interviews in January",
      protocol = "Asked in a call whether they would buy",
      author = analyst,
      evidence_kind = "interview_or_survey",
      role = "exploration",
      exposure = "explored"
    )
    out <- record_cohorts(out, said, "Learn what accounts worry about")
  })

  at_story_time("2025-04-01T09:00:00Z", {
    pilot <- import_cohorts(
      orders("pilot", 14, 60, "2025-03-28T12:00:00Z"),
      source = "Pilot orders",
      protocol = within,
      author = analyst,
      evidence_kind = "behavioral_observation",
      role = "update",
      exposure = "unseen"
    )
    updated <- update_rate(prior, pilot, independent = TRUE)
    higher <- rate_scenario(
      updated,
      "Higher price",
      80,
      conditions = c(price = "$6,500"),
      assumed_rate = 0.12
    )
    out <- out |>
      record_cohorts(pilot, "A first look at what accounts do") |>
      record_rate(updated, analyst, "Learn from the pilot", TRUE) |>
      record_rate(higher, analyst, "Finance asked about $6,500", TRUE)
  })

  months <- list(
    list(
      source = "May orders",
      deadline = "2025-07-31T23:59:59Z",
      reason = "The first full cohort",
      results = orders("may", 13, 80, "2025-07-30T12:00:00Z"),
      assessed = "2025-08-04T09:00:00Z",
      outcome = "Every outcome is known"
    ),
    list(
      source = "June orders",
      deadline = "2025-08-31T23:59:59Z",
      reason = "Does it hold a month later?",
      results = orders(
        c("june-settled", "june-waiting"),
        c(17, NA),
        c(70, 10),
        "2025-08-29T12:00:00Z"
      ),
      assessed = "2025-09-03T09:00:00Z",
      outcome = "Ten invoices are still open"
    ),
    list(
      source = "July orders",
      deadline = "2025-09-30T23:59:59Z",
      reason = "Does it hold in summer?",
      results = orders(
        "july",
        31,
        80,
        "2025-09-26T12:00:00Z",
        offer = "Migration service at $4,000"
      ),
      assessed = "2025-10-02T09:00:00Z",
      outcome = "The price was cut before the offers went out"
    )
  )
  # Every forecast is frozen before the first offer goes out.
  at_story_time("2025-04-02T09:00:00Z", {
    for (month in months) {
      out <- commit_forecast(
        out,
        updated$id,
        eligible_population = eligible,
        cohort_size = 80,
        source = month$source,
        protocol = within,
        horizon = month$deadline,
        author = analyst,
        reason = month$reason,
        independent = TRUE,
        outcomes_unseen = TRUE
      )
    }
  })
  for (i in seq_along(months)) {
    month <- months[[i]]
    at_story_time(month$assessed, {
      results <- import_cohorts(
        month$results,
        source = month$source,
        protocol = within,
        author = analyst,
        evidence_kind = "behavioral_observation",
        role = "assessment",
        exposure = "unseen"
      )
      out <- record_cohorts(out, results, month$outcome) |>
        assess_forecast(out$forecasts[[i]]$id, analyst, month$outcome)
    })
  }
  out
}

worked_examples_ui <- function() {
  shiny::tagList(
    shiny::p(
      "Choose a worked record with a guided walkthrough. Each opens in a new tab with its Record ready to inspect, leaving this conversation in place. No model provider is required."
    ),
    shiny::tags$section(
      class = "worked-example-card",
      shiny::tags$div(
        class = "worked-example-head",
        shiny::tags$h3("Start with a model: what world does it describe?"),
        shiny::tags$span(class = "example-tag", "Model worlds")
      ),
      shiny::p(
        "Compare straight-line and curved brms models of the same synthetic coating data. Explore simulated outcomes and challenge an implication. No fitting or model provider needed."
      ),
      shiny::tags$a(
        class = "btn btn-outline-primary",
        href = "?suppose_world=linear",
        target = "_blank",
        rel = "noopener",
        "Explore model worlds in new tab"
      )
    ),
    lapply(names(worked_examples()), function(id) {
      lesson <- worked_examples()[[id]]
      shiny::tags$section(
        class = "worked-example-card",
        shiny::tags$div(
          class = "worked-example-head",
          shiny::tags$h3(lesson$title),
          shiny::tags$span(class = "example-tag", lesson$tag)
        ),
        shiny::p(lesson$description),
        shiny::p(class = "hint", lesson$provenance),
        shiny::tags$a(
          class = "btn btn-outline-primary",
          href = paste0("?suppose_example=", id),
          target = "_blank",
          rel = "noopener",
          paste(
            "Open example",
            match(id, names(worked_examples())),
            "in new tab"
          )
        )
      )
    })
  )
}

worked_example_panel <- function(id) {
  lesson <- worked_examples()[[id %||% ""]]
  if (is.null(lesson)) NULL else lesson$panel
}

worked_example_session <- function(search, record, history_dir) {
  query <- shiny::parseQueryString(search %||% "")
  id <- query$suppose_example
  if (is.null(id) || !id %in% names(worked_examples())) {
    return(list(record = record, history_dir = history_dir, example = NULL))
  }
  list(record = suppose_worked_example(id), history_dir = NULL, example = id)
}
