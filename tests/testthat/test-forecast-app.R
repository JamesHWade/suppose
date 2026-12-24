# The drawer on a record, with the clock at 1 May 2026.
drawer <- function(
  record,
  code,
  now = "2026-05-01T00:00:00Z",
  env = parent.frame()
) {
  clock <- new.env(parent = emptyenv())
  clock$now <- now
  testthat::local_mocked_bindings(now_utc = function() clock$now, .env = env)
  shiny::testServer(
    function(input, output, session) {
      # What a test can use besides the module.
      clock <- clock
      current <- shiny::reactiveVal(record)
      blocked <- shiny::reactiveVal(FALSE)
      steps <- forecast_server(
        "rate",
        current,
        function() {
          if (blocked()) abort_suppose("Chat is still answering.")
        },
        author = function() "Ada"
      )
      type <- function(step, ...) {
        values <- list(...)
        names(values) <- paste0("rate-", step, "_", names(values))
        do.call(session$setInputs, values)
      }
      press <- function(step, button) {
        clicks <- (shiny::isolate(input[[paste0(
          "rate-",
          step,
          "_",
          button
        )]]) %||%
          0) +
          1
        do.call(type, stats::setNames(list(step, clicks), c("", button)))
      }
    },
    {{ code }}
  )
}

belief_form <- list(
  offer = "Migration at $5,000",
  lower_percent = 10,
  upper_percent = 30,
  probability_percent = 90,
  answer = "Between 10% and 30%, I am 90% sure.",
  second_offer = "",
  observed = "",
  threshold_percent = 20,
  cohort_size = 40,
  reason = "Similar launches"
)

scenario_form <- function(...) {
  utils::modifyList(
    list(
      offer = "",
      label = "Higher price",
      conditions = "price = $6,500\nregion = North",
      assumed_percent = 12,
      cohort_size = 40,
      reason = "Finance asked"
    ),
    list(...)
  )
}

results_form <- function(data, ...) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(data, path, row.names = FALSE, na = "")
  utils::modifyList(
    list(
      csv = data.frame(name = "orders.csv", datapath = path),
      evidence_kind = "behavioral_observation",
      role = "update",
      exposure = "unseen",
      source = "Orders export",
      protocol = "Paid orders within 60 days",
      reason = "Spring cohorts"
    ),
    list(...)
  )
}

test_that("a belief is previewed, then kept as reviewed", {
  skip_if_no_app()
  record <- elicitation_record(adoption_claim(), "adoption")
  drawer(record, {
    do.call(type, c("belief", belief_form))
    press("belief", "keep")
    expect_match(steps$belief$status(), "Preview it first")
    press("belief", "preview")
    expect_match(steps$belief$status(), "Nothing has been kept")
    expect_identical(current(), record)
    expect_match(output$`rate-belief_card`$html, "Keep this")
    # The form changes after the preview.
    type("belief", upper_percent = 40)
    press("belief", "keep")
    expect_match(steps$belief$status(), "changed")
    expect_identical(current(), record)

    type("belief", upper_percent = 30)
    press("belief", "preview")
    clock$now <- "2026-05-01T09:00:00Z"
    press("belief", "keep")
    expect_match(steps$belief$status(), "Kept in the record")
    expect_null(steps$belief$staged())
    x <- current()
    expect_length(x$rates, 1)
    belief <- x$rates[[1]]$result
    expect_equal(belief$judgments[[1]]$values, c(0.1, 0.3))
    expect_equal(belief$judgments[[1]]$probabilities, c(0.05, 0.95))
    expect_identical(x$rates[[1]]$author, "Ada")
    # It carries the time it was kept, not the time of the preview.
    expect_identical(x$rates[[1]]$created_at, clock$now)
    # The threshold was the claim's own, so the claim is as it was.
    expect_length(x$revisions, 1)
    expect_match(output$`rate-kept`$html, "Belief: Similar launches")
  })
})

test_that("the drawer waits for chat, and drops a preview the record outgrew", {
  skip_if_no_app()
  drawer(elicitation_record(adoption_claim(), "adoption"), {
    do.call(type, c("belief", belief_form))
    blocked(TRUE)
    press("belief", "preview")
    expect_match(steps$belief$status(), "still answering")
    expect_null(steps$belief$staged())
    blocked(FALSE)
    press("belief", "preview")
    # Something else changes the record: the preview stays until it is used.
    x <- current()
    current(record_cohorts(x, cohort_import(), "Attached elsewhere"))
    session$flushReact()
    expect_false(is.null(steps$belief$staged()))
    press("belief", "keep")
    expect_match(steps$belief$status(), "changed")
    expect_null(current()$rates)
    # Another conversation clears it.
    press("belief", "preview")
    current(NULL)
    session$flushReact()
    expect_null(steps$belief$staged())
    expect_identical(steps$belief$status(), "")
    press("belief", "preview")
    expect_match(steps$belief$status(), "keep an interpretation")
  })
})

test_that("a rate that matters to the person becomes the claim's threshold", {
  skip_if_no_app()
  record <- elicitation_record(adoption_claim(), "adoption")
  drawer(record, {
    do.call(type, c("belief", belief_form))
    type("belief", threshold_percent = 25)
    press("belief", "preview")
    expect_match(output$`rate-belief_card`$html, "new revision of the claim")
    press("belief", "keep")
    x <- current()
    expect_length(x$revisions, 2)
    expect_equal(x$revisions[[2]]$claim$threshold, 0.25)
    expect_identical(x$revisions[[1]], record$revisions[[1]])
    expect_identical(x$rates[[1]]$revision, 2L)
  })
})

test_that("an answer without a probability is kept in words", {
  record <- elicitation_record(adoption_claim(), "adoption")
  build <- function(...) {
    v <- belief_form
    v[...names()] <- list(...)
    forecast_form_build(record, "belief", v, "Ada")
  }
  words <- build(lower_percent = NULL, upper_percent = NULL)
  expect_identical(words$record$rates[[1]]$kind, "judgment")
  expect_null(words$plot)
  range <- build(probability_percent = NULL)
  expect_equal(range$record$rates[[1]]$result$values, c(0.1, 0.3))
  expect_identical(range$record$rates[[1]]$kind, "judgment")

  expect_error(build(upper_percent = NULL), "both ends")
  expect_error(build(lower_percent = 0), "between 0 and 100")
  expect_error(build(probability_percent = 100), "between 0 and 100")
  expect_error(build(threshold_percent = NULL), "which rate matters")
  expect_error(build(answer = " "), "own words")
  expect_error(build(offer = ""), "offered")
  expect_error(build(lower_percent = 40), "below the highest")
})

test_that("two offers, scenarios and updates follow from one another", {
  skip_if_no_app()
  drawer(elicitation_record(adoption_claim(), "adoption"), {
    do.call(type, c("belief", belief_form))
    type(
      "belief",
      second_offer = "Migration at $3,500",
      second_lower_percent = 15,
      second_upper_percent = 45,
      second_answer = "15 to 45"
    )
    press("belief", "preview")
    press("belief", "keep")
    belief <- current()$rates[[1]]$result
    expect_length(belief$offers, 2)

    do.call(type, c("scenario", basis_id = belief$id, scenario_form()))
    press("scenario", "preview")
    expect_match(steps$scenario$status(), "offer")
    type("scenario", offer = "Migration at $3,500")
    press("scenario", "preview")
    press("scenario", "keep")
    scenario <- current()$rates[[2]]$result
    expect_equal(scenario$assumed_rate, 0.12)
    expect_identical(
      scenario$conditions,
      list(price = "$6,500", region = "North")
    )
    expect_match(steps$scenario$status(), "not a forecast")
    expect_match(output$`rate-kept`$html, "Scenario, not a forecast")

    do.call(type, c("results", results_form(cohort_rows())))
    press("results", "preview")
    expect_match(output$`rate-results_card`$html, "23 of 115")
    expect_null(current()$cohorts)
    press("results", "keep")
    orders <- current()$cohorts[[1]]$data
    expect_identical(orders$role, "update")

    type(
      "learn",
      basis_id = belief$id,
      cohort_ids = character(),
      independent = FALSE,
      reason = "First evidence"
    )
    press("learn", "preview")
    expect_match(steps$learn$status(), "Choose the results")
    type("learn", cohort_ids = orders$id)
    press("learn", "preview")
    expect_match(steps$learn$status(), "independently")
    type("learn", independent = TRUE)
    press("learn", "preview")
    press("learn", "keep")
    expect_match(steps$learn$status(), "beside the original belief")
    updated <- current()$rates[[3]]$result
    expect_equal(updated$offers[[1]]$events, 23)
    expect_identical(current()$rates[[1]]$result, belief)
  })
})

test_that("interviews can be attached but not learned from", {
  prior <- adoption_prior()
  record <- elicitation_record(prior$claim) |>
    record_rate(prior, "Ada", "What we expect", reviewed = TRUE)
  attach <- function(...) {
    v <- results_form(unit_rows(c(1, 0)), ...)
    v$path <- v$csv$datapath
    forecast_form_build(record, "results", v, "Ada")
  }
  expect_error(
    attach(evidence_kind = "interview_or_survey"),
    class = "suppose_evidence_kind"
  )
  said <- attach(evidence_kind = "interview_or_survey", role = "exploration")
  expect_match(said$lines[1], "what people said, not what they did")
  expect_length(rate_update_cohorts(said$record), 0)
  expect_length(rate_update_cohorts(attach()$record), 1)
  expect_error(attach(source = ""), "come from")
  expect_error(
    forecast_form_build(record, "results", list(), "Ada"),
    "Choose a CSV"
  )
})

test_that("only beliefs about the current claim can be built on", {
  prior <- adoption_prior()
  record <- elicitation_record(prior$claim) |>
    record_rate(prior, "Ada", "What we expect", reviewed = TRUE)
  expect_named(rate_basis_choices(record), prior$id)
  revised <- record_revision(
    record,
    revise_claim(prior$claim, "Ada", "Narrower", scope = "One region"),
    reason = "Narrower"
  )
  expect_length(rate_basis_choices(revised), 0)
  expect_length(rate_basis_choices(NULL), 0)
  expect_error(
    forecast_form_build(
      revised,
      "scenario",
      scenario_form(basis_id = prior$id),
      "Ada"
    ),
    "current claim",
    class = "suppose_incomplete"
  )
})

test_that("conditions are one per line, with everything after the first sign", {
  expect_identical(
    form_conditions("price = $6,500\n\n note = a = b "),
    c(price = "$6,500", note = "a = b")
  )
  expect_null(form_conditions(" \n"))
  expect_error(form_conditions("a higher price"), "one condition per line")
})

freeze_form <- function(...) {
  utils::modifyList(
    list(
      world_scenario = "",
      offer = "",
      eligible_population = "Accounts on the legacy plan",
      cohort_size = 40,
      planned_ids = "",
      planned_ids_are = "unit",
      source = "June orders",
      protocol = "Paid orders within 60 days",
      deadline = as.Date("2026-07-31"),
      threshold_percent = 20,
      coverage_percent = 90,
      replaces = "",
      reason = "The first full cohort"
    ),
    list(...)
  )
}

believed <- function(prior = adoption_prior()) {
  elicitation_record(prior$claim, "adoption") |>
    record_rate(prior, "Ada", "What we expect", reviewed = TRUE)
}

test_that("a forecast is frozen only after both statements are confirmed", {
  skip_if_no_app()
  prior <- adoption_prior()
  drawer(
    believed(prior),
    {
      do.call(type, c("freeze", basis_id = prior$id, freeze_form()))
      press("freeze", "preview")
      card <- output$`rate-freeze_card`$html
      expect_match(card, "Nobody has seen any of these outcomes")
      expect_match(card, "None can be left out")
      expect_match(card, "settle by the end of 2026-07-31 (UTC).", fixed = TRUE)
      expect_null(current()$forecasts)
      press("freeze", "keep")
      expect_match(steps$freeze$status(), "Tick each statement")
      type("freeze", independent = TRUE)
      press("freeze", "keep")
      expect_match(steps$freeze$status(), "Tick each statement")
      expect_null(current()$forecasts)
      type("freeze", unseen = TRUE)
      clock$now <- "2026-06-01T10:00:00Z"
      press("freeze", "keep")
      forecast <- current()$forecasts[[1]]
      # A preview cannot backdate the forecast.
      expect_identical(forecast$created_at, "2026-06-01T10:00:00Z")
      expect_identical(forecast$horizon, "2026-07-31T23:59:59Z")
      expect_identical(forecast$offer, "Migration at $5,000")
      expect_match(output$`rate-kept`$html, "by 2026-07-31")
    },
    now = "2026-06-01T00:00:00Z"
  )
})

test_that("a forecast is assessed from the results the drawer attached", {
  skip_if_no_app()
  f <- forecast_fixture()
  forecast <- f$record$forecasts[[1]]
  drawer(
    f$record,
    {
      type("assess", commitment_id = forecast$id, reason = "The cohort closed")
      press("assess", "preview")
      expect_match(steps$assess$status(), "Attach results")

      session$setInputs(`rate-prepare_results` = 1)
      expect_match(steps$results$status(), "seen these results before")
      template <- utils::read.csv(
        output$`rate-template`,
        colClasses = "character"
      )
      expect_identical(template$trials, "40")
      filled <- transform(
        template[c(1, 1), ],
        trials = c("36", "4"),
        cohort_id = c("closed", "open"),
        events = c("9", NA),
        observed_at = "2026-07-20T00:00:00Z"
      )
      form <- results_form(
        filled,
        role = "assessment",
        source = forecast$source,
        protocol = forecast$protocol
      )
      do.call(type, c("results", form))
      press("results", "preview")
      press("results", "keep")
      press("assess", "preview")
      expect_match(output$`rate-assess_card`$html, "9 of 36 known outcomes")
      expect_null(current()$forecast_assessments)
      press("assess", "keep")
      a <- current()$forecast_assessments[[1]]
      expect_identical(a$status, "incomplete_coverage")
      expect_identical(a$author, "Ada")
      expect_identical(current()$forecasts, f$record$forecasts)
      expect_match(output$`rate-kept`$html, "Incomplete: 9 of 36")

      # The last results arrive, with one buyer from another group.
      late <- transform(
        filled[2, ],
        events = "1",
        eligible_population = "Partner accounts"
      )
      form$csv <- results_form(late)$csv
      form$reason <- "Late results"
      do.call(type, c("results", form))
      press("results", "preview")
      press("results", "keep")
      type("assess", reason = "The late results arrived")
      press("assess", "preview")
      press("assess", "keep")
      expect_length(current()$forecast_assessments, 2)
      b <- current()$forecast_assessments[[2]]
      expect_identical(b$status, "population_shifted")
      expect_match(
        output$`rate-kept`$html,
        "Not the cohort that was forecast: 10 of 40"
      )
      expect_match(output$`rate-kept`$html, "Earlier assessments")
      expect_identical(current()$forecast_assessments[[1]], a)
    },
    now = "2026-08-02T00:00:00Z"
  )
})

test_that("a forecast can name its accounts, correct another, or use a model", {
  world <- suppose_model_example("conversion")
  prior <- adoption_prior()
  local_mocked_bindings(now_utc = function() "2026-06-01T00:00:00Z")
  record <- record_model_world(believed(prior), world)
  build <- function(x = record, basis_id = prior$id, ...) {
    v <- freeze_form(basis_id = basis_id, ...)
    forecast_form_build(x, "freeze", v, "Ada")
  }
  named <- build(planned_ids = "001\n002\n 003 ")$record
  expect_equal(named$forecasts[[1]]$cohort$size, 3)
  expect_equal(named$forecasts[[1]]$cohort$named_by, "unit")
  expect_match(
    build(planned_ids = "june", planned_ids_are = "cohort")$lines,
    "Only the named cohorts",
    all = FALSE
  )
  expect_identical(
    unname(forecast_choices(named)),
    "Migration at $5,000, 3 from June orders, by 2026-07-31"
  )

  corrected <- build(named, replaces = named$forecasts[[1]]$id)$record
  expect_length(corrected$forecasts, 2)
  expect_named(forecast_choices(corrected), corrected$forecasts[[2]]$id)

  expect_match(forecast_basis_choices(record)[[world$id]], "^Model: ")
  modeled <- build(
    basis_id = world$id,
    world_scenario = "16",
    offer = "10% discount"
  )
  expect_match(modeled$lines, "discount = 15", all = FALSE)
  expect_equal(modeled$record$forecasts[[1]]$basis$scenario, 16)
  expect_error(build(basis_id = world$id, offer = "x"), "Choose a")

  expect_error(build(deadline = as.Date("2026-05-01")), "in the future")
  expect_error(build(deadline = NULL), "Choose the day")
  expect_error(build(eligible_population = ""), "who is eligible")
  expect_error(build(threshold_percent = 120), "between 0 and 100")
  count <- suppose_model_example("negbinomial")
  expect_false(
    count$id %in%
      names(forecast_basis_choices(record_model_world(record, count)))
  )
})

test_that("the template can be imported once it is filled in", {
  fill <- function(forecast) {
    template <- forecast_template(forecast)
    template$observed_at <- "2026-07-20T00:00:00Z"
    template[[2]] <- 1
    if ("trials" %in% names(template)) {
      template$trials <- as.numeric(template$trials)
    }
    june_orders(template)
  }
  for (ids in list(
    list(cohort_size = NULL, unit_ids = c("001", "002")),
    list(cohort_ids = "june"),
    list()
  )) {
    f <- do.call(forecast_fixture, ids)
    a <- last_assessment(assess_june(f, fill(f$record$forecasts[[1]])))
    expect_identical(a$status, "completed")
    expect_equal(a$observed$events, max(length(ids$unit_ids), 1))
  }
})
