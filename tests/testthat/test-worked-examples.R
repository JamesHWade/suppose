test_that("worked examples are complete, portable records with honest provenance", {
  withr::local_seed(91)
  before <- .Random.seed
  examples <- lapply(names(worked_examples()), suppose_worked_example)
  names(examples) <- names(worked_examples())
  for (x in examples) {
    validate_record(x)
    path <- tempfile(fileext = ".json")
    write_record(x, path)
    restored <- read_record(path)
    expect_identical(json_data(restored), json_data(x))
    expect_match(
      restored$conversation[[1]]$text,
      "Save conversation and record"
    )
  }
  expect_identical(.Random.seed, before)
  expect_length(examples$meetings$revisions, 2)
  expect_null(examples$meetings$revisions[[2]]$candidate)
  expect_identical(
    examples$meetings$revisions[[2]]$claim$original_wording,
    examples$meetings$revisions[[1]]$claim$wording
  )
  expect_length(examples$strength$revisions, 3)
  expect_gt(
    examples$strength$revisions[[
      3
    ]]$prediction$summary$mean_difference$probability_above,
    examples$strength$revisions[[
      2
    ]]$prediction$summary$mean_difference$probability_above
  )
  expect_length(examples$plants$updates, 1)
  expect_length(examples$plants$sensitivities, 1)
  expect_equal(examples$plants$revisions[[2]]$candidate$batch_sd, c(.6, .6))
  expect_match(examples$plants$conversation[[1]]$text, "Retrospective")
  expect_length(examples$regression$regressions, 2)
  expect_identical(
    vapply(examples$regression$regressions, `[[`, character(1), "choice"),
    c("neither", "extended")
  )
  expect_gt(
    examples$regression$regressions[[
      2
    ]]$result$comparison$extended_minus_baseline,
    0
  )
  expect_match(examples$regression$conversation[[1]]$text, "synthetic")
})

test_that("example navigation starts a separate unsaved copy and never mutates the supplied record", {
  skip_if_not_installed("shiny")
  original <- suppose_worked_example("meetings")
  before <- json_data(original)
  normal <- worked_example_session("", original, "my-history")
  expect_identical(normal$record, original)
  expect_identical(normal$history_dir, "my-history")
  unknown <- worked_example_session(
    "?suppose_example=unknown",
    original,
    "my-history"
  )
  expect_identical(unknown, normal)
  lesson <- worked_example_session(
    "?suppose_example=strength&shinychat_conversation_id=old",
    original,
    "my-history"
  )
  expect_null(lesson$history_dir)
  expect_length(lesson$record$revisions, 3)
  expect_identical(json_data(original), before)
  html <- as.character(worked_examples_ui())
  expect_equal(length(gregexpr('target="_blank"', html, fixed = TRUE)[[1]]), 6)
  expect_equal(length(gregexpr('rel="noopener"', html, fixed = TRUE)[[1]]), 6)
  expect_identical(lesson$example, "strength")
  expect_null(normal$example)
  for (id in names(worked_examples())) {
    expect_true(nzchar(worked_example_panel(id)))
  }
})

test_that("browsing the gallery preserves the active record and walkthrough", {
  skip_if_no_app()
  x <- suppose_worked_example("meetings")
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(open_examples = 1)
      expect_identical(json_data(state$record()), json_data(x))
      expect_identical(state$transcript(), x$conversation)
      expect_match(output$save_notice, "Save before closing")
      saved <- read_record(output$save)
      expect_identical(saved$conversation, x$conversation)
    }
  )
})

test_that("the migration example shows what its walkthrough says", {
  x <- suppose_worked_example("migration")
  text <- x$conversation[[1]]$text
  expect_match(text, "Invented accounts, orders and dates", fixed = TRUE)

  expect_identical(
    vapply(x$rates, `[[`, character(1), "kind"),
    c("belief", "update", "scenario")
  )
  said <- x$cohorts[[1]]$data
  expect_identical(said$evidence_kind, "interview_or_survey")
  expect_equal(
    unlist(said$totals[[1]][c("events", "trials")]),
    c(events = 9, trials = 12)
  )
  learned <- x$rates[[2]]$result$offers[[1]]
  expect_equal(c(learned$events, learned$trials), c(14, 60))
  expect_equal(x$rates[[3]]$result$assumed_rate, 0.12)

  a <- x$forecast_assessments
  expect_identical(
    vapply(a, `[[`, character(1), "status"),
    c("completed", "incomplete_coverage", "population_shifted")
  )
  expect_identical(
    vapply(a, forecast_status_text, character(1)),
    c(
      "Complete: 13 of 80",
      "Incomplete: 17 of 70 known outcomes, 10 not known",
      "Not the cohort that was forecast: 31 of 80"
    )
  )
  # What the walkthrough concludes from them.
  expect_match(
    forecast_verdict_text(a[[1]]),
    "Inside the prediction interval. The threshold was not reached.",
    fixed = TRUE
  )
  expect_match(forecast_verdict_text(a[[2]]), "unknown outcomes decide")
  expect_match(forecast_verdict_text(a[[2]]), "The threshold was reached.")
  expect_match(forecast_change_text(a[[3]]), "$4,000", fixed = TRUE)
})

test_that("the migration example keeps to its own invented dates", {
  x <- suppose_worked_example("migration")
  y <- suppose_worked_example("migration")
  x$conversation <- y$conversation <- NULL
  # So it is the same every time it is opened.
  expect_identical(json_data(x), json_data(y))
  strings <- unlist(rapply(
    unclass(x),
    identity,
    classes = "character",
    how = "unlist"
  ))
  times <- strings[grepl("_at[0-9]*$", names(strings))]
  expect_gt(length(times), 20)
  expect_match(times, "^2025-")

  # The clock is only set inside the story, even when a step fails.
  expect_error(at_story_time("2025-01-01T00:00:00Z", stop("no")), "no")
  expect_null(story_clock$now)
})

test_that("a new forecast can be frozen in the migration example", {
  skip_if_no_app()
  x <- suppose_worked_example("migration")
  drawer(
    x,
    {
      do.call(
        type,
        c(
          "freeze",
          basis_id = names(utils::tail(forecast_basis_choices(current()), 1)),
          freeze_form(source = "Next year", deadline = as.Date("2099-01-31"))
        )
      )
      type("freeze", independent = TRUE, unseen = TRUE)
      press("freeze", "preview")
      press("freeze", "keep")
      expect_length(current()$forecasts, 4)
      kept <- output$`rate-kept`$html
      expect_match(kept, "Not the cohort that was forecast")
      expect_match(kept, "The price was cut before the offers went out")
    },
    now = "2026-06-01T00:00:00Z"
  )
})
