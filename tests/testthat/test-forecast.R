test_that("a forecast freezes the exact prediction of its belief", {
  f <- forecast_fixture()
  frozen <- f$record$forecasts[[1]]
  expected <- predict_rate(f$prior, 40)$offers[[1]]$cohort
  expect_equal(frozen$prediction[names(expected)], expected)
  expect_identical(frozen$basis, list(kind = "belief", id = f$prior$id))
  expect_identical(frozen$offer, "Migration at $5,000")
  expect_equal(frozen$rule$threshold, 0.2)
  expect_identical(f$record$rates, f$before$rates)
  expect_equal(f$record$schema_version, 17)

  # A narrower interval and another threshold are part of the frozen rule.
  f <- forecast_fixture(coverage = 0.5, threshold = 0.3)
  p <- f$record$forecasts[[1]]$prediction
  expect_gte(p$interval_probability, 0.5)
  expect_lt(p$upper - p$lower, expected$upper - expected$lower)
  expect_equal(p$events_needed, 12)
  counts <- cohort_probabilities(f$prior$offers[[1]], 40)
  # The interval cuts off at most a quarter on each side.
  expect_lte(sum(counts[seq_len(p$lower)]), 0.25)
  expect_gt(sum(counts[seq_len(p$lower + 1)]), 0.25)
  expect_equal(p$probability_at_least, sum(counts[13:41]))
})

test_that("an update can be the basis, with its own offer", {
  prior <- two_offer_prior()
  f <- forecast_fixture(prior = prior, offer = "Migration at $3,500")
  orders <- cohort_import(cohort_rows(offer = "Migration at $3,500"))
  u <- update_rate(prior, orders, independent = TRUE)
  x <- record_cohorts(f$before, orders, "Spring") |>
    record_rate(u, "Product lead", "After spring", reviewed = TRUE)
  f$clock$now <- "2026-06-01T00:00:00Z"
  expect_error(freeze_forecast(x, u$id), "covers", class = "suppose_offer")
  y <- freeze_forecast(x, u$id, offer = "Migration at $3,500")
  frozen <- y$forecasts[[1]]
  expect_identical(frozen$basis$kind, "update")
  expect_equal(
    frozen$prediction$probability_at_least,
    predict_rate(u, 40)$offers[[2]]$cohort$probability_at_least
  )
})

test_that("a yes-or-no model world can be the basis", {
  world <- suppose_model_example("conversion")
  f <- forecast_fixture()
  f$clock$now <- "2026-06-01T00:00:00Z"
  base <- record_model_world(f$before, world)
  freeze <- function(x, w, ...) {
    freeze_forecast(x, w$id, offer = "10% discount", ...)$forecasts[[1]]
  }
  frozen <- freeze(base, world, scenario = 16)
  p <- vapply(world$expected, `[[`, 0, 16)
  # Average the binomial over the model's draws of the rate.
  chance <- rowMeans(vapply(
    p,
    function(rate) stats::dbinom(0:40, 40, rate),
    numeric(41)
  ))
  out <- frozen$prediction
  expect_equal(out$probability_at_least, sum(chance[9:41]))
  expect_equal(
    out$interval_probability,
    sum(chance[seq(out$lower, out$upper) + 1])
  )
  expect_equal(out$expected_events, 40 * mean(p))
  expect_equal(
    out$sd_of_rate^2,
    sum(chance * (0:40 / 40)^2) - mean(p)^2,
    tolerance = 1e-8
  )
  expect_equal(out$draws, length(p))
  expect_gt(out$simulation_error, 0)
  expect_identical(frozen$basis$conditions, world$scenarios[[16]])

  # The same model reported as counts gives the same rates.
  counts <- unclass(world)
  counts$outcome_type <- counts$response_scale <- "count"
  counts$expected <- lapply(world$expected, function(d) d * world$trials)
  counts$future <- lapply(world$future, function(d) round(d * world$trials))
  counts$threshold <- 30
  counts <- reseal(counts)
  same <- freeze(record_model_world(f$before, counts), counts, scenario = 16)
  expect_equal(same$prediction, frozen$prediction)

  expect_error(freeze(base, world), "Choose a")
  expect_error(freeze(base, world, scenario = 99), "1 to 31")
  expect_error(freeze_forecast(base, world$id, scenario = 16), "offer")
  other <- suppose_model_example("negbinomial")
  expect_error(
    freeze(record_model_world(f$before, other), other, scenario = 1),
    "yes-or-no",
    class = "suppose_unsupported"
  )
})

test_that("only what the person expects of unseen outcomes can be frozen", {
  f <- forecast_fixture()
  x <- f$before
  f$clock$now <- "2026-06-01T00:00:00Z"
  freeze <- function(..., basis_id = f$prior$id) {
    freeze_forecast(x, basis_id, ...)
  }
  expect_error(freeze(outcomes_unseen = FALSE), class = "suppose_commitment")
  expect_error(freeze(independent = FALSE), class = "suppose_commitment")
  expect_error(
    freeze(horizon = "2026-05-31T00:00:00Z"),
    class = "suppose_horizon"
  )
  expect_error(freeze(horizon = "next summer"), class = "suppose_time")
  expect_error(freeze(basis_id = "unknown"), class = "suppose_revision")
  expect_error(freeze(cohort_size = NULL), class = "suppose_incomplete")
  expect_error(freeze(cohort_size = 2.5), "whole number")
  expect_error(freeze(coverage = 1), "strictly between")
  expect_error(freeze(scenario = 1), "model world")
  expect_error(
    freeze(unit_ids = c("a", "b"), cohort_ids = "june"),
    "not both"
  )
  expect_error(freeze(unit_ids = c("a", "b")), "must match the 2")

  # A scenario says nothing about what will happen.
  scenario <- rate_scenario(f$prior, "Pilot", 25)
  x <- record_rate(x, scenario, "Product lead", "What if", reviewed = TRUE)
  expect_error(
    freeze(basis_id = scenario$id),
    "not a forecast",
    class = "suppose_scenario"
  )
})

test_that("results that already exist cannot be designated", {
  f <- forecast_fixture()
  f$clock$now <- "2026-06-01T00:00:00Z"
  known <- cohort_import(
    unit_rows(c(1, NA)),
    role = "exploration",
    source = "June orders"
  )
  x <- record_cohorts(f$before, known, "A first look")
  freeze <- function(ids) {
    freeze_forecast(x, f$prior$id, cohort_size = NULL, unit_ids = ids)
  }
  expect_error(freeze(c("001", "007")), "001", class = "suppose_exposure")
  # Account 002 has no result yet.
  expect_length(freeze(c("002", "007"))$forecasts, 1)
  # What account 001 said does not settle what it will do.
  said <- cohort_import(
    unit_rows(c(1, 0)),
    evidence_kind = "interview_or_survey",
    role = "exploration",
    source = "June orders"
  )
  x <- record_cohorts(f$before, said, "Interviews")
  f$record <- freeze(c("001", "002"))
  f$clock$now <- "2026-08-02T00:00:00Z"
  did <- june_orders(transform(
    unit_rows(c(0, 0)),
    observed_at = "2026-07-20T00:00:00Z"
  ))
  a <- last_assessment(assess_june(f, did))
  expect_identical(a$status, "completed")
  expect_equal(a$observed$events, 0)
})

test_that("later work never rewrites a frozen forecast", {
  f <- forecast_fixture()
  x <- f$record
  claim <- x$revisions[[1]]$claim
  revised <- revise_claim(claim, "Product lead", "Raise it.", threshold = 0.3)
  y <- record_revision(x, revised, reason = "Raise it.")
  expect_identical(y$forecasts, x$forecasts)
  # The old belief is about the old claim.
  f$clock$now <- "2026-06-02T00:00:00Z"
  expect_error(freeze_forecast(y, f$prior$id), class = "suppose_revision")
  # The frozen forecast is still judged by the rule it was frozen with.
  f$clock$now <- "2026-08-02T00:00:00Z"
  f$record <- y
  a <- last_assessment(assess_june(f, june_orders()))
  expect_identical(a$status, "completed")
  expect_identical(a$comparison$threshold, "reached")
})

test_that("a complete cohort is compared with the frozen interval", {
  f <- forecast_fixture()
  p <- f$record$forecasts[[1]]$prediction
  judge <- function(events) {
    last_assessment(assess_june(f, june_orders(june_totals(events))))
  }
  # Both ends of the interval belong to it.
  for (events in c(p$lower, p$upper)) {
    a <- judge(events)
    expect_identical(a$status, "completed")
    expect_identical(a$comparison$interval, "inside")
    expect_equal(a$observed$rate, events / 40)
  }
  expect_identical(judge(p$lower - 1)$comparison$interval, "outside")
  expect_identical(judge(p$upper + 1)$comparison$interval, "outside")
  expect_identical(judge(8)$comparison$threshold, "reached")
  expect_identical(judge(7)$comparison$threshold, "not_reached")
  expect_match(
    judge(8)$interpretation,
    "does not show whether the claim is true"
  )
  # Totals may come in parts, or as single accounts.
  parts <- june_orders(june_totals(c(4, 5), c(15, 25)))
  units <- june_orders(transform(
    unit_rows(rep(1:0, c(9, 31))),
    observed_at = "2026-07-20T00:00:00Z"
  ))
  for (results in list(parts, units)) {
    a <- last_assessment(assess_june(f, results))
    expect_equal(a$observed[1:3], judge(9)$observed[1:3])
    expect_identical(a$comparison, judge(9)$comparison)
  }
})

test_that("unknown outcomes give exact bounds, whatever they turn out to be", {
  f <- forecast_fixture()
  p <- f$record$forecasts[[1]]$prediction
  verdict <- function(events) {
    c(
      interval = if (events >= p$lower && events <= p$upper) {
        "inside"
      } else {
        "outside"
      },
      threshold = if (events >= p$events_needed) "reached" else "not_reached"
    )
  }
  for (events in c(0, p$lower - 1, 6, 8, p$upper - 2, p$upper + 1)) {
    a <- last_assessment(assess_june(
      f,
      june_orders(june_totals(c(events, NA), c(37, 3)))
    ))
    expect_identical(a$status, "incomplete_coverage")
    expect_equal(
      a$observed,
      list(events = events, resolved = 37, unresolved = 3, rate = events / 37)
    )
    expect_equal(a$bounds$worst, list(events = events, rate = events / 40))
    expect_equal(
      a$bounds$best,
      list(events = events + 3, rate = (events + 3) / 40)
    )
    # Try every way the three unknown outcomes could turn out.
    ways <- vapply(events + 0:3, verdict, character(2))
    settled <- apply(ways, 1, function(v) {
      if (length(unique(v)) == 1L) v[[1]] else "not_settled"
    })
    expect_identical(unlist(a$comparison), settled)
  }
})

test_that("people the results do not mention are unresolved", {
  f <- forecast_fixture()
  a <- last_assessment(assess_june(f, june_orders(june_totals(9, 30))))
  expect_identical(a$status, "incomplete_coverage")
  expect_equal(a$observed$unresolved, 10)
  expect_equal(a$bounds$best$events, 19)
  # With nothing known, the bounds are the whole range.
  a <- last_assessment(assess_june(f, june_orders(june_totals(NA, 40))))
  expect_null(a$observed$rate)
  expect_equal(c(a$bounds$worst$rate, a$bounds$best$rate), c(0, 1))
  expect_identical(a$comparison$interval, "not_settled")
})

test_that("a different cohort is flagged and never compared", {
  f <- forecast_fixture()
  judge <- function(..., import = list()) {
    results <- do.call(june_orders, c(list(june_totals(...)), import))
    a <- last_assessment(assess_june(f, results))
    expect_identical(a$status, "population_shifted")
    expect_null(a$comparison)
    expect_equal(a$observed$events, 30)
    expect_match(a$interpretation, "neither support nor contradict")
    vapply(a$changes, `[[`, "", "condition")
  }
  expect_identical(
    judge(30, population = "Partner accounts"),
    "eligible_population"
  )
  expect_identical(judge(30, offer = "Migration at $6,500"), "offer")
  expect_identical(judge(30, at = "2026-08-01T00:00:01Z"), "horizon")
  expect_identical(judge(30, at = "unknown"), "horizon")
  expect_identical(judge(30, trials = 41), "cohort_size")
  expect_identical(
    judge(
      c(20, 10),
      c(20, 21),
      population = c("Accounts on the legacy plan", "Partner accounts"),
      at = c("2026-07-20T00:00:00Z", "2026-08-01T12:00:00Z")
    ),
    c("eligible_population", "horizon", "cohort_size")
  )
  other <- import_cohorts(
    june_totals(30),
    source = "June orders",
    protocol = "Signed quotes",
    author = "Analyst",
    evidence_kind = "behavioral_observation",
    role = "assessment",
    exposure = "unseen"
  )
  a <- last_assessment(assess_june(f, other))
  expect_identical(a$changes[[1]]$observed, "Signed quotes")

  # A shifted cohort with unknown outcomes still reports its bounds.
  a <- last_assessment(assess_june(
    f,
    june_orders(june_totals(c(5, NA), c(20, 20), offer = "Free"))
  ))
  expect_identical(a$status, "population_shifted")
  expect_equal(a$bounds$best$events, 25)
  # An outcome that is not known has no time to be late.
  a <- last_assessment(assess_june(
    f,
    june_orders(june_totals(
      c(5, NA),
      c(20, 20),
      at = c("2026-07-20T00:00:00Z", "unknown")
    ))
  ))
  expect_identical(a$status, "incomplete_coverage")
})

test_that("interviews and results seen before cannot test a forecast", {
  f <- forecast_fixture()
  said <- june_orders(
    evidence_kind = "interview_or_survey",
    role = "exploration"
  )
  expect_error(
    assess_june(f, said),
    "What people did|what they did",
    class = "suppose_evidence_kind"
  )
  expect_error(
    assess_june(f, june_orders(role = "update")),
    "imported for update",
    class = "suppose_exposure"
  )
  expect_error(assess_june(f), "Attach results", class = "suppose_incomplete")

  # Imported, or already settled, when the forecast was frozen.
  f$clock$now <- "2026-05-20T00:00:00Z"
  early <- june_orders()
  f$clock$now <- "2026-08-02T00:00:00Z"
  expect_error(
    assess_june(f, early),
    "before the forecast was frozen",
    class = "suppose_exposure"
  )
  expect_error(
    assess_june(f, june_orders(june_totals(at = "2026-06-01T00:00:00Z"))),
    "settled before",
    class = "suppose_exposure"
  )
  expect_error(
    assess_june(f, june_orders(june_totals(at = "2026-09-01T00:00:00Z"))),
    "future",
    class = "suppose_time"
  )

  # Beside results that count, the others are listed and left out.
  other <- june_orders(
    transform(june_totals(40), cohort_id = "talks"),
    evidence_kind = "interview_or_survey",
    role = "exploration"
  )
  a <- last_assessment(assess_june(f, other, june_orders()))
  expect_equal(a$observed$events, 9)
  expect_length(a$excluded, 1)
  expect_match(a$excluded[[1]]$reason, "what people said")
})

test_that("named accounts and cohorts decide which results count", {
  ids <- sprintf("%03d", 1:4)
  units <- function(outcome, at = "2026-07-20T00:00:00Z") {
    june_orders(transform(unit_rows(outcome), observed_at = at))
  }
  f <- forecast_fixture(cohort_size = NULL, unit_ids = ids)
  expect_equal(f$record$forecasts[[1]]$cohort$size, 4)
  a <- last_assessment(assess_june(f, units(c(1, 0, 0, 1, 1, 1))))
  expect_identical(a$status, "completed")
  expect_equal(a$observed$events, 2)
  expect_equal(a$other_rows, 2)
  # A planned account that never appears is unresolved.
  a <- last_assessment(assess_june(f, units(c(1, 0, 0))))
  expect_equal(a$observed$unresolved, 1)
  # Totals cannot say what the named accounts did.
  expect_error(assess_june(f, june_orders()), "names people or accounts")

  # Two forecasts can share a source when each names its cohort.
  f <- forecast_fixture(cohort_ids = "c1")
  a <- last_assessment(assess_june(
    f,
    june_orders(june_totals(c(9, 30), c(40, 50)))
  ))
  expect_identical(a$status, "completed")
  expect_equal(a$observed$events, 9)
  expect_equal(a$other_rows, 1)
  # Without names, both would count, and the cohort is too large.
  f <- forecast_fixture()
  expect_error(
    assess_june(f, june_orders(), units(c(1, 0))),
    "twice",
    class = "suppose_duplicate"
  )
})

test_that("a forecast is assessed once it closes, and again when results arrive", {
  f <- forecast_fixture()
  f$clock$now <- "2026-07-25T00:00:00Z"
  partial <- june_orders(june_totals(c(6, NA), c(30, 10)))
  expect_error(assess_june(f, partial), "deadline", class = "suppose_horizon")
  f$clock$now <- "2026-08-02T00:00:00Z"
  x <- assess_june(f, partial)
  first <- last_assessment(x)
  expect_identical(first$status, "incomplete_coverage")
  again <- function(x) {
    assess_forecast(x, first$commitment_id, "Analyst", "Late")
  }
  expect_error(again(x), class = "suppose_duplicate")

  f$clock$now <- "2026-08-10T00:00:00Z"
  late <- june_orders(transform(june_totals(3, 10), cohort_id = "c2"))
  x <- again(record_cohorts(x, late, "The rest"))
  second <- last_assessment(x)
  expect_identical(second$status, "completed")
  expect_equal(second$observed$events, 9)
  expect_identical(second$supersedes, first$id)
  expect_identical(x$forecast_assessments[[1]], first)
  expect_identical(x$forecasts, f$record$forecasts)
})

test_that("a plan can be corrected only before its deadline", {
  f <- forecast_fixture()
  old <- f$record$forecasts[[1]]$id
  freeze <- function(x, ...) {
    freeze_forecast(x, f$prior$id, replaces = old, ...)
  }
  later <- "2026-10-01T00:00:00Z"
  expect_error(freeze(f$record, horizon = later), class = "suppose_horizon")
  f$clock$now <- "2026-06-15T00:00:00Z"
  x <- freeze(f$record, cohort_size = 50)
  expect_identical(x$forecasts[[1]], f$record$forecasts[[1]])
  expect_identical(x$forecasts[[2]]$replaces, old)
  expect_error(freeze(x), "replaced", class = "suppose_revision")
  expect_error(freeze_forecast(x, f$prior$id, replaces = "x"), "Choose")
  f$clock$now <- "2026-08-02T00:00:00Z"
  f$record <- x
  expect_error(
    assess_june(f, june_orders()),
    "was replaced",
    class = "suppose_revision"
  )
})

test_that("a forecast cannot be replaced once its results are coming in", {
  attach <- function(f, results) {
    f$clock$now <- "2026-06-15T00:00:00Z"
    x <- record_cohorts(f$record, results(), "First results")
    function(...) {
      freeze_forecast(x, f$prior$id, replaces = x$forecasts[[1]]$id, ...)
    }
  }
  refused <- function(replace, ...) {
    expect_error(replace(...), "already holds", class = "suppose_exposure")
  }
  units <- function(outcome, ...) {
    june_orders(
      transform(unit_rows(outcome), observed_at = "2026-06-10T00:00:00Z"),
      ...
    )
  }
  ids <- c("001", "002")

  # Account 001 is known, and the new forecast leaves it out.
  named <- forecast_fixture(cohort_size = NULL, unit_ids = ids)
  replace <- attach(named, function() units(c(1, NA)))
  refused(replace, cohort_size = NULL, unit_ids = c("002", "003"))
  # Totals from the source may include the named accounts.
  replace <- attach(named, function() {
    june_orders(june_totals(3, 10, at = "2026-06-10T00:00:00Z"))
  })
  refused(replace)

  # The same without names, whatever the results were imported for.
  f <- forecast_fixture()
  for (role in c("assessment", "exploration")) {
    refused(attach(f, function() units(c(0, NA), role = role)))
  }

  # Nothing is known about the cohort yet.
  expect_length(
    attach(named, function() units(c(NA, NA, 1)))()$forecasts,
    2
  )
  expect_length(attach(f, function() units(c(NA, NA)))()$forecasts, 2)
  # These were settled before the forecast, or come from somewhere else.
  old <- function() june_orders(june_totals(at = "2026-05-20T00:00:00Z"))
  expect_length(attach(f, old)()$forecasts, 2)
  elsewhere <- function() units(c(1, 0), source = "Pilot orders")
  expect_length(attach(f, elsewhere)()$forecasts, 2)
})

test_that("forecasts and assessments survive a round trip", {
  f <- forecast_fixture()
  x <- assess_june(f, june_orders(june_totals(c(6, NA), c(30, 10))))
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  reopened <- read_record(path)
  expect_identical(json_data(reopened), json_data(x))
  expect_s3_class(reopened$forecasts[[1]], "suppose_forecast")
  expect_s3_class(
    reopened$forecast_assessments[[1]],
    "suppose_forecast_assessment"
  )
  late <- june_orders(transform(june_totals(3, 10), cohort_id = "c2"))
  y <- assess_forecast(
    record_cohorts(reopened, late, "The rest"),
    x$forecasts[[1]]$id,
    "Analyst",
    "Late"
  )
  expect_identical(last_assessment(y)$status, "completed")
  summary <- record_summary(reopened)
  expect_length(summary$forecasts, 1)
  expect_identical(
    summary$forecast_assessments[[1]]$status,
    "incomplete_coverage"
  )

  # The same for a forecast from a model, with named accounts.
  world <- suppose_model_example("conversion")
  f$clock$now <- "2026-06-01T00:00:00Z"
  x <- record_model_world(f$before, world) |>
    freeze_forecast(
      world$id,
      scenario = 3,
      offer = "2% discount",
      cohort_size = NULL,
      unit_ids = "one"
    )
  write_record(x, path, overwrite = TRUE)
  expect_identical(json_data(read_record(path)), json_data(x))
})

test_that("altered forecasts and assessments are refused", {
  f <- forecast_fixture()
  x <- assess_june(f, june_orders())
  tampered <- function(collection, change) {
    x[[collection]][[1]] <- reseal(change(x[[collection]][[1]]))
    x
  }
  edited <- x
  edited$forecasts[[1]]$prediction$upper <- 40
  expect_error(validate_record(edited), class = "suppose_integrity")
  # Sealed again: a wider interval, a later deadline, and a kinder verdict.
  wider <- tampered("forecasts", function(forecast) {
    forecast$prediction$upper <- 40
    forecast
  })
  expect_error(validate_record(wider), "does not match what it was based on")
  kinder <- tampered("forecast_assessments", function(a) {
    a$observed$events <- 20
    a
  })
  expect_error(validate_record(kinder), "does not match its results")
  hidden <- tampered("forecast_assessments", function(a) {
    a$considered_ids <- "elsewhere"
    a
  })
  expect_error(validate_record(hidden), class = "suppose_revision")
  early <- tampered("forecast_assessments", function(a) {
    a$assessed_at <- "2026-07-01T00:00:00Z"
    a
  })
  expect_error(validate_record(early), class = "suppose_revision")
  # A forecast that was assessed cannot be made to look replaced.
  f$clock$now <- "2026-06-15T00:00:00Z"
  retired <- freeze_forecast(x, f$prior$id, cohort_size = 50)
  retired$forecasts[[2]]$replaces <- x$forecasts[[1]]$id
  retired$forecasts[[2]] <- reseal(retired$forecasts[[2]])
  expect_error(validate_record(retired), class = "suppose_revision")
  old <- x
  old$schema_version <- 16
  expect_error(validate_record(old), class = "suppose_record")
})

test_that("the assistant and the host can see open and assessed forecasts", {
  f <- forecast_fixture(cohort_size = NULL, unit_ids = sprintf("%03d", 1:3))
  x <- f$record
  open <- host_open_tests(x)
  expect_identical(open[[1]]$kind, "forecast")
  expect_identical(open[[1]]$deadline, "2026-08-01T00:00:00Z")
  item <- forecast_inventory(x)[[1]]
  expect_null(item$latest_assessment)
  expect_equal(item$forecast$cohort$size, 3)
  expect_null(item$forecast$cohort$ids)

  x <- record_cohorts(
    x,
    june_orders(transform(
      unit_rows(c(1, 0, NA)),
      observed_at = "2026-07-20T00:00:00Z"
    )),
    "Results"
  )
  f$clock$now <- "2026-08-03T00:00:00Z"
  y <- assess_forecast(x, x$forecasts[[1]]$id, "Analyst", "Closed")
  expect_length(host_open_tests(y), 0)
  store <- host_store(withr::local_tempdir())
  key <- host_key("ada", "adoption", "c-1", "tab-1", NULL)
  host_record_write(store, key, "r-adoption", y)
  host_open_record(store, key, "r-adoption")
  doc <- host_state(store, key)
  expect_identical(doc$retained$forecasts, 1L)
  expect_identical(doc$retained$forecasts_assessed, 1L)
  expect_identical(doc$last_decision$what, "assessed a forecast")
  expect_identical(doc$last_decision$outcome, "incomplete_coverage")
  items <- host_read_inquiry(store, key, "forecasts", page_chars = 1e6)$items
  expect_identical(
    items[[1]]$latest_assessment$status,
    "incomplete_coverage"
  )
  s <- new_proposal_session(function() y, general = TRUE)
  s$begin("Review the current record")
  context <- inquiry_context_summary(s$request)
  expect_equal(context$retained_counts[["forecasts"]], 1)
  expect_length(context$latest_forecasts, 1)
})

test_that("printed forecasts and assessments explain the comparison", {
  prior <- rate_prior(
    adoption_claim(),
    rate_judgment(
      "Migration at $5,000",
      c(0.10, 0.30),
      c(0.05, 0.95),
      author = "Product lead",
      answer = "My 90% interval."
    )
  )
  f <- forecast_fixture(prior = prior)
  # IDs depend on the time a belief was fitted, which the clock fixes here only
  # after the fact.
  hide_ids <- function(lines) gsub("[0-9a-f]{12}", "<id>", lines)
  world <- suppose_model_example("conversion")
  f$clock$now <- "2026-06-01T00:00:00Z"
  modeled <- record_model_world(f$before, world) |>
    freeze_forecast(world$id, scenario = 16, offer = "10% discount")
  f$clock$now <- "2026-08-02T00:00:00Z"
  said <- june_orders(
    transform(june_totals(40), cohort_id = "talks"),
    evidence_kind = "interview_or_survey",
    role = "exploration"
  )
  expect_snapshot(
    {
      f$record$forecasts[[1]]
      modeled$forecasts[[1]]
      last_assessment(assess_june(f, june_orders()))
      last_assessment(assess_june(f, said, june_orders(june_totals(6, 37))))
      last_assessment(assess_june(
        f,
        june_orders(june_totals(12, offer = "Migration at $4,000"))
      ))
      assess_june(f, june_orders())
    },
    transform = hide_ids
  )
})
