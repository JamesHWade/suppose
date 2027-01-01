migration_case <- function(x, penalty = 30, price = 0.25, ...) {
  compare_migration(x, penalty, price, "Product lead", "Avoid overbooking", ...)
}

test_that("information is worth the decisions it changes, using pilot orders once", {
  x <- suppose_worked_example("migration")
  d <- migration_case(x)
  info <- d$information
  m <- d$model
  prior <- x$rates[[1]]$result$offers[[1]]
  p <- pbeta(0.2, prior$alpha + 14, prior$beta + 46, lower.tail = FALSE)
  expect_equal(m$adoption, p)
  expect_identical(m$cohort_id, x$cohorts[[2]]$data$id)
  expect_identical(m$claim_id, x$revisions[[1]]$claim$id)
  expect_identical(m$update_id, x$rates[[2]]$result$id)
  expect_identical(m$capacity$threshold, 20)
  expect_gt(p * (1 - p), m$staffed * (1 - m$staffed))
  expect_equal(
    info$current$points,
    list(launch = 2 + 7 * p, pilot = 8 * p - 2, defer = 0)
  )
  expect_identical(c(info$below, info$meets), c("launch", "launch"))
  expect_equal(d$rows$orders$gross, 0)
  expect_equal(sum(vapply(info$orders, \(o) o$probability, 0)), 1)
  expect_equal(sum(vapply(info$orders, \(o) o$adoption * o$probability, 0)), p)
  # In 18% of cases we see a warning. Half of those are false alarms.
  expect_equal(info$staffing[[1]]$staffed, 0.5)
  expect_equal(info$staffing[[1]]$probability, 0.18)
  expect_identical(vapply(info$staffing, \(o) o$best, ""), c("pilot", "launch"))
  benefit <- 0.18 * ((8 * p - 2) - (5 + 7 * p - 15))
  expect_equal(d$rows$roster$gross, benefit)
  expect_equal(d$rows$roster$net, benefit - 0.5)
  expect_identical(d$recommended, c("roster", "call"))
  expect_identical(d$status, "tie")

  # Near the action boundary some order counts can also change the decision.
  near <- migration_case(x, 65)
  expect_gt(near$rows$orders$gross, 0)
  expect_equal(near$rows$orders$gross, 0.005173719, tolerance = 1e-6)
  tied <- migration_case(x, (7 - p) / 0.1)
  expect_setequal(tied$information$current$best, c("launch", "pilot"))
})

test_that("a constraint, a costly check and missing assumptions give different answers", {
  x <- suppose_worked_example("migration")
  blocked <- migration_case(x, hours = 1)
  costly <- migration_case(x, price = 1)
  no_rate <- migration_case(x, price = NULL)
  unknown <- migration_case(x, staffed = NULL)
  expect_identical(blocked$status, "infeasible")
  expect_identical(costly$status, "no_net_benefit")
  expect_identical(no_rate$status, "missing_tradeoff")
  expect_identical(unknown$status, "missing_model")
  expect_identical(costly$recommended, "none")
  expect_identical(blocked$recommended, "none")
  expect_equal(blocked$rows$roster$gross, costly$rows$roster$gross)
  expect_gt(no_rate$rows$roster$gross, 0)
  expect_null(no_rate$rows$roster$net)
  expect_null(unknown$information)
  expect_null(unknown$rows$roster$gross)
  expect_length(no_rate$recommended, 0)
  expect_length(unknown$recommended, 0)
  for (d in list(blocked, costly, no_rate, unknown)) {
    saved <- record_migration_choice(x, d, "none", "A", "Wait", "defer", TRUE)
    path <- withr::local_tempfile()
    write_record(saved, path)
    reopened <- read_record(path)$migration_reviews[[1]]$comparison
    expect_identical(json_data(reopened), json_data(d))
    expect_identical(reopened$recommended, d$recommended)
  }
  expect_condition(
    record_migration_choice(
      x,
      blocked,
      "roster",
      "A",
      "No time",
      reviewed = TRUE
    ),
    class = "suppose_reference"
  )
})

test_that("preferences can reverse the choice without changing forecasts or claims", {
  x <- suppose_worked_example("migration")
  first <- migration_case(x)
  save <- function(x, d) {
    record_migration_choice(
      x,
      d,
      "none",
      "Reviewer",
      "Wait for the hiring freeze to end",
      "defer",
      TRUE
    )
  }
  y <- save(x, first)
  expect_setequal(setdiff(names(y), names(x)), "migration_reviews")
  unchanged <- setdiff(names(x), "schema_version")
  expect_identical(y[unchanged], x[unchanged])
  expect_condition(save(y, first), class = "suppose_stale")
  second <- migration_case(y, 70)
  expect_identical(second$model, first$model)
  expect_false(identical(first$preference$id, second$preference$id))
  expect_identical(second$information$current$best, "pilot")
  z <- record_migration_choice(
    y,
    second,
    "call",
    "Reviewer",
    "Ask the team",
    reviewed = TRUE
  )
  path <- withr::local_tempfile()
  write_record(z, path)
  reopened <- read_record(path)
  expect_identical(json_data(reopened), json_data(z))
  history <- reopened$migration_reviews
  expect_length(history, 2)
  expect_identical(history[[1]]$comparison$recommended, c("roster", "call"))
  expect_identical(history[[1]]$choice, "none")
  expect_identical(history[[1]]$action, "defer")
  expect_identical(history[[1]]$reason, "Wait for the hiring freeze to end")
  expect_identical(history[[2]]$choice, "call")
  expect_null(history[[2]]$action)
  expect_null(reopened$research_designs)
  for (field in c(
    "revisions",
    "rates",
    "cohorts",
    "forecasts",
    "forecast_assessments"
  )) {
    expect_identical(json_data(reopened[[field]]), json_data(x[[field]]))
  }
  reopened$migration_reviews[[1]]$choice <- "call"
  expect_condition(validate_record(reopened), class = "suppose_integrity")
})

test_that("the worked case rejects stale reviews, edits and unrelated records", {
  x <- suppose_worked_example("migration")
  d <- migration_case(x)
  expect_condition(
    migration_case(suppose_example(1)),
    class = "suppose_reference"
  )
  expect_condition(
    record_migration_choice(x, d, "call", "A", "Test"),
    class = "suppose_review"
  )
  expect_condition(
    record_migration_choice(x, d, "none", "A", "Test", reviewed = TRUE),
    class = "suppose_input"
  )
  newer <- record_revision(
    x,
    revise_claim(
      x$revisions[[1]]$claim,
      "A",
      "New offer",
      scope = "Other service"
    ),
    reason = "Different price"
  )
  expect_condition(
    record_migration_choice(newer, d, "call", "A", "Test", reviewed = TRUE),
    class = "suppose_stale"
  )
  expect_condition(migration_case(newer), class = "suppose_stale")
  orders <- import_cohorts(
    data.frame(
      cohort_id = "fresh",
      events = 3,
      trials = 10,
      eligible_population = "Accounts on the legacy plan",
      offer = "Migration service at $5,000",
      observed_at = "2025-12-31T12:00:00Z"
    ),
    source = "December orders",
    protocol = "Paid orders within 60 days",
    author = "A",
    evidence_kind = "behavioral_observation",
    role = "update",
    exposure = "unseen"
  )
  extended <- record_cohorts(x, orders, "Fresh orders")
  expect_condition(
    record_migration_choice(extended, d, "call", "A", "Test", reviewed = TRUE),
    class = "suppose_stale"
  )
  # Reopening the historical question still uses only April's evidence.
  expect_identical(migration_case(extended)$model, d$model)
  revised <- update_rate(
    x$rates[[1]]$result,
    list(x$cohorts[[2]]$data, orders),
    independent = TRUE
  )
  updated <- record_rate(
    extended,
    revised,
    "A",
    "Fresh orders",
    reviewed = TRUE
  )
  expect_condition(migration_case(updated), class = "suppose_stale")
  d$preference$penalty <- 0
  expect_condition(
    record_migration_choice(x, d, "call", "A", "Test", reviewed = TRUE),
    class = "suppose_integrity"
  )
})
