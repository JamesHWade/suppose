adoption_claim <- function(threshold = 0.2) {
  claim(
    "At least 20% of eligible accounts will buy the migration service.",
    author = "Product lead",
    target = "Share of eligible accounts that buy within 60 days",
    scope = "Accounts on the legacy plan, offered the service at $5,000",
    threshold = threshold
  )
}

# A judgment that holds exactly the quantiles of Beta(alpha, beta).
beta_judgment <- function(
  alpha,
  beta,
  offer = "Migration at $5,000",
  probabilities = c(0.05, 0.95)
) {
  rate_judgment(
    offer,
    values = stats::qbeta(probabilities, alpha, beta),
    probabilities = probabilities,
    author = "Product lead",
    answer = "Synthetic"
  )
}

adoption_prior <- function(alpha = 8, beta = 32, ...) {
  rate_prior(adoption_claim(), beta_judgment(alpha, beta, ...))
}

two_offer_prior <- function(first = c(8, 32), second = c(9, 21)) {
  rate_prior(
    adoption_claim(),
    list(
      beta_judgment(first[1], first[2]),
      beta_judgment(second[1], second[2], offer = "Migration at $3,500")
    )
  )
}

cohort_rows <- function(
  events = c(14, 9),
  trials = c(60, 55),
  offer = "Migration at $5,000",
  population = "Accounts on the legacy plan"
) {
  data.frame(
    cohort_id = paste0("c", seq_along(events)),
    events = events,
    trials = trials,
    eligible_population = population,
    offer = offer,
    observed_at = "2026-05-31T00:00:00Z"
  )
}

unit_rows <- function(outcome, offer = "Migration at $5,000") {
  data.frame(
    unit_id = sprintf("%03d", seq_along(outcome)),
    outcome = outcome,
    eligible_population = "Accounts on the legacy plan",
    offer = offer,
    observed_at = "unknown"
  )
}

cohort_import <- function(
  data = cohort_rows(),
  evidence_kind = "behavioral_observation",
  role = "update",
  exposure = "unseen",
  source = "Orders export"
) {
  import_cohorts(
    data,
    source = source,
    protocol = "Paid orders within 60 days",
    author = "Analyst",
    evidence_kind = evidence_kind,
    role = role,
    exposure = exposure
  )
}

# A record with a belief, two sets of results, an update and a scenario.
adoption_record <- function() {
  prior <- adoption_prior()
  orders <- cohort_import()
  updated <- update_rate(prior, orders, independent = TRUE)
  scenario <- rate_scenario(
    updated,
    "Higher price",
    cohort_size = 120,
    conditions = c(price = "$6,500"),
    assumed_rate = 0.12
  )
  keep <- function(x, result, reason) {
    record_rate(x, result, "Product lead", reason, reviewed = TRUE)
  }
  interviews <- cohort_import(
    unit_rows(c(1, 1, 0, NA)),
    evidence_kind = "interview_or_survey",
    role = "exploration",
    exposure = "prior",
    source = "Customer interviews"
  )
  elicitation_record(prior$claim, "adoption") |>
    record_cohorts(interviews, "Shaped the belief") |>
    keep(prior, "What we expect") |>
    record_cohorts(orders, "First two cohorts") |>
    keep(updated, "After two cohorts") |>
    keep(scenario, "Would a higher price still work?")
}

# Changes a saved result and seals it again, as a careful forger would.
reseal <- function(x, type = x$type) {
  x <- unclass(x)
  x$id <- NULL
  seal(x[setdiff(names(x), "type")], type)
}

# A forecast of 40 accounts frozen on 1 June, with the clock moved past its
# deadline of 1 August.
forecast_fixture <- function(
  ...,
  prior = adoption_prior(),
  env = parent.frame()
) {
  clock <- new.env(parent = emptyenv())
  clock$now <- "2026-05-01T00:00:00Z"
  testthat::local_mocked_bindings(now_utc = function() clock$now, .env = env)
  x <- elicitation_record(prior$claim, "adoption") |>
    record_rate(prior, "Product lead", "What we expect", reviewed = TRUE)
  clock$now <- "2026-06-01T00:00:00Z"
  before <- x
  x <- freeze_forecast(x, prior$id, ...)
  clock$now <- "2026-08-02T00:00:00Z"
  list(record = x, before = before, prior = prior, clock = clock)
}

freeze_forecast <- function(x, basis_id, ...) {
  args <- utils::modifyList(
    list(
      eligible_population = "Accounts on the legacy plan",
      cohort_size = 40,
      source = "June orders",
      protocol = "Paid orders within 60 days",
      horizon = "2026-08-01T00:00:00Z",
      author = "Product lead",
      reason = "The first full cohort",
      independent = TRUE,
      outcomes_unseen = TRUE
    ),
    list(...)
  )
  do.call(commit_forecast, c(list(x, basis_id), args))
}

june_orders <- function(
  data = june_totals(),
  role = "assessment",
  source = "June orders",
  ...
) {
  cohort_import(data, role = role, source = source, ...)
}

june_totals <- function(
  events = 9,
  trials = 40,
  ...,
  at = "2026-07-20T00:00:00Z"
) {
  transform(cohort_rows(events, trials, ...), observed_at = at)
}

assess_june <- function(f, ..., reason = "Closed") {
  x <- f$record
  for (results in list(...)) {
    x <- record_cohorts(x, results, "Results")
  }
  assess_forecast(x, x$forecasts[[1]]$id, "Analyst", reason)
}

last_assessment <- function(x) {
  utils::tail(x$forecast_assessments, 1)[[1]]
}
