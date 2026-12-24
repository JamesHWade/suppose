test_that("an update adds the events and non-events to the belief", {
  prior <- adoption_prior(8, 32)
  u <- update_rate(prior, cohort_import(), independent = TRUE)
  a <- prior$offers[[1]]$alpha
  b <- prior$offers[[1]]$beta
  new <- u$offers[[1]]
  expect_equal(c(new$alpha, new$beta), c(a + 23, b + 115 - 23))
  expect_equal(c(new$events, new$trials, new$cohorts), c(23, 115, 2))
  expect_equal(new$rate$mean, (a + 23) / (a + b + 115))
  # Bayes' rule on a grid, without the shortcut.
  grid <- (seq_len(20000) - 0.5) / 20000
  weight <- stats::dbeta(grid, a, b) * stats::dbinom(23, 115, grid)
  weight <- weight / sum(weight)
  expect_equal(new$rate$mean, sum(grid * weight), tolerance = 1e-6)
  expect_equal(
    new$rate$probability_at_least,
    sum(weight[grid >= 0.2]),
    tolerance = 1e-3
  )
  # The belief it started from is only referred to.
  expect_identical(u$prior_id, prior$id)
  expect_identical(new$prior, list(alpha = a, beta = b))
})

test_that("the split of the results into cohorts does not change the update", {
  prior <- adoption_prior()
  shapes <- function(...) {
    u <- update_rate(prior, ..., independent = TRUE)
    unlist(u$offers[[1]][c("alpha", "beta")])
  }
  together <- shapes(cohort_import(cohort_rows(5, 20)))
  expect_equal(shapes(cohort_import(cohort_rows(c(2, 3), c(12, 8)))), together)
  expect_equal(shapes(cohort_import(unit_rows(rep(0:1, c(15, 5))))), together)
  expect_equal(
    shapes(list(
      cohort_import(cohort_rows(1, 5)),
      cohort_import(unit_rows(rep(0:1, c(11, 4))), source = "Other export")
    )),
    together
  )
})

test_that("an updated belief predicts the next cohort", {
  prior <- adoption_prior()
  u <- update_rate(prior, cohort_import(), independent = TRUE)
  out <- predict_rate(u, 40)
  expect_identical(out$basis_id, u$id)
  expect_identical(out$claim_id, prior$claim$id)
  expect_equal(out$threshold, 0.2)
  a <- u$offers[[1]]$alpha
  b <- u$offers[[1]]$beta
  k <- 8:40
  expect_equal(
    out$offers[[1]]$cohort$probability_at_least,
    sum(choose(40, k) * beta(a + k, b + 40 - k) / beta(a, b))
  )
  expect_s3_class(rate_scenario(u, "Pilot", 25), "suppose_rate_scenario")
})

test_that("each offer learns only from its own results", {
  prior <- two_offer_prior()
  rows <- cohort_rows(c(4, 9), c(20, 30), offer = c("standard", "discount"))
  offers <- c(
    standard = "Migration at $5,000",
    discount = "Migration at $3,500"
  )
  u <- update_rate(prior, cohort_import(rows), offers, independent = TRUE)
  gained <- vapply(
    1:2,
    function(i) {
      c(
        u$offers[[i]]$alpha - prior$offers[[i]]$alpha,
        u$offers[[i]]$beta - prior$offers[[i]]$beta
      )
    },
    numeric(2)
  )
  expect_equal(gained, cbind(c(4, 16), c(9, 21)))
  expect_false(is.null(predict_rate(u, 50)$comparison))

  # An offer nobody was shown yet keeps its belief.
  u <- update_rate(
    prior,
    cohort_import(rows[1, ]),
    offers["standard"],
    independent = TRUE
  )
  expect_equal(u$offers[[2]]$alpha, prior$offers[[2]]$alpha)
  expect_identical(
    u$offers[[2]]$prior_predictive_conflict$status,
    "insufficient_data"
  )

  look <- function(...) {
    update_rate(prior, cohort_import(rows), ..., independent = TRUE)
  }
  expect_error(look(), "standard", class = "suppose_offer")
  expect_error(look(offers["standard"]), "discount", class = "suppose_offer")
  expect_error(
    look(c(standard = "Migration at $5,000", discount = "Free")),
    "discount",
    class = "suppose_offer"
  )
  expect_error(look(unname(offers)), "Name each")
})

test_that("interviews and results behind the belief never update it", {
  prior <- adoption_prior()
  refused <- function(..., class) {
    expect_error(
      update_rate(prior, cohort_import(...), independent = TRUE),
      class = class
    )
  }
  refused(
    evidence_kind = "interview_or_survey",
    role = "exploration",
    class = "suppose_evidence_kind"
  )
  refused(role = "exploration", exposure = "prior", class = "suppose_exposure")
  refused(role = "assessment", class = "suppose_exposure")
})

test_that("nobody is counted twice", {
  prior <- adoption_prior()
  orders <- cohort_import()
  look <- function(...) update_rate(prior, ..., independent = TRUE)
  expect_error(update_rate(prior, orders), class = "suppose_independence")
  expect_error(look(list(orders, orders)), class = "suppose_duplicate")
  # The same export, once as totals and once as single accounts.
  expect_error(
    look(list(orders, cohort_import(unit_rows(c(1, 0))))),
    "as totals and as single units",
    class = "suppose_duplicate"
  )
  # Updating an update could repeat its results.
  expect_error(
    update_rate(look(orders), orders, independent = TRUE),
    "original belief",
    class = "suppose_revision"
  )
})

test_that("outcomes that are not known yet are left out and reported", {
  prior <- adoption_prior()
  look <- function(data) {
    update_rate(prior, cohort_import(data), independent = TRUE)
  }
  u <- look(unit_rows(c(1, 0, 0, NA)))
  expect_equal(u$offers[[1]]$trials, 3)
  expect_equal(u$offers[[1]]$missing, 1)
  expect_match(u$notes, "1 outcome is not known yet")
  u <- look(cohort_rows(c(4, NA), c(10, 30)))
  expect_match(u$notes, "30 outcomes are not known yet")
  expect_length(look(cohort_rows())$notes, 0)
  expect_error(look(unit_rows(c(NA, NA))), class = "suppose_incomplete")
})

test_that("a result that arrives later replaces the missing one", {
  prior <- adoption_prior()
  first <- cohort_import(cohort_rows(c(4, NA), c(10, 30)))
  second <- cohort_import(transform(
    cohort_rows(6, 30),
    cohort_id = "c2"
  ))
  u <- update_rate(prior, list(first, second), independent = TRUE)
  expect_equal(
    unlist(u$offers[[1]][c("events", "trials", "missing", "cohorts")]),
    c(events = 10, trials = 40, missing = 0, cohorts = 2)
  )
  expect_length(u$notes, 0)

  # The same for single accounts, even when every early row gives way.
  waiting <- cohort_import(unit_rows(c(NA, NA)))
  known <- cohort_import(unit_rows(c(1, 0)))
  u <- update_rate(prior, list(waiting, known), independent = TRUE)
  expect_equal(u$offers[[1]]$trials, 2)
  expect_equal(u$offers[[1]]$missing, 0)
  # A row that is still waiting counts once.
  u <- update_rate(
    prior,
    list(waiting, cohort_import(unit_rows(c(NA, 1)))),
    independent = TRUE
  )
  expect_equal(u$offers[[1]]$missing, 1)

  x <- elicitation_record(prior$claim) |>
    record_cohorts(first, "One cohort is still open") |>
    record_cohorts(second, "It closed")
  expect_length(x$cohorts, 2)
  # A known result cannot be replaced, or withdrawn.
  for (events in c(7, NA)) {
    changed <- cohort_import(transform(
      cohort_rows(events, 30),
      cohort_id = "c2"
    ))
    expect_error(
      record_cohorts(x, changed, "Correction"),
      class = "suppose_duplicate"
    )
  }
})

test_that("the same accounts can be interviewed and then observed", {
  prior <- adoption_prior()
  said <- cohort_import(
    unit_rows(c(1, 1)),
    evidence_kind = "interview_or_survey",
    role = "exploration"
  )
  did <- cohort_import(unit_rows(c(0, 1)))
  x <- elicitation_record(prior$claim) |>
    record_cohorts(said, "What they said") |>
    record_cohorts(did, "What they did")
  expect_length(x$cohorts, 2)
  # Each kind of result still counts once.
  for (again in list(said, did)) {
    expect_error(
      record_cohorts(x, again, "Again"),
      class = "suppose_duplicate"
    )
  }
})

test_that("results from more than one population are pointed out", {
  rows <- cohort_rows(population = c("Legacy plan", "Partner accounts"))
  u <- update_rate(adoption_prior(), cohort_import(rows), independent = TRUE)
  expect_identical(
    u$eligible_populations,
    c("Legacy plan", "Partner accounts")
  )
  expect_match(u$notes, "2 eligible populations")
})

test_that("surprising results are flagged against the original belief", {
  prior <- adoption_prior(8, 32)
  check <- function(events, trials) {
    u <- update_rate(
      prior,
      cohort_import(cohort_rows(events, trials)),
      independent = TRUE
    )
    u$offers[[1]]$prior_predictive_conflict
  }
  expect_identical(check(23, 115)$status, "not_flagged")
  high <- check(45, 60)
  expect_identical(high$status, "prior_data_conflict")
  tail <- stats::integrate(
    function(r) {
      stats::pbinom(44, 60, r, lower.tail = FALSE) * stats::dbeta(r, 8, 32)
    },
    0,
    1,
    rel.tol = 1e-10
  )$value
  expect_equal(high$tail_area, 2 * tail, tolerance = 1e-4)
  # A result that is as expected cannot be more likely than certain.
  expect_lte(check(12, 60)$tail_area, 1)
})

test_that("cohorts that differ by more than chance are flagged", {
  common <- function(events, trials, level = 0.01) {
    common_rate_check(events, trials, level)
  }
  events <- c(10, 30)
  trials <- c(100, 100)
  out <- common(events, trials)
  reference <- stats::chisq.test(
    cbind(events, trials - events),
    correct = FALSE
  )
  expect_equal(out$statistic, unname(reference$statistic))
  expect_equal(out$tail_area, reference$p.value)
  expect_identical(out$status, "cohorts_differ")
  expect_identical(common(c(18, 22), trials)$status, "not_flagged")
  # The test needs two cohorts and enough expected events.
  expect_identical(common(10, 100)$status, "insufficient_data")
  expect_identical(common(c(10, 0), c(100, 0))$status, "insufficient_data")
  expect_identical(common(c(0, 3), c(10, 10))$status, "insufficient_data")
  expect_identical(common(c(0, 0), c(50, 50))$status, "insufficient_data")
})

test_that("a record keeps beliefs, results, updates and scenarios", {
  x <- adoption_record()
  expect_equal(x$schema_version, 16)
  expect_identical(
    vapply(x$rates, `[[`, "", "kind"),
    c("belief", "update", "scenario")
  )
  # The belief is still there, unchanged, beside the update.
  expect_identical(x$rates[[2]]$result$prior_id, x$rates[[1]]$result$id)

  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  reopened <- read_record(path)
  expect_identical(json_data(reopened), json_data(x))
  for (i in seq_along(x$rates)) {
    expect_identical(
      class(reopened$rates[[i]]$result),
      class(x$rates[[i]]$result)
    )
  }
  # What was reopened can be used and extended.
  updated <- reopened$rates[[2]]$result
  expect_equal(
    predict_rate(updated, 50)$offers,
    predict_rate(x$rates[[2]]$result, 50)$offers
  )
  again <- update_rate(
    reopened$rates[[1]]$result,
    reopened$cohorts[[2]]$data,
    independent = TRUE
  )
  expect_equal(again$offers, x$rates[[2]]$result$offers)
  summary <- record_summary(reopened)
  expect_length(summary$rates, 3)
  expect_identical(
    summary$cohorts[[1]]$data$evidence_kind,
    "interview_or_survey"
  )
  # A record without rates keeps its older schema.
  expect_equal(elicitation_record(adoption_claim())$schema_version, 1)
})

test_that("two offers and missing results survive a round trip", {
  prior <- two_offer_prior()
  rows <- cohort_rows(c(4, NA), c(20, 30), offer = c("standard", "discount"))
  results <- cohort_import(rows)
  u <- update_rate(
    prior,
    results,
    c(standard = "Migration at $5,000", discount = "Migration at $3,500"),
    independent = TRUE
  )
  x <- elicitation_record(prior$claim) |>
    record_rate(prior, "Product lead", "Two prices", reviewed = TRUE) |>
    record_cohorts(results, "One price so far") |>
    record_rate(u, "Product lead", "Partial results", reviewed = TRUE)
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  expect_identical(json_data(read_record(path)), json_data(x))
})

test_that("a result is kept only after what it depends on", {
  prior <- adoption_prior()
  orders <- cohort_import()
  u <- update_rate(prior, orders, independent = TRUE)
  x <- elicitation_record(prior$claim)
  keep <- function(x, result) {
    record_rate(x, result, "Product lead", "Because", reviewed = TRUE)
  }
  expect_error(keep(x, u), "belief", class = "suppose_revision")
  expect_error(
    keep(x, rate_scenario(prior, "Pilot", 25)),
    "belief",
    class = "suppose_revision"
  )
  x <- keep(x, prior)
  expect_error(keep(x, u), "cohort results", class = "suppose_revision")
  x <- keep(record_cohorts(x, orders, "Orders"), u)
  expect_length(x$rates, 2)
  expect_error(keep(x, u), class = "suppose_duplicate")
  expect_error(
    record_cohorts(x, cohort_import(exposure = "explored"), "Again"),
    "twice",
    class = "suppose_duplicate"
  )
  expect_error(
    record_rate(x, rate_scenario(u, "Pilot", 25), "Product lead", "Because"),
    class = "suppose_review"
  )
  expect_error(keep(x, predict_rate(u, 25)), "Supply a result")
  expect_error(keep(x, "a belief"), "Supply a result")
  expect_error(update_rate(prior, "orders.csv", independent = TRUE), "Supply")
})

test_that("a belief that misses the stated rates is not kept", {
  j <- rate_judgment(
    "Migration at $5,000",
    values = c(0.10, 0.12, 0.80),
    probabilities = c(0.05, 0.50, 0.95),
    author = "Product lead",
    answer = "Probably 12%, but it might take off."
  )
  x <- elicitation_record(adoption_claim())
  keep <- function(...) {
    prior <- rate_prior(x$revisions[[1]]$claim, j, ...)
    record_rate(x, prior, "Product lead", "Because", reviewed = TRUE)
  }
  expect_error(keep(), class = "suppose_fit")
  expect_length(keep(tolerance = 0.2)$rates, 1)
})

test_that("an answer without probabilities is kept in the person's words", {
  words <- rate_judgment(
    "Migration at $5,000",
    author = "Product lead",
    answer = "Lower than last year."
  )
  range <- rate_judgment(
    "Migration at $5,000",
    values = c(0.1, 0.3),
    author = "Product lead",
    answer = "Somewhere from 10 to 30 percent."
  )
  x <- elicitation_record(adoption_claim())
  for (j in list(words, range)) {
    x <- record_rate(x, j, "Product lead", "First thoughts", reviewed = TRUE)
  }
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  reopened <- read_record(path)
  expect_identical(json_data(reopened), json_data(x))
  expect_identical(reopened$rates[[1]]$kind, "judgment")
  expect_identical(
    rate_inventory(reopened)[[2]]$answer,
    "Somewhere from 10 to 30 percent."
  )
})

test_that("a revised claim starts afresh and keeps what came before", {
  x <- adoption_record()
  revised <- revise_claim(
    x$revisions[[1]]$claim,
    "Product lead",
    "Narrower scope.",
    scope = "Legacy accounts in Europe"
  )
  y <- record_revision(x, revised, reason = "Narrower scope.")
  expect_identical(y$rates, x$rates)
  expect_error(
    record_rate(
      y,
      rate_scenario(x$rates[[1]]$result, "Pilot", 25),
      "Product lead",
      "Because",
      reviewed = TRUE
    ),
    "current claim",
    class = "suppose_revision"
  )
})

test_that("a saved result must follow from its inputs", {
  x <- adoption_record()
  tampered <- function(i, change) {
    y <- x
    entry <- y$rates[[i]]
    entry$result <- reseal(change(entry$result))
    y$rates[[i]] <- reseal(entry)
    y
  }
  # A more certain update, then a rosier scenario.
  bad <- list(
    tampered(2, function(r) {
      r$offers[[1]]$alpha <- r$offers[[1]]$alpha + 100
      r
    }),
    tampered(3, function(r) {
      r$cohort$probability_at_least <- 0.9
      r
    })
  )
  for (y in bad) {
    expect_error(validate_record(y), class = "suppose_error")
  }
  expect_error(validate_record(bad[[2]]), "does not match the inputs")
  # A belief that no longer matches what was said.
  alone <- elicitation_record(x$revisions[[1]]$claim) |>
    record_rate(x$rates[[1]]$result, "A", "B", reviewed = TRUE)
  result <- alone$rates[[1]]$result
  result$offers[[1]]$alpha <- 30
  alone$rates[[1]]$result <- reseal(result)
  alone$rates[[1]] <- reseal(alone$rates[[1]])
  expect_error(validate_record(alone), "does not match the inputs")

  old <- adoption_record()
  old$schema_version <- 15
  expect_error(validate_record(old), class = "suppose_record")
})

test_that("the assistant and the host can read results about a rate", {
  x <- adoption_record()
  cohorts <- cohort_inventory(x)
  expect_match(cohorts[[1]]$note, "What people said")
  expect_match(cohorts[[2]]$note, "What people did")
  expect_equal(cohorts[[1]]$rows_without_a_result, 1)
  rates <- rate_inventory(x)
  expect_equal(rates[[1]]$threshold, 0.2)
  expect_equal(rates[[2]]$offers[[1]]$events, 23)
  expect_match(rates[[3]]$statement, "not a forecast", all = FALSE)
  s <- new_proposal_session(function() x, general = TRUE)
  s$begin("Review the current record")
  context <- inquiry_context_summary(s$request)
  expect_equal(context$retained_counts[["rates"]], 3)
  expect_length(context$latest_rates, 3)
  expect_length(context$cohorts, 2)

  store <- host_store(withr::local_tempdir())
  key <- host_key("ada", "adoption", "c-1", "tab-1", NULL)
  host_record_write(store, key, "r-adoption", x)
  host_open_record(store, key, "r-adoption")
  doc <- host_state(store, key)
  expect_identical(doc$retained$cohorts, 2L)
  expect_identical(doc$retained$rates, 3L)
  expect_identical(doc$last_decision$what, "retained a rate result")
  read <- function(section) {
    host_read_inquiry(store, key, section, page_chars = 1e6)$items
  }
  expect_length(read("cohorts"), 2)
  expect_identical(read("rates")[[3]]$label, "Higher price")
})

test_that("printed updates and records explain what changed", {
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
  expect_snapshot({
    update_rate(prior, cohort_import(), independent = TRUE)
    update_rate(
      prior,
      cohort_import(cohort_rows(c(20, 80, NA), c(100, 100, 12))),
      independent = TRUE
    )
    adoption_record()
  })
})

test_that("printed results count one cohort as one, and large counts in full", {
  prior <- adoption_prior()
  one <- cohort_import(cohort_rows(2e4, 1e5))
  printed <- function(x) paste(cli::cli_fmt(print(x)), collapse = " ")
  expect_match(printed(one), "1 cohort from")
  expect_match(printed(one), "20,000 of 100,000")
  expect_match(
    printed(cohort_import(unit_rows(c(1, 0)))),
    "2 people or accounts from"
  )
  expect_match(
    printed(update_rate(prior, one, independent = TRUE)),
    "20,000 of 100,000 moved"
  )
  x <- record_cohorts(elicitation_record(prior$claim), one, "Spring")
  expect_match(printed(x), "Revision 1: 1 cohort from")
})
