batch_example <- function() {
  x <- suppose_worked_example("regression", seed = 1)
  v <- coating_design_values(x)
  v$threshold <- 8
  v$preference <- "Require 8 MPa"
  d <- research_design_form_preview(x, v)
  record_research_design(x, d, "low-6", "A", "Cooler in a tie", TRUE)
}

split_at <- function(
  cost = 0.01,
  temperature = c(140, 160),
  repeats = c(3, 3)
) {
  list(temperature = temperature, repeats = repeats, cost = cost)
}

compare_example <- function(x, split = split_at(), threshold = 8, ...) {
  compare_batches(
    x,
    x$research_designs[[1]]$id,
    threshold,
    0.01,
    "MPa",
    split,
    ...
  )
}

test_that("single settings match the retained regression comparison for both preferences", {
  x <- batch_example()
  for (threshold in c(7, 8)) {
    v <- coating_design_values(x)
    v$threshold <- threshold
    ref <- research_design_form_preview(x, v)
    d <- compare_example(x, NULL, threshold)
    for (i in 1:4) {
      expect_identical(d$rows[[i]]$id, ref$candidates[[i]]$candidate_id)
      expect_equal(
        d$rows[[i]]$net,
        ref$candidates[[i]]$net_benefit,
        tolerance = 1e-10
      )
      expect_equal(
        d$rows[[i]]$benefit,
        ref$candidates[[i]]$benefit,
        tolerance = 1e-9
      )
    }
    expect_identical(
      d$recommended,
      if (threshold == 7) "stop" else c("low-6", "high-6")
    )
    expect_equal(d$rows[[5]]$net, 0)
    expect_equal(d$rows[[5]]$mc_se, 0)
  }
})

test_that("joint information reverses the naive ranking and uncertainty uses paired differences", {
  x <- batch_example()
  withr::local_seed(48)
  before <- .Random.seed
  split <- compare_example(x)
  extra <- compare_example(x, split_at(0.02))
  expect_identical(.Random.seed, before)
  expect_identical(split$recommended, "split")
  expect_identical(extra$recommended, c("low-6", "high-6"))
  s <- extra$rows[[5]]
  six <- extra$rows[[3]]
  # Balanced observations cancel the intercept. Only slope information
  # remains, with a posterior precision increment of six.
  v <- 0.0499438132101386
  scale <- sqrt((4 * v - 4 / (1 / v + 6)) * 61.8222366376978 / 23)
  ref <- student_t_eol(8 - 2 * 3.99550505681109, scale, 46)
  expect_equal(s$benefit, ref, tolerance = 1e-10)
  expect_equal(s$net, 0.11826761, tolerance = 1e-7)
  expect_gt(sum(extra$separate) - s$cost, six$net)
  expect_lt(s$net, six$net)
  expect_equal(s$mc_net, split$rows[[5]]$mc_net - 0.01)
  expect_equal(s$gap, six$mc_net - s$mc_net)
  expect_lt(abs(s$gap - (six$net - s$net)), 4 * s$gap_se)
  expect_gt(s$gap_se, 0)
  expect_lt(s$gap_se, sqrt(s$mc_se^2 + six$mc_se^2))
  expect_equal(s$gap_se, split$rows[[3]]$gap_se)
  reversed <- compare_example(x, split_at(0.02, c(160, 140)))
  expect_equal(reversed$rows[[5]]$mc_net, s$mc_net)
  near <- compare_example(x, split_at(0.0175))
  expect_true(near$uncertain)
  expect_length(near$recommended, 0)
  expect_true(near$rows[[3]]$gap <= 1.96 * near$rows[[3]]$gap_se)
})

test_that("squared regret requires fresh cost units and scores actual changes of action", {
  x <- batch_example()
  expect_error(compare_example(x, loss = "quadratic"), class = "suppose_units")
  d <- compare_batches(
    x,
    x$research_designs[[1]]$id,
    8,
    0.01,
    "MPa^2",
    split_at(),
    "quadratic"
  )
  expect_identical(d$loss, "quadratic")
  expect_null(d$separate)
  expect_equal(d$rows[[3]]$net, d$rows[[4]]$net)
  expect_equal(d$rows[[5]]$net, d$rows[[5]]$mc_net)
  # Independently simulate the bivariate true and updated margin, using
  # the closed-form covariance of the balanced design.
  withr::local_seed(827)
  n <- 200000
  v <- 0.0499438132101386
  sd <- sqrt(61.8222366376978 / stats::rgamma(n, 23))
  updated <- 7.99101011362218 -
    8 +
    sd * sqrt(4 * v - 4 / (1 / v + 6)) * stats::rnorm(n)
  truth <- updated + sd * sqrt(4 / (1 / v + 6)) * stats::rnorm(n)
  payoff <- (updated > 0) * truth * abs(truth)
  expect_lt(
    abs(d$rows[[5]]$benefit - mean(payoff)),
    5 * sqrt(d$rows[[5]]$mc_se^2 + stats::var(payoff) / n)
  )
})

test_that("unavailable comparisons cannot turn into recommendations to stop", {
  x <- batch_example()
  expect_error(
    compare_example(x, split_at(repeats = c(4, 3))),
    class = "suppose_budget"
  )
  expect_error(
    compare_example(x, split_at(repeats = c(1.5, 3))),
    "whole numbers"
  )
  expect_error(
    compare_example(x, split_at(temperature = c(140, 165))),
    "distinct temperatures"
  )
  expect_error(
    compare_example(x, split_at(temperature = c(160, 160))),
    "distinct temperatures"
  )
  expect_error(compare_example(x, split_at(-0.01)), "total split cost")
  expect_error(compare_example(x, loss = "maximize"), "linear or quadratic")
  expect_error(compare_example(x, threshold = NA_real_), "finite number")
  expect_error(compare_example(x, simulations = Inf), "finite number")
  expect_error(
    compare_batches(x, "absent", 8, 0.01, "MPa"),
    class = "suppose_reference"
  )
})

test_that("the reviewer owns one choice, preserved separately through edits and reopening", {
  original <- x <- batch_example()
  d <- compare_example(x, split_at(0.02))
  save <- function(x, d, id, reviewed = TRUE) {
    record_batch_choice(x, d, id, "Scientist", "Both ovens ready", reviewed)
  }
  expect_error(save(x, d, "split", FALSE), class = "suppose_review")
  expect_error(save(x, d, "both"), class = "suppose_reference")
  edited <- d
  edited$rows[[1]]$cost <- 1
  expect_error(save(x, edited, "stop"), class = "suppose_integrity")
  x <- save(x, d, "split")
  expect_error(save(x, d, "low-6"), class = "suppose_stale")
  x <- save(x, compare_example(x), "split")
  x <- save(x, compare_example(x, threshold = 7), "stop")
  x <- save(x, compare_example(x, split_at(0.0175)), "low-6")
  path <- withr::local_tempfile()
  write_record(x, path)
  y <- read_record(path)
  expect_identical(object_id(y), object_id(x))
  expect_identical(
    vapply(y$batch_reviews, function(e) e$choice, ""),
    c("split", "split", "stop", "low-6")
  )
  expect_identical(
    y$batch_reviews[[1]]$comparison$recommended,
    c("low-6", "high-6")
  )
  expect_identical(y$batch_reviews[[1]]$reason, "Both ovens ready")
  expect_true(y$batch_reviews[[4]]$comparison$uncertain)
  expect_s3_class(y$batch_reviews[[1]], "suppose_batch_review")
  expect_identical(
    object_id(y$research_designs),
    object_id(original$research_designs)
  )
  expect_identical(object_id(y$regressions), object_id(original$regressions))
  y$batch_reviews[[1]]$choice <- "high-6"
  expect_error(validate_record(y), class = "suppose_integrity")
})

test_that("a failed comparison and a changed evidence basis both retire the preview", {
  skip_if_not_installed("shiny")
  record <- shiny::reactiveVal(batch_example())
  gate <- new.env()
  gate$blocked <- FALSE
  guard <- function() if (gate$blocked) stop("Interrupted review")
  shiny::testServer(
    batch_comparison_server,
    args = list(current = record, guard = guard, author = function() "A"),
    {
      session$setInputs(
        threshold = 8,
        cost = 0.01,
        loss = "linear",
        cases = "1000",
        add = FALSE
      )
      session$setInputs(compare = 1)
      expect_false(is.null(preview()))
      gate$blocked <- TRUE
      session$setInputs(compare = 2)
      expect_match(status(), "Interrupted review")
      expect_null(preview())
      gate$blocked <- FALSE
      session$setInputs(compare = 3)
      expect_false(is.null(preview()))
      updated <- record()
      updated$record_id <- "different-inquiry"
      record(updated)
      session$flushReact()
      expect_null(preview())
      expect_match(status(), "Compare again")
      expect_null(record()$batch_reviews)
    }
  )
})

test_that("only a fresh review of a sealed choice can prepare simulator settings", {
  x <- batch_example()
  d <- compare_example(x, split_at(0.02))
  dest <- list(
    version = "simulation/1",
    profile = "coating",
    campaign_id = "demo",
    scope = list(revision = 1L),
    capabilities = list(draft = TRUE),
    available = 6
  )
  make <- function(
    x,
    id = x$batch_reviews[[1]]$id,
    note = "Use the original fit.",
    confirmed = TRUE,
    to = dest
  ) {
    simulation_draft(x, id, to, note, confirmed)
  }
  save <- function(choice) {
    record_batch_choice(x, d, choice, "B", "Direct comparison", TRUE)
  }
  expect_null(make(x, "absent"))
  expect_null(make(save("stop")))
  split <- save("split")
  expect_error(make(split, confirmed = FALSE), "Review")
  expect_error(make(split, note = " "), "Review")
  expect_error(
    make(split, to = utils::modifyList(dest, list(available = 5))),
    "Review"
  )
  expect_error(
    make(
      split,
      to = utils::modifyList(dest, list(capabilities = list(draft = FALSE)))
    ),
    "Review"
  )
  draft <- make(split)
  request <- jsonlite::fromJSON(draft$request_json)
  expect_equal(request$settings$preparations, c(3, 3))
  expect_equal(request$settings$temperature_C, c(140, 160))
  expect_equal(request$cost, 0.02)
  expect_equal(request$recommended, c("low-6", "high-6"))
  expect_equal(
    draft$request_sha256,
    digest::digest(draft$request_json, algo = "sha256", serialize = FALSE)
  )
  expect_false(identical(draft, make(split, note = "Refit elsewhere.")))
  expect_equal(
    nrow(jsonlite::fromJSON(make(save("low-6"))$request_json)$settings),
    1
  )
  split$batch_reviews[[1]]$choice <- "low-6"
  expect_error(make(split))
})
