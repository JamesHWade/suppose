derived_downstream_fixture <- function(n = 36L, seed = 303L) {
  withr::local_seed(seed)
  x <- suppose_example()
  temperature <- round(stats::runif(n, 130, 170), 1)
  temperature[1:2] <- c(130, 170)
  duration <- round(stats::runif(n, 25, 85), 1)
  duration[1:2] <- c(25, 85)
  humidity <- round(stats::runif(n, 20, 70), 1)
  humidity[1:2] <- c(20, 70)
  z_t <- (temperature - 150) / 20
  z_d <- (duration - 55) / 30
  y <- 60 +
    5 * z_t +
    7 * z_d +
    6 * z_t * z_d +
    8 * log(duration / 50) +
    stats::rnorm(n, 0, 1.5)
  rows <- data.frame(
    observation_id = paste0("dd", seq_len(n)),
    condition = as.character(temperature),
    outcome = y,
    batch = paste0("ddb", seq_len(n)),
    specimen = paste0("dds", seq_len(n)),
    observed_at = "unknown"
  )
  o <- import_observations(
    rows,
    "synthetic:derived-downstream",
    "Invented independent preparations",
    "Synthetic analyst",
    "MPa",
    "update",
    "explored"
  )
  x <- record_observations(x, o, "Synthetic derived-feature dataset")
  data <- data.frame(
    observation_id = rows$observation_id,
    temperature = temperature,
    duration = duration,
    humidity = humidity
  )
  predictors <- regression_predictors(
    x,
    x$observations[[1]]$id,
    data,
    c(temperature = "degC", duration = "minutes", humidity = "pct"),
    "synthetic:derived-covariates",
    "Synthetic analyst"
  )
  x <- record_predictors(x, predictors)
  spec <- regression_prior(
    x,
    predictors$id,
    baseline = regression_model(c("temperature", "duration", "humidity")),
    extended = regression_model(
      c("temperature", "duration", "humidity"),
      derived = list(
        feature_interaction(
          "temperature",
          "duration",
          "Temperature-duration kinetic coupling"
        ),
        feature_log(
          "duration",
          "Diminishing return with longer cure duration",
          ref = 50
        ),
        feature_arrhenius(
          "temperature",
          "Thermal activation scaling in 1 / T_K"
        )
      )
    ),
    location = 60,
    intercept_sd = 10,
    effect_sd = 12,
    derived_sd = 8,
    noise_sd = 2
  )
  fit <- fit_regression(x, spec, TRUE, TRUE, draws = 200, seed = 13)
  rec <- record_regression(
    x,
    fit,
    "extended",
    "Reviewer",
    "Retained interaction + log + Arrhenius model for downstream testing",
    TRUE
  )
  list(
    record = rec,
    regression_id = rec$regressions[[1]]$id,
    fit = fit,
    data = data
  )
}

test_that("prospective regression tests work end-to-end on derived-feature models and reject domain violations", {
  clock <- new.env(parent = emptyenv())
  clock$now <- "2026-06-01T12:00:00Z"
  testthat::local_mocked_bindings(now_utc = function() clock$now)

  f <- derived_downstream_fixture()
  planned <- data.frame(
    observation_id = paste0("fut-", 1:4),
    condition = c("A", "A", "B", "B"),
    temperature = c(140, 140, 165, 165),
    duration = c(40, 40, 75, 75),
    humidity = c(45, 45, 45, 45)
  )

  # Domain-violating future settings rejected early.
  bad_log <- planned
  bad_log$duration[1] <- 0
  expect_error(
    plan_regression_test(
      f$record,
      f$regression_id,
      bad_log,
      "future:derived",
      "proto-v1",
      "2026-06-05T12:00:00Z",
      "Challenge interaction + log prediction",
      "intervention",
      "Randomized independent preparations"
    ),
    class = "suppose_domain"
  )
  bad_temp <- planned
  bad_temp$temperature[2] <- -273.15
  expect_error(
    plan_regression_test(
      f$record,
      f$regression_id,
      bad_temp,
      "future:derived",
      "proto-v1",
      "2026-06-05T12:00:00Z",
      "Challenge Arrhenius prediction",
      "intervention",
      "Randomized independent preparations"
    ),
    class = "suppose_domain"
  )

  plan <- plan_regression_test(
    f$record,
    f$regression_id,
    planned,
    source = "future:derived",
    protocol = "proto-v1",
    horizon = "2026-06-05T12:00:00Z",
    target = "Challenge interaction + log + Arrhenius mean difference",
    design = "intervention",
    design_details = "Randomized independent batches",
    rule = "mean_difference",
    coverage = 0.9
  )
  expect_identical(
    plan$source_predictors,
    c("temperature", "duration", "humidity")
  )
  expect_length(plan$derived, 3L)

  committed <- commit_regression_test(
    f$record,
    plan,
    "Reviewer",
    "Freeze derived-feature test before observing outcomes",
    independent = TRUE,
    outcomes_unseen = TRUE
  )
  cid <- committed$regression_commitments[[1]]$id
  clock$now <- "2026-06-03T12:00:00Z"
  collected <- planned
  collected$outcome <- plan$prediction$location + c(0.1, -0.1, 0.2, -0.2)
  collected$batch <- paste0("fb-", 1:4)
  collected$specimen <- paste0("fs-", 1:4)
  collected$observed_at <- "2026-06-02T12:00:00Z"
  attached <- record_regression_test_data(
    committed,
    cid,
    collected,
    source = "future:derived",
    protocol = "proto-v1",
    units = "MPa",
    predictor_units = c(
      temperature = "degC",
      duration = "minutes",
      humidity = "pct"
    ),
    author = "Collector",
    reason = "Attach completed cohort",
    outcomes_unseen = TRUE
  )
  assessed <- assess_regression_test(
    attached,
    cid,
    "Reviewer",
    "Assess completed cohort against frozen derived-feature prediction",
    protocol_followed = TRUE
  )
  expect_identical(
    assessed$regression_assessments[[1]]$status,
    "within_prediction"
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(assessed, path)
  expect_identical(json_data(read_record(path)), json_data(assessed))
})

test_that("sensitivity_regression supports derived-feature regressions and preserves frozen transforms", {
  f <- derived_downstream_fixture()
  contrast <- data.frame(
    temperature = c(140, 165),
    duration = c(40, 75),
    humidity = c(45, 45)
  )
  # Domain-violating contrast rejected early.
  bad_contrast <- contrast
  bad_contrast$duration[1] <- -5
  expect_error(
    sensitivity_regression(
      f$record,
      f$regression_id,
      bad_contrast,
      draws = 200
    ),
    class = "suppose_domain"
  )

  sens <- sensitivity_regression(
    f$record,
    f$regression_id,
    contrast,
    powers = c(0.8, 1, 1.25),
    components = c("prior", "likelihood"),
    meaningful_gain = 5,
    draws = 200,
    seed = 9
  )
  expect_s3_class(sens, "suppose_regression_sensitivity")
  expect_identical(
    sens$source_predictors,
    c("temperature", "duration", "humidity")
  )
  expect_length(sens$derived, 3L)
  expect_length(sens$variants, 5L)

  # Reference variant matches the retained posterior identically.
  retained_post <- f$record$regressions[[1]]$result$fits[[2]]$posterior
  expect_equal(sens$variants[[1]]$posterior$mean, retained_post$mean)

  rec <- record_regression_sensitivity(
    f$record,
    sens,
    "Reviewer",
    "Check prior and likelihood sensitivity on derived-feature model",
    reviewed = TRUE
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(rec, path)
  expect_identical(json_data(read_record(path)), json_data(rec))
})

test_that("design_regression evaluates derived features in original units, flags extrapolation, and validates domains", {
  skip_if_not_installed("alloptr")
  f <- derived_downstream_fixture()
  candidates <- data.frame(
    candidate_id = c("low_corner", "high_corner", "extrapolated"),
    temperature = c(135, 165, 185),
    duration = c(30, 80, 60),
    humidity = c(45, 45, 45),
    repeats = c(2, 4, 2),
    cost = c(0, 0, 0),
    feasible = c(TRUE, TRUE, TRUE)
  )
  contrast <- data.frame(
    temperature = c(140, 165),
    duration = c(40, 75),
    humidity = c(45, 45)
  )

  # Domain violation in candidate row fails early.
  bad_cand <- candidates
  bad_cand$duration[1] <- 0
  expect_error(
    design_regression(
      f$record,
      f$regression_id,
      bad_cand,
      contrast,
      rationale = "Test domain check"
    ),
    class = "suppose_domain"
  )

  des <- design_regression(
    f$record,
    f$regression_id,
    candidates,
    contrast,
    purpose = "estimate",
    max_units = 6L,
    rationale = "Compare next measurement settings for interaction + log + Arrhenius contrast"
  )
  expect_s3_class(des, "suppose_research_design")
  expect_identical(
    des$source_predictors,
    c("temperature", "duration", "humidity")
  )
  expect_length(des$derived, 3L)
  expect_false(des$candidates[[1]]$outside_observed_range)
  expect_true(des$candidates[[3]]$outside_observed_range)
  expect_identical(des$candidates[[3]]$outside_predictors, "temperature")

  rec <- record_research_design(
    f$record,
    des,
    des$recommended[1],
    "Reviewer",
    "Retained derived-feature research plan",
    reviewed = TRUE
  )
  # Sensitivity with linked research plan also works on derived-feature model!
  sens <- sensitivity_regression(
    rec,
    f$regression_id,
    contrast,
    design_id = rec$research_designs[[1]]$id,
    draws = 200
  )
  expect_false(is.null(sens$variants[[1]]$design))
  # Resuming settings restores original measured source_predictors cleanly.
  resumed <- research_design_settings(rec, rec$research_designs[[1]]$id)
  expect_equal(resumed$candidates, candidates)
  expect_equal(resumed$contrast, contrast)

  path <- withr::local_tempfile(fileext = ".json")
  write_record(rec, path)
  expect_identical(json_data(read_record(path)), json_data(rec))
})

test_that("downstream workbench forms and drawers work end-to-end on a derived-feature model", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  clock <- new.env(parent = emptyenv())
  clock$now <- "2026-06-01T12:00:00Z"
  testthat::local_mocked_bindings(now_utc = function() clock$now)

  f <- derived_downstream_fixture()
  planned_csv <- paste(
    "observation_id,condition,temperature,duration,humidity",
    "fut-1,A,140,40,45",
    "fut-2,B,165,75,45",
    sep = "\n"
  )
  contrast_csv <- paste(
    "temperature,duration,humidity",
    "140,40,45",
    "165,75,45",
    sep = "\n"
  )

  # 1. draft_regression_test + drawer
  chat_t <- form_session(f$record)
  req_t <- "Prepare a future test for the derived-feature model."
  id_t <- chat_t$session$begin(req_t)
  tool_t <- Filter(
    function(t) identical(t@name, "draft_regression_test"),
    chat_t$session$tools(id_t)
  )[[1]]
  tool_t(
    source_quote = req_t,
    reason = "Freeze interaction + log prediction",
    planned_csv = planned_csv,
    source = "future:drawer-derived",
    protocol = "proto-v1",
    horizon = "2026-06-05T12:00:00Z",
    target = "Challenge derived-feature contrast",
    design = "intervention",
    design_details = "Randomized independent batches",
    rule = "mean_difference",
    coverage = 0.9
  )
  chat_t$session$finish(id_t, "Prepared test.")
  draft_t <- chat_t$published$drafts$regression_test
  expect_s3_class(draft_t, "suppose_form_draft")
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(f$record)
      controller <- regression_review_server(
        "rt",
        current,
        function() NULL,
        form = "regression_test"
      )
    },
    {
      controller$restore(draft_t)
      expect_s3_class(controller$preview()$fit, "suppose_regression_test_plan")
      expect_length(controller$preview()$fit$derived, 3L)
    }
  )

  # 2. draft_regression_sensitivity + drawer
  chat_s <- form_session(f$record)
  req_s <- "Check sensitivity of the derived-feature regression."
  id_s <- chat_s$session$begin(req_s)
  tool_s <- Filter(
    function(t) identical(t@name, "draft_regression_sensitivity"),
    chat_s$session$tools(id_s)
  )[[1]]
  tool_s(
    source_quote = req_s,
    reason = "Inspect prior sensitivity on derived model",
    contrast_csv = contrast_csv,
    draws = 200
  )
  chat_s$session$finish(id_s, "Prepared sensitivity.")
  draft_s <- chat_s$published$drafts$regression_sensitivity
  expect_s3_class(draft_s, "suppose_form_draft")
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(f$record)
      controller <- regression_review_server(
        "rs",
        current,
        function() NULL,
        form = "regression_sensitivity"
      )
    },
    {
      controller$restore(draft_s)
      expect_s3_class(
        controller$preview()$fit,
        "suppose_regression_sensitivity"
      )
    }
  )

  # 3. draft_research_design + drawer (when alloptr is installed)
  if (requireNamespace("alloptr", quietly = TRUE)) {
    cand_csv <- paste(
      "candidate_id,temperature,duration,humidity,repeats,cost,feasible",
      "low,135,30,45,2,0,TRUE",
      "high,165,80,45,4,0,TRUE",
      sep = "\n"
    )
    chat_d <- form_session(f$record)
    req_d <- "Compare next measurements for the derived-feature model."
    id_d <- chat_d$session$begin(req_d)
    tool_d <- Filter(
      function(t) identical(t@name, "draft_research_design"),
      chat_d$session$tools(id_d)
    )[[1]]
    tool_d(
      source_quote = req_d,
      reason = "Reduce contrast variance on derived model",
      candidates_csv = cand_csv,
      contrast_csv = contrast_csv,
      purpose = "estimate",
      threshold = 0,
      max_units = 6,
      rationale = "Synthetic independent batches"
    )
    chat_d$session$finish(id_d, "Prepared design.")
    draft_d <- chat_d$published$drafts$design
    expect_s3_class(draft_d, "suppose_form_draft")
    shiny::testServer(
      function(input, output, session) {
        current <- shiny::reactiveVal(f$record)
        controller <- research_design_server("rd", current, function() NULL)
      },
      {
        controller$restore(draft_d)
        expect_s3_class(controller$preview()$fit, "suppose_research_design")
        expect_length(controller$preview()$fit$derived, 3L)
      }
    )
  }
})
