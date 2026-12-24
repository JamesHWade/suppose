skewed_positive_fixture <- function(
  n = 32L,
  seed = 404L,
  y_override = NULL
) {
  withr::local_seed(seed)
  x <- suppose_example()
  temperature <- round(stats::runif(n, 130, 170), 1)
  temperature[1:2] <- c(130, 170)
  duration <- round(stats::runif(n, 20, 80), 1)
  duration[1:2] <- c(20, 80)
  z_t <- (temperature - 150) / 20
  z_d <- (duration - 50) / 30
  y <- y_override %||%
    exp(3.2 + 0.9 * z_t + 0.5 * z_d + stats::rnorm(n, 0, 0.15))
  rows <- data.frame(
    observation_id = paste0("bc", seq_len(n)),
    condition = as.character(temperature),
    outcome = y,
    batch = paste0("bcb", seq_len(n)),
    specimen = paste0("bcs", seq_len(n)),
    observed_at = "unknown"
  )
  o <- import_observations(
    rows,
    "synthetic:skewed-positive",
    "Invented independent preparations",
    "Synthetic analyst",
    "MPa",
    "update",
    "explored"
  )
  x <- record_observations(x, o, "Synthetic skewed positive outcome data")
  data <- data.frame(
    observation_id = rows$observation_id,
    temperature = temperature,
    duration = duration
  )
  predictors <- regression_predictors(
    x,
    x$observations[[1]]$id,
    data,
    c(temperature = "degC", duration = "minutes"),
    "synthetic:skewed-covariates",
    "Synthetic analyst"
  )
  x <- record_predictors(x, predictors)
  list(record = x, design = predictors, rows = rows, data = data)
}

log_marginal <- function(design, z, prior) {
  n <- length(z)
  covariance <- diag(n) + design %*% diag(prior$v_diagonal) %*% t(design)
  residual <- z - drop(design %*% prior$mean)
  rate <- prior$rate +
    drop(crossprod(residual, solve(covariance, residual))) / 2
  lgamma(prior$shape + n / 2) -
    lgamma(prior$shape) +
    prior$shape * log(prior$rate) -
    (prior$shape + n / 2) * log(rate) -
    n / 2 * log(2 * pi) -
    as.numeric(determinant(covariance, logarithm = TRUE)$modulus) / 2
}

# The held-out log score of outcome i in original units, computed without the
# package's posterior: a ratio of marginal likelihoods, a change of variables, and
# numerical integration over the modeled values that some y > 0 can reach.
held_out_score <- function(design, y, prior, lambda, i) {
  z <- box_cox_forward(y, lambda)
  without <- log_marginal(design[-i, , drop = FALSE], z[-i], prior)
  density <- Vectorize(function(value) {
    exp(log_marginal(design, replace(z, i, value), prior) - without)
  })
  reachable <- if (lambda == 0) {
    c(-Inf, Inf)
  } else if (lambda > 0) {
    c(-1 / lambda, Inf)
  } else {
    c(-Inf, -1 / lambda)
  }
  # Split near the bulk so the integral does not step over it.
  middle <- min(max(mean(z), reachable[1] + 1e-6), reachable[2] - 1e-6)
  mass <- stats::integrate(
    density,
    reachable[1],
    middle,
    rel.tol = 1e-10
  )$value +
    stats::integrate(density, middle, reachable[2], rel.tol = 1e-10)$value
  log(density(z[i])) + (lambda - 1) * log(y[i]) - log(mass)
}

test_that("outcome transforms reject non-positive outcomes and disclose assumptions explicitly", {
  f0 <- skewed_positive_fixture(16, y_override = c(0, seq(2, 16)))
  fneg <- skewed_positive_fixture(16, y_override = c(-1, seq(2, 16)))
  for (ot in list(
    "log",
    "sqrt",
    outcome_transform("box_cox", lambda = 0.25),
    "box_cox_learned"
  )) {
    expect_error(
      regression_prior(
        f0$record,
        f0$design$id,
        baseline = regression_model("temperature", outcome_transform = ot)
      ),
      class = "suppose_domain"
    )
    expect_error(
      regression_prior(
        fneg$record,
        fneg$design$id,
        baseline = regression_model("temperature"),
        outcome_transform = ot
      ),
      class = "suppose_domain"
    )
  }

  f <- skewed_positive_fixture(20)
  spec_fixed <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model("temperature"),
    outcome_transform = outcome_transform("box_cox", lambda = 0.25),
    location = 4,
    intercept_sd = 3,
    effect_sd = 2,
    noise_sd = 0.5
  )
  expect_true(any(grepl(
    "modeled \\(transformed\\) scale",
    spec_fixed$assumptions
  )))
  expect_true(any(grepl("fixed a priori", spec_fixed$assumptions)))

  spec_learned <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model("temperature"),
    outcome_transform = "box_cox_learned",
    location = 3.2,
    intercept_sd = 2,
    effect_sd = 1,
    noise_sd = 0.3
  )
  expect_true(any(grepl(
    "outcome-dependent, not fixed a priori",
    spec_learned$assumptions
  )))
  expect_true(any(grepl("inside every LOO fold", spec_learned$assumptions)))
})

test_that("fixed and learned Box-Cox LOO scores match independent marginal-likelihood + Jacobian oracle with zero leakage", {
  f <- skewed_positive_fixture(18, seed = 404L)
  # 1. Fixed transforms: log (0), sqrt (0.5), fixed Box-Cox (0.25).
  for (ot in list(
    "log",
    "sqrt",
    outcome_transform("box_cox", lambda = 0.25)
  )) {
    spec <- regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(
        c("temperature", "duration"),
        outcome_transform = ot
      ),
      location = 3.2,
      intercept_sd = 3,
      effect_sd = 2,
      noise_sd = 0.4
    )
    fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 7)
    lam <- fit$fits[[1]]$outcome_transform$lambda
    prior <- spec$priors[[1]]
    design <- regression_design_matrix(f$data[-1], spec, "baseline")
    expected <- vapply(
      seq_len(nrow(design)),
      function(i) held_out_score(design, f$rows$outcome, prior, lam, i),
      numeric(1)
    )
    actual <- vapply(fit$fits[[1]]$loo, `[[`, numeric(1), "log_score")
    expect_equal(actual, expected, tolerance = 1e-7)
  }

  # 2. Learned Box-Cox: nested per-fold lambda_-i + Jacobian oracle.
  spec_l <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(
      c("temperature", "duration"),
      outcome_transform = "box_cox_learned"
    ),
    location = 3.2,
    intercept_sd = 3,
    effect_sd = 2,
    noise_sd = 0.4
  )
  fit_l <- fit_regression(f$record, spec_l, TRUE, TRUE, draws = 200, seed = 7)
  ot_fit <- fit_l$fits[[1]]$outcome_transform
  expect_true(ot_fit$learned)
  expect_lt(abs(ot_fit$lambda), 0.35)
  expect_length(ot_fit$fold_lambdas, nrow(f$data))

  prior_l <- spec_l$priors[[1]]
  design_l <- regression_design_matrix(f$data[-1], spec_l, "baseline")
  expected_l <- vapply(
    seq_len(nrow(design_l)),
    function(i) {
      held_out_score(
        design_l,
        f$rows$outcome,
        prior_l,
        ot_fit$fold_lambdas[i],
        i
      )
    },
    numeric(1)
  )
  actual_l <- vapply(fit_l$fits[[1]]$loo, `[[`, numeric(1), "log_score")
  expect_equal(actual_l, expected_l, tolerance = 1e-7)

  # 3. Zero held-out leakage proof: changing y[1] leaves fold_lambdas[1] bit-for-bit identical!
  y_perturbed <- f$rows$outcome
  y_perturbed[1] <- y_perturbed[1] * 25
  f_pert <- skewed_positive_fixture(18, seed = 404L, y_override = y_perturbed)
  spec_p <- regression_prior(
    f_pert$record,
    f_pert$design$id,
    baseline = regression_model(
      c("temperature", "duration"),
      outcome_transform = "box_cox_learned"
    ),
    location = 3.2,
    intercept_sd = 3,
    effect_sd = 2,
    noise_sd = 0.4
  )
  fit_p <- fit_regression(
    f_pert$record,
    spec_p,
    TRUE,
    TRUE,
    draws = 200,
    seed = 7
  )
  expect_identical(
    fit_p$fits[[1]]$outcome_transform$fold_lambdas[1],
    ot_fit$fold_lambdas[1]
  )
  # Full-data lambda_hat SHOULD change when y[1] changes by 25x.
  expect_false(identical(
    fit_p$fits[[1]]$outcome_transform$lambda,
    ot_fit$lambda
  ))
})

test_that("scores leave out modeled values that no positive outcome can reach", {
  # Outcomes near zero put much of the modeled distribution past the boundary.
  near_zero <- withr::with_seed(9, exp(stats::rnorm(18, -1.5, 1)))
  f <- skewed_positive_fixture(18, y_override = near_zero)
  for (lambda in c(0.5, 1, -0.5)) {
    z <- box_cox_forward(near_zero, lambda)
    spec <- regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(
        "temperature",
        outcome_transform = outcome_transform("box_cox", lambda = lambda)
      ),
      location = mean(z),
      intercept_sd = 1,
      effect_sd = 0.5,
      noise_sd = stats::sd(z)
    )
    fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 7)
    design <- regression_design_matrix(f$data[-1], spec, "baseline")
    loo <- fit$fits[[1]]$loo
    expected <- vapply(
      seq_along(loo),
      function(i) {
        held_out_score(design, near_zero, spec$priors[[1]], lambda, i)
      },
      numeric(1)
    )
    expect_equal(
      vapply(loo, `[[`, numeric(1), "log_score"),
      expected,
      tolerance = 1e-7
    )
    # Without the correction these scores would be visibly too low.
    expect_gt(
      sum(expected) -
        sum(vapply(
          loo,
          function(r) r$log_score_modeled + r$jacobian,
          numeric(1)
        )),
      0.5
    )
  }
})

test_that("back-transformed predictions, domain-violation warnings, and plots work on original units", {
  skip_if_not_installed("ggplot2")
  f <- skewed_positive_fixture(28, seed = 404L)
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(c("temperature", "duration")),
    extended = regression_model(
      c("temperature", "duration"),
      outcome_transform = "box_cox_learned"
    ),
    location = 3.2,
    intercept_sd = 25,
    effect_sd = 15,
    noise_sd = 0.5
  )
  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 5)
  # On strongly lognormal data, learned Box-Cox should strongly beat untransformed baseline on original-scale ELPD.
  expect_gt(fit$comparison$extended_minus_baseline, 10)

  # Back-transformed predictions in original MPa units.
  pred <- predict_regression(
    fit,
    data.frame(temperature = c(140, 160), duration = c(30, 70)),
    model = "extended"
  )
  expect_true(all(vapply(pred$rows, `[[`, logical(1), "backtransformed")))
  expect_gt(pred$rows[[2]]$mean, pred$rows[[1]]$mean)
  expect_gt(pred$rows[[1]]$mean, 0)

  # Deliberately trigger domain violations (lambda * z + 1 <= 0) with lambda = 0.5 and wide prior/noise.
  spec_viol <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(
      "temperature",
      outcome_transform = outcome_transform("box_cox", lambda = 0.5)
    ),
    location = -1.5,
    intercept_sd = 5,
    effect_sd = 5,
    noise_sd = 5
  )
  expect_true(length(spec_viol$prior_domain_warnings) > 0L)
  expect_match(
    spec_viol$prior_domain_warnings$baseline,
    "lambda \\* z \\+ 1 <= 0"
  )

  # All plot views (including prior, prediction, residuals, disagreement) render cleanly.
  for (p in list(
    plot_regression(spec, "prior"),
    plot_regression(spec_viol, "prior"),
    plot_regression(fit, "prediction"),
    plot_regression(fit, "residuals"),
    plot_regression(fit, "checks"),
    plot_regression(fit, "comparison"),
    plot_regression(fit, "disagreement")
  )) {
    expect_s3_class(p, "ggplot")
    path <- withr::local_tempfile(fileext = ".png")
    ggplot2::ggsave(path, p, width = 8, height = 6, dpi = 70)
    expect_gt(file.info(path)$size, 1000)
  }
})

test_that("downstream prospective tests freeze lambda, sensitivity discloses modeled scale, and design_regression rejects outcome transforms", {
  clock <- new.env(parent = emptyenv())
  clock$now <- "2026-07-01T12:00:00Z"
  testthat::local_mocked_bindings(now_utc = function() clock$now)

  f <- skewed_positive_fixture(24, seed = 404L)
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(
      c("temperature", "duration"),
      outcome_transform = "box_cox_learned"
    ),
    location = 3.2,
    intercept_sd = 3,
    effect_sd = 2,
    noise_sd = 0.3
  )
  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 11)
  rec <- record_regression(
    f$record,
    fit,
    "baseline",
    "Reviewer",
    "Learned Box-Cox improves fit on positive skewed outcomes",
    TRUE
  )
  rid <- rec$regressions[[1]]$id
  frozen_lambda <- fit$fits[[1]]$outcome_transform$lambda

  # 1. design_regression() MUST explicitly reject outcome-transformed fits.
  if (requireNamespace("alloptr", quietly = TRUE)) {
    expect_error(
      design_regression(
        rec,
        rid,
        candidates = data.frame(
          candidate_id = "c1",
          temperature = 150,
          duration = 50,
          repeats = 2,
          cost = 0,
          feasible = TRUE
        ),
        contrast = data.frame(temperature = c(140, 160), duration = c(50, 50)),
        rationale = "Should be rejected"
      ),
      class = "suppose_outcome_transform"
    )
  }

  # 2. sensitivity_regression() runs on modeled scale holding lambda_hat fixed with prominent disclosure.
  sens <- sensitivity_regression(
    rec,
    rid,
    contrast = data.frame(temperature = c(140, 160), duration = c(50, 50)),
    draws = 200,
    seed = 3
  )
  expect_equal(sens$outcome_transform$lambda, frozen_lambda)
  expect_match(sens$units, "modeled scale")
  expect_true(any(grepl(
    "held fixed across every sensitivity variant",
    sens$interpretation
  )))
  rec_s <- record_regression_sensitivity(
    rec,
    sens,
    "Reviewer",
    "Checked modeled-scale sensitivity with frozen lambda",
    TRUE
  )
  path_s <- withr::local_tempfile(fileext = ".json")
  write_record(rec_s, path_s)
  expect_identical(json_data(read_record(path_s)), json_data(rec_s))

  # 3. Prospective tests freeze lambda_hat, validate positive future outcomes, and assess cleanly.
  planned <- data.frame(
    observation_id = paste0("bc-fut-", 1:4),
    condition = c("A", "A", "B", "B"),
    temperature = c(140, 140, 160, 160),
    duration = c(40, 40, 60, 60)
  )
  for (rule in c("joint_outcomes", "mean_difference")) {
    plan <- plan_regression_test(
      rec,
      rid,
      planned,
      source = paste0("future:bc-", rule),
      protocol = "proto-v1",
      horizon = "2026-07-05T12:00:00Z",
      target = "Challenge frozen Box-Cox prediction",
      design = "intervention",
      design_details = "Randomized independent preparations",
      rule = rule,
      coverage = 0.9
    )
    expect_equal(plan$prediction$outcome_transform$lambda, frozen_lambda)
    expect_length(plan$prediction$original_scale_predictions, 4L)
    committed <- commit_regression_test(
      rec,
      plan,
      "Reviewer",
      "Freeze Box-Cox test",
      independent = TRUE,
      outcomes_unseen = TRUE
    )
    cid <- committed$regression_commitments[[1]]$id
    clock$now <- "2026-07-03T12:00:00Z"

    # Non-positive future outcomes rejected early.
    bad_data <- planned
    bad_data$outcome <- c(0, 20, 40, 50)
    bad_data$batch <- paste0("fb-", 1:4)
    bad_data$specimen <- paste0("fs-", 1:4)
    bad_data$observed_at <- "2026-07-02T12:00:00Z"
    expect_error(
      record_regression_test_data(
        committed,
        cid,
        bad_data,
        source = paste0("future:bc-", rule),
        protocol = "proto-v1",
        units = "MPa",
        predictor_units = c(temperature = "degC", duration = "minutes"),
        author = "Collector",
        reason = "Invalid non-positive future value",
        outcomes_unseen = TRUE
      ),
      class = "suppose_domain"
    )

    # Positive future outcomes matching original-unit predictions assess within_prediction.
    good_data <- bad_data
    good_data$outcome <- vapply(
      plan$prediction$original_scale_predictions,
      `[[`,
      numeric(1),
      "mean"
    )
    attached <- record_regression_test_data(
      committed,
      cid,
      good_data,
      source = paste0("future:bc-", rule),
      protocol = "proto-v1",
      units = "MPa",
      predictor_units = c(temperature = "degC", duration = "minutes"),
      author = "Collector",
      reason = "Completed positive future cohort",
      outcomes_unseen = TRUE
    )
    assessed <- assess_regression_test(
      attached,
      cid,
      "Reviewer",
      "Assess against frozen Box-Cox prediction",
      protocol_followed = TRUE
    )
    expect_identical(
      assessed$regression_assessments[[1]]$status,
      "within_prediction"
    )
    path_t <- withr::local_tempfile(fileext = ".json")
    write_record(assessed, path_t)
    expect_identical(json_data(read_record(path_t)), json_data(assessed))
    clock$now <- "2026-07-01T12:00:00Z"
  }
})

test_that("the joint test region holds its coverage among reachable outcomes", {
  # One square-root outcome centered below the lowest reachable value, -2.
  one <- regression_joint_cutoff(-4, matrix(1), 20, 0.9, lambda = 0.5)
  expect_equal(one$reachable, stats::pt(2, 20, lower.tail = FALSE))
  expect_equal(
    sqrt(one$cutoff),
    stats::qt(0.1 * one$reachable, 20, lower.tail = FALSE),
    tolerance = 1e-6
  )
  # The ordinary region would stop short of every positive outcome.
  expect_lt(-4 + sqrt(stats::qf(0.9, 1, 20)), -2)

  # Rejection sampling from the same joint distribution, in three outcomes.
  scale <- matrix(c(1, 0.5, 0.2, 0.5, 1.4, 0.3, 0.2, 0.3, 0.8), 3)
  covered <- function(location, lambda) {
    joint <- regression_joint_cutoff(location, scale, 9, 0.8, lambda)
    n <- 2e5
    noise <- matrix(stats::rnorm(n * 3), n) %*% chol(scale)
    z <- sweep(noise / sqrt(stats::rchisq(n, 9) / 9), 2, location, "+")
    keep <- rowSums(lambda * z + 1 <= 0) == 0
    distance <- stats::mahalanobis(z[keep, ], location, scale)
    c(mean(distance <= joint$cutoff), mean(keep), joint$reachable)
  }
  withr::local_seed(8)
  for (case in list(
    list(location = c(-1, 0, -2.5), lambda = 0.5),
    list(location = c(0.4, -0.5, 0.9), lambda = -1)
  )) {
    got <- covered(case$location, case$lambda)
    expect_equal(got[1], 0.8, tolerance = 0.01)
    expect_equal(got[2], got[3], tolerance = 0.02)
  }

  # A log reaches every modeled value, so the ordinary region is right.
  expect_equal(
    regression_joint_cutoff(c(0, 1, 2), scale, 9, 0.8, lambda = 0),
    list(cutoff = 3 * stats::qf(0.8, 3, 9), reachable = 1)
  )
  expect_error(
    regression_joint_cutoff(c(-400, -400, -400), scale, 9, 0.8, lambda = 0.5),
    class = "suppose_domain"
  )
})

test_that("draft_regression and /regression drawer expose outcome transforms, fold-lambda stability, and round-trip", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  f <- skewed_positive_fixture(24, seed = 404L)
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(f$record)
      draft <- shiny::reactiveVal(NULL)
      controller <- regression_server(
        "r",
        current,
        function() NULL,
        draft = draft
      )
    },
    {
      session$setInputs(
        `r-design_id` = f$design$id,
        `r-baseline` = c("temperature", "duration"),
        `r-added` = "",
        `r-location` = 3.2,
        `r-intercept_sd` = 10,
        `r-effect_sd` = 5,
        `r-noise_sd` = 1,
        `r-noise_shape` = 3
      )
      chat <- form_session(f$record, list(regression = controller$form_state()))
      request <- "Fit a learned Box-Cox outcome transform on temperature and duration."
      id <- chat$session$begin(request)
      tool <- Filter(
        function(t) identical(t@name, "draft_regression"),
        chat$session$tools(id)
      )[[1]]
      tool(
        request,
        "Inspect learned Box-Cox on skewed positive outcomes",
        baseline = list(
          predictors = c("temperature", "duration"),
          outcome_transform = list(kind = "box_cox_learned")
        ),
        clear_extended = TRUE,
        location = 3.2,
        intercept_sd = 3,
        effect_sd = 2,
        noise_sd = 0.4
      )
      chat$session$finish(id, "Prepared learned Box-Cox draft.")
      d <- chat$published$drafts$regression
      draft(d)
      session$flushReact()
      expect_identical(
        controller$prior()$spec$models[[1]]$outcome_transform$kind,
        "box_cox_learned"
      )
      session$setInputs(
        `r-location` = 3.2,
        `r-intercept_sd` = 3,
        `r-effect_sd` = 2,
        `r-noise_sd` = 0.4,
        `r-noise_shape` = 3L,
        `r-independent` = TRUE,
        `r-fit` = 1
      )
      res <- controller$result()
      expect_s3_class(res, "suppose_regression")
      expect_true(res$fits[[1]]$outcome_transform$learned)
      details_html <- as.character(regression_result_details(res))
      expect_match(details_html, "Learned Box-Cox stability")
      expect_match(details_html, "fold")

      session$setInputs(
        `r-choice` = "baseline",
        `r-reason` = "Retained learned Box-Cox fit",
        `r-retain` = 1
      )
      expect_length(current()$regressions, 1L)
      path <- withr::local_tempfile(fileext = ".json")
      write_record(current(), path)
      reopened <- read_record(path)
      expect_identical(json_data(reopened), json_data(current()))
      expect_true(
        reopened$regressions[[1]]$result$fits[[1]]$outcome_transform$learned
      )
    }
  )
})

test_that("a learned scale the prior was not written for is reported with the fit", {
  f <- skewed_positive_fixture()
  fit_with <- function(location, spread, noise_sd) {
    spec <- regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(c("temperature", "duration")),
      extended = regression_model(
        c("temperature", "duration"),
        outcome_transform = "box_cox_learned"
      ),
      location = location,
      intercept_sd = spread,
      effect_sd = spread,
      noise_sd = noise_sd
    )
    fit_regression(f$record, spec, TRUE, TRUE, draws = 200)
  }
  # Priors in the outcome's own units, then on the scale the fit learns.
  original_units <- fit_with(location = 30, spread = 10, noise_sd = 5)
  learned_scale <- fit_with(location = 3, spread = 1, noise_sd = 0.3)

  # The same transform loses or wins depending only on that mismatch.
  expect_lt(original_units$comparison$extended_minus_baseline, 0)
  expect_gt(learned_scale$comparison$extended_minus_baseline, 0)

  expect_match(
    original_units$fits[[2]]$prior_scale_warning,
    "does not fit the learned scale"
  )
  expect_null(learned_scale$fits[[2]]$prior_scale_warning)
  expect_null(original_units$fits[[1]]$prior_scale_warning)

  skip_if_not_installed("ggplot2")
  expect_match(
    plot_regression(original_units)$labels$caption,
    "does not fit the learned scale"
  )
})

test_that("drafted Box-Cox bounds survive the browser reporting the control back", {
  drafted <- list(kind = "box_cox_learned", bounds = c(-1, 1))
  expect_identical(
    regression_outcome_choice("box_cox_learned", NA_real_, drafted),
    drafted
  )
  expect_identical(
    regression_outcome_choice("log", NA_real_, drafted),
    list(kind = "log")
  )
  # Bounds left out mean the default, so both forms say the same thing.
  form <- function(outcome) {
    model <- list(predictors = "temperature", derived = list())
    regression_form_version(list(
      baseline = c(model, list(outcome_transform = outcome)),
      extended = NULL
    ))
  }
  expect_identical(
    form(list(kind = "box_cox_learned")),
    form(outcome_transform_to_form("box_cox_learned"))
  )
  expect_false(identical(
    form(list(kind = "box_cox_learned")),
    form(drafted)
  ))
})

test_that("a comparison that only drops the outcome transform survives the drawer", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  f <- skewed_positive_fixture(20)
  shiny::testServer(regression_drawer(f$record), {
    session$setInputs(`r-design_id` = f$design$id)
    draft(draft_regression_values(
      f$record,
      controller$form_state(),
      baseline = list(
        predictors = "temperature",
        outcome_transform = list(kind = "log")
      ),
      extended = list(predictors = "temperature"),
      location = 3
    ))
    session$flushReact()
    drafted <- controller$prior()$values
    replay_controls(session, drafted)
    expect_identical(
      controller$form_state()$version,
      regression_form_version(drafted)
    )
    session$setInputs(`r-independent` = TRUE, `r-fit` = 1)
    fitted <- controller$result()$spec$models
    expect_length(fitted, 2L)
    expect_identical(fitted[[2]]$outcome_transform$kind, "none")
    expect_match(
      as.character(output$`r-model_summary`$html),
      "temperature, fitted to log(y)",
      fixed = TRUE
    )
  })
})

test_that("reopening a transformed regression shows its transforms in the controls", {
  skip_if_no_app()
  f <- skewed_positive_fixture(20, seed = 5L)
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(
      "temperature",
      outcome_transform = outcome_transform("box_cox", lambda = 0.25)
    ),
    extended = regression_model("temperature", outcome_transform = "log"),
    location = 4,
    intercept_sd = 3,
    effect_sd = 2,
    noise_sd = 0.5
  )
  record <- record_regression(
    f$record,
    fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 1),
    "baseline",
    "Reviewer",
    "Keep the fixed power",
    TRUE
  )
  shown <- new.env(parent = emptyenv())
  local_mocked_bindings(
    updateSelectInput = function(session, inputId, ..., selected = NULL) {
      shown[[inputId]] <- selected
    },
    updateNumericInput = function(session, inputId, ..., value = NULL) {
      shown[[inputId]] <- value
    },
    .package = "shiny"
  )
  shiny::testServer(regression_drawer(record), {
    session$flushReact()
    expect_identical(shown$baseline_outcome_transform, "box_cox")
    expect_equal(shown$baseline_box_cox_lambda, 0.25)
    expect_identical(shown$extended_outcome_transform, "log")
    # The browser then reports the controls back, one change at a time.
    session$setInputs(
      `r-baseline_outcome_transform` = "none",
      `r-baseline_box_cox_lambda` = 0.5,
      `r-extended_outcome_transform` = "none",
      `r-extended_box_cox_lambda` = 0.5
    )
    session$setInputs(
      `r-baseline_outcome_transform` = shown$baseline_outcome_transform,
      `r-baseline_box_cox_lambda` = shown$baseline_box_cox_lambda,
      `r-extended_outcome_transform` = shown$extended_outcome_transform
    )
    values <- controller$form_state()$values
    expect_identical(
      values$baseline$outcome_transform,
      list(kind = "box_cox", lambda = 0.25)
    )
    expect_identical(values$extended$outcome_transform, list(kind = "log"))
  })
})
