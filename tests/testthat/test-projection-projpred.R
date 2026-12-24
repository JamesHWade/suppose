# These run projpred itself, on models whose draws are supplied. They need no Stan.

skip_without_projpred <- function() {
  skip_if_not_installed("brms")
  skip_if_not_installed("projpred", "3.1.0")
}

test_that("projpred finds the predictors that matter and scores them like brms", {
  skip_without_projpred()
  fit <- yield_fit(yield ~ heat + flow)
  p <- suppressWarnings(compare_submodels(
    fit,
    yield_world(fit),
    "loo",
    predictor_costs = c(heat = 10, flow = 1),
    cost_units = "USD"
  ))
  expect_identical(p$path$term, c("(Intercept)", "heat", "flow"))
  expect_equal(p$path$cumulative_cost, c(0, 10, 11))
  expect_gt(p$path$elpd_diff[2], p$path$elpd_diff[1])
  # The largest submodel is the reference model, so it loses nothing.
  expect_equal(p$reference_size, 2)
  expect_equal(p$path$elpd_diff[3], 0)
  expect_equal(p$path$elpd - p$reference$elpd, p$path$elpd_diff)
  expect_equal(fold_shares(p)[1], 1)
  expect_true(within_one_se(p$path, p$suggested_size))
  loo <- suppressWarnings(brms::loo(fit))$estimates["elpd_loo", ]
  expect_equal(p$reference$elpd, loo[["Estimate"]], tolerance = 0.002)
  expect_equal(p$reference$elpd_se, loo[["SE"]], tolerance = 0.01)
  expect_equal(p$diagnostics$pareto_k$rows, 40)
})

test_that("latent families are scored on the outcomes themselves", {
  skip_without_projpred()
  d <- yield_data()
  d$size <- withr::with_seed(
    1,
    stats::rgamma(40, shape = 20, rate = 20 / exp(1 + d$heat / 2))
  )
  d$count <- withr::with_seed(1, stats::rpois(40, exp(1 + d$heat / 2)))
  d$share <- stats::plogis(d$yield / 3)
  least_squares <- function(y) stats::lm(y ~ heat, d)
  cases <- list(
    list(
      size ~ heat,
      stats::Gamma("log"),
      least_squares(log(d$size)),
      list(shape = 20)
    ),
    list(
      count ~ heat,
      brms::negbinomial(),
      stats::glm(count ~ heat, stats::poisson(), d),
      list(shape = 50)
    ),
    list(
      share ~ heat,
      brms::Beta(),
      least_squares(stats::qlogis(d$share)),
      list(phi = 40)
    ),
    list(
      yield ~ heat,
      brms::student(),
      least_squares(d$yield),
      list(sigma = 1, nu = 20)
    )
  )
  for (case in cases) {
    fit <- brms_fit_with_draws(
      case[[1]],
      d,
      posterior_like(case[[3]], case[[4]]),
      family = case[[2]]
    )
    world <- inspect_defaults(
      fit,
      data.frame(heat = c(-1, 1)),
      "heat",
      c(heat = "units"),
      threshold = 0.5
    )
    p <- suppressWarnings(compare_submodels(fit, world, "loo"))
    loo <- suppressWarnings(brms::loo(fit))$estimates["elpd_loo", "Estimate"]
    expect_equal(
      p$reference$elpd,
      loo,
      tolerance = 0.01,
      label = fit$family$family
    )
    expect_lt(p$path$elpd_diff[1], 0)
    expect_true(all(is.finite(unlist(p$path[-2]))))
  }
})

test_that("binary, ordered, categorical and censored outcomes score like brms", {
  skip_without_projpred()
  n <- 60
  d <- withr::with_seed(5, {
    d <- data.frame(heat = stats::rnorm(n), flow = stats::rnorm(n), tries = 6L)
    d$hits <- stats::rbinom(n, 6, stats::plogis(0.3 + 1.2 * d$heat))
    d$sold <- stats::rbinom(n, 1, stats::plogis(0.3 + 2 * d$heat))
    level <- 2 * d$heat + stats::rlogis(n)
    d$grade <- cut(level, c(-Inf, -1, 1, Inf), c("low", "mid", "high"))
    d$kind <- factor(as.character(d$grade), c("low", "mid", "high"))
    d$size <- exp(0.5 + 0.8 * d$heat + stats::rnorm(n, sd = 0.5))
    d$count <- stats::rpois(n, exp(1 + 0.6 * d$heat))
    d
  })
  d$grade <- factor(d$grade, ordered = TRUE)
  # What was seen: some values only as "at least" or "between".
  d$side <- rep(c("none", "none", "right", "interval"), length.out = n)
  d$upto <- d$size * 1.5
  d$over <- ifelse(d$side == "right", "right", "none")
  around <- function(...) {
    centers <- c(...)
    noise <- withr::with_seed(
      6,
      matrix(stats::rnorm(100 * length(centers)), 100)
    )
    draws <- sweep(noise * 0.15, 2, centers, `+`)
    colnames(draws) <- names(centers)
    cbind(draws, Intercept = 0)
  }
  binary <- around(b_Intercept = 0.3, b_heat = 1.2, b_flow = 0)
  steps <- around(
    `b_Intercept[1]` = -1,
    `b_Intercept[2]` = 1,
    b_heat = 2,
    b_flow = 0
  )
  kinds <- around(
    b_mumid_Intercept = 0.8,
    b_muhigh_Intercept = 0,
    b_mumid_heat = 2,
    b_muhigh_heat = 4,
    b_mumid_flow = 0,
    b_muhigh_flow = 0
  )
  sizes <- cbind(
    around(b_Intercept = 0.5, b_heat = 0.8, b_flow = 0),
    sigma = seq(0.4, 0.6, length.out = 100)[
      withr::with_seed(7, sample.int(100))
    ]
  )
  counts <- around(b_Intercept = 1, b_heat = 0.6, b_flow = 0)
  cases <- list(
    logit = list(sold ~ heat + flow, brms::bernoulli(), binary),
    probit = list(sold ~ heat + flow, brms::bernoulli("probit"), binary),
    cloglog = list(
      hits | trials(tries) ~ heat + flow,
      stats::binomial("cloglog"),
      binary / 2
    ),
    trials = list(
      hits | trials(tries) ~ heat + flow,
      stats::binomial(),
      binary
    ),
    ordered = list(
      grade ~ heat + flow,
      brms::cumulative(),
      cbind(steps, disc = 1)
    ),
    `ordered probit` = list(
      grade ~ heat + flow,
      brms::cumulative("probit"),
      cbind(steps / 2, disc = 1)
    ),
    categorical = list(kind ~ heat + flow, brms::categorical(), kinds),
    lognormal = list(size ~ heat + flow, brms::lognormal(), sizes),
    `censored lognormal` = list(
      size | cens(side, upto) ~ heat + flow,
      brms::lognormal(),
      sizes
    ),
    `censored counts` = list(
      count | cens(over) ~ heat + flow,
      stats::poisson(),
      counts
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    fit <- brms_fit_with_draws(case[[1]], d, case[[3]], family = case[[2]])
    p <- suppressWarnings(suppressMessages(
      compare_submodels(fit, family_world(fit), "loo")
    ))
    loo <- suppressWarnings(brms::loo(fit))$estimates["elpd_loo", ]
    expect_equal(
      p$reference$elpd,
      loo[["Estimate"]],
      tolerance = 0.005,
      label = name
    )
    expect_equal(
      p$reference$elpd_se,
      loo[["SE"]],
      tolerance = 0.02,
      label = name
    )
    expect_identical(p$path$term[2], "heat", label = name)
    expect_equal(p$suggested_size, 1, label = name)
  }
})

test_that("every submodel keeps the offset", {
  skip_without_projpred()
  d <- yield_data(60)
  d$days <- withr::with_seed(2, exp(stats::rnorm(60, 2, 1.2)))
  d$log_lines <- rep(log(1:3), 20)
  d$count <- withr::with_seed(
    2,
    stats::rpois(60, d$days * exp(d$log_lines + 0.5 + 0.4 * d$heat))
  )
  formula <- count ~ heat + flow + offset(log(days)) + offset(log_lines)
  fit <- brms_fit_with_draws(
    formula,
    d,
    posterior_like(stats::glm(formula, stats::poisson(), d), list(shape = 50)),
    family = brms::negbinomial()
  )
  world <- inspect_defaults(
    fit,
    data.frame(heat = c(-1, 1), flow = 0, days = 7, log_lines = 0),
    "heat",
    c(heat = "units", flow = "units", days = "days", log_lines = "log lines"),
    threshold = 1
  )
  p <- suppressWarnings(compare_submodels(fit, world, "loo"))
  # If the predictors had to stand in for the days, heat alone would look useless.
  expect_identical(p$path$term, c("(Intercept)", "heat", "flow"))
  expect_equal(p$suggested_size, 1)

  spec <- projection_spec(brms_introspect_model(fit))
  refmodel <- projection_refmodel(fit, spec, 1)
  fixed <- log(d$days) + d$log_lines
  expect_equal(refmodel$offset, fixed)
  expect_equal(
    refmodel$eta,
    t(brms::posterior_linpred(fit)) - fixed,
    ignore_attr = TRUE
  )
})

test_that("each fold is scored by the model that did not see it", {
  skip_without_projpred()
  d <- yield_data()
  d$size <- withr::with_seed(
    1,
    stats::rgamma(40, shape = 20, rate = 20 / exp(1 + d$heat / 2))
  )
  # Refitting would need Stan, so each fold's draws are supplied, with a shape of
  # its own.
  fit_rows <- function(rows, shape) {
    used <- d[rows, ]
    draws <- posterior_like(
      stats::lm(log(size) ~ heat, used),
      list(shape = shape)
    )
    brms_fit_with_draws(size ~ heat, used, draws, family = stats::Gamma("log"))
  }
  folds <- rep(1:4, each = 10)
  shapes <- c(5, 10, 20, 40)
  refits <- lapply(1:4, function(k) fit_rows(folds != k, shapes[k]))
  local_mocked_bindings(
    kfold = function(x, folds, K, save_fits, ...) {
      expect_true(save_fits)
      list(fits = matrix(refits[seq_len(K)], dimnames = list(NULL, "fit")))
    },
    .package = "brms"
  )
  fit <- fit_rows(1:40, 20)
  world <- inspect_defaults(
    fit,
    data.frame(heat = c(-1, 1)),
    "heat",
    c(heat = "units"),
    threshold = 0.5
  )
  p <- suppressWarnings(compare_submodels(fit, world, "kfold", folds = folds))
  held_out <- vapply(
    1:4,
    function(k) {
      density <- exp(brms::log_lik(refits[[k]], newdata = d[folds == k, ]))
      sum(log(colMeans(density)))
    },
    numeric(1)
  )
  expect_equal(p$reference$elpd, sum(held_out))
  expect_equal(p$validation$fold_rows, rep(10, 4))
  expect_null(p$diagnostics$pareto_k)
})

test_that("a limited search that finds nothing good enough suggests nothing", {
  skip_without_projpred()
  d <- yield_data()
  d$both <- 1 + 3 * d$heat + 3 * d$flow + 0.1 * d$yield
  draws <- posterior_like(stats::lm(both ~ heat + flow, d), list(sigma = 0.3))
  fit <- brms_fit_with_draws(both ~ heat + flow, d, draws)
  world <- inspect_defaults(
    fit,
    data.frame(heat = c(-1, 1), flow = 0),
    "heat",
    c(heat = "units", flow = "units"),
    threshold = 0.5
  )
  p <- suppressWarnings(compare_submodels(fit, world, "loo", max_terms = 1))
  expect_equal(p$path$size, 0:1)
  expect_null(p$suggested_size)
  expect_null(p$reference_size)
})

test_that("a group-level term is one of the terms", {
  skip_without_projpred()
  fit <- site_fit()
  world <- yield_world(fit, group_scope = "population_mean")
  p <- suppressWarnings(suppressMessages(compare_submodels(
    fit,
    world,
    "loo",
    known_groups_reason = "The same four sites.",
    predictor_costs = c(heat = 5, flow = 2, site = 0),
    cost_units = "USD"
  )))
  expect_setequal(p$path$term, c("(Intercept)", "heat", "flow", "(1 | site)"))
  expect_equal(p$path$cumulative_cost[4], 7)
})
