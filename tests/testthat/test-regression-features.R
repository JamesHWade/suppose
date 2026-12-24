multi_predictor_fixture <- function(
  n = 36L,
  temp_unit = "degC",
  seed = 101L
) {
  withr::local_seed(seed)
  x <- suppose_example()
  temperature_c <- round(stats::runif(n, 130, 170), 1)
  temperature_c[1:2] <- c(130, 170)
  temperature <- if (temp_unit %in% c("K", "degK", "kelvin")) {
    temperature_c + 273.15
  } else if (temp_unit %in% c("F", "degF", "\u00b0F", "fahrenheit")) {
    temperature_c * 9 / 5 + 32
  } else {
    temperature_c
  }
  duration <- round(stats::runif(n, 20, 90), 1)
  duration[1:2] <- c(20, 90)
  humidity <- round(stats::runif(n, 20, 70), 1)
  catalyst <- round(stats::runif(n, 0, 2), 2)
  catalyst[1] <- 0
  thickness <- round(stats::runif(n, 1, 3), 2)
  z_t <- (temperature_c - 150) / 20
  z_d <- (duration - 55) / 35
  y <- 58 +
    6 * z_t +
    12 * log(duration / 45) +
    7 * z_t * z_d -
    4 * z_t^2 +
    3 * sqrt(catalyst) -
    1.5 * (1 / thickness) +
    stats::rnorm(n, 0, 1.2)
  rows <- data.frame(
    observation_id = paste0("m", seq_len(n)),
    condition = as.character(temperature_c),
    outcome = y,
    batch = paste0("mb", seq_len(n)),
    specimen = paste0("ms", seq_len(n)),
    observed_at = "unknown"
  )
  o <- import_observations(
    rows,
    "synthetic:multi-predictor",
    "Invented independent preparations",
    "Synthetic analyst",
    "MPa",
    "update",
    "explored"
  )
  x <- record_observations(x, o, "Synthetic multi-predictor dataset")
  data <- data.frame(
    observation_id = rows$observation_id,
    temperature = temperature,
    duration = duration,
    humidity = humidity,
    catalyst = catalyst,
    thickness = thickness
  )
  units <- c(
    temperature = temp_unit,
    duration = "minutes",
    humidity = "pct",
    catalyst = "wt_pct",
    thickness = "mm"
  )
  predictors <- regression_predictors(
    x,
    x$observations[[1]]$id,
    data,
    units,
    "synthetic:multi-covariates",
    "Synthetic analyst"
  )
  x <- record_predictors(x, predictors)
  list(record = x, design = predictors, rows = rows, data = data, units = units)
}

test_that("regression_predictors supports 1 to 5 numeric predictors and rejects 6", {
  f <- multi_predictor_fixture(18)
  expect_identical(
    names(f$design$units),
    c("temperature", "duration", "humidity", "catalyst", "thickness")
  )
  too_many <- f$data
  too_many$extra <- seq_len(nrow(too_many))
  expect_error(
    regression_predictors(
      f$record,
      f$record$observations[[1]]$id,
      too_many,
      c(f$units, extra = "units"),
      "synthetic:too-many",
      "Analyst"
    ),
    class = "suppose_error"
  )
})

test_that("derived feature constructors enforce hierarchy, rationale, uniqueness, and term limits", {
  expect_error(
    feature_interaction("temperature", "temperature", "Self interaction"),
    class = "suppose_feature"
  )
  expect_error(
    feature_interaction("temperature", "duration", ""),
    class = "suppose_error"
  )
  expect_error(
    feature_log("duration", "Log time", ref = 0),
    class = "suppose_domain"
  )
  expect_error(
    regression_model(
      "temperature",
      derived = list(feature_interaction("temperature", "duration", "Coupling"))
    ),
    class = "suppose_hierarchy"
  )
  expect_error(
    regression_model(
      "duration",
      derived = list(feature_quadratic("temperature", "Curvature"))
    ),
    class = "suppose_hierarchy"
  )
  expect_error(
    regression_model(
      c("temperature", "duration"),
      derived = list(
        feature_interaction("temperature", "duration", "First"),
        feature_interaction("duration", "temperature", "Reversed duplicate")
      )
    ),
    class = "suppose_feature"
  )
  # More than 8 non-intercept terms rejected.
  expect_error(
    regression_model(
      c("temperature", "duration", "humidity", "catalyst", "thickness"),
      derived = list(
        feature_interaction("temperature", "duration", "r1"),
        feature_interaction("temperature", "humidity", "r2"),
        feature_quadratic("temperature", "r3"),
        feature_quadratic("duration", "r4")
      )
    ),
    class = "suppose_design"
  )
  # Bare character vector rejected cleanly instead of silently coerced.
  f <- multi_predictor_fixture(18)
  expect_error(
    regression_prior(f$record, f$design$id, c("temperature", "duration")),
    "regression_model"
  )
})

test_that("all six derived features freeze predictor-only transforms and match exact marginal-likelihood LOO", {
  f <- multi_predictor_fixture(30)
  base_mod <- regression_model(
    c("temperature", "duration", "catalyst", "thickness")
  )
  ext_mod <- regression_model(
    c("temperature", "duration"),
    derived = list(
      feature_interaction(
        "temperature",
        "duration",
        "Thermal curing may depend on duration"
      ),
      feature_quadratic("temperature", "Possible over-cure curvature"),
      feature_log("duration", "Diminishing returns with cure time"),
      feature_arrhenius("temperature", "Arrhenius kinetic scaling in 1/T_K"),
      feature_sqrt("catalyst", "Square-root catalytic concentration effect"),
      feature_reciprocal("thickness", "Inverse thickness diffusion scaling")
    )
  )
  expect_length(ext_mod$model_terms, 8L)
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = base_mod,
    extended = ext_mod,
    location = 58,
    intercept_sd = 10,
    effect_sd = 12,
    noise_sd = 3
  )
  expect_identical(spec$comparison_type, "non_nested")
  expect_true(spec$settings$derived_sd_suggested)
  expect_equal(spec$settings$derived_sd, 6)
  expect_true(any(grepl("Non-nested", spec$assumptions)))
  expect_true(any(grepl("273.15", spec$assumptions)))
  expect_true(any(grepl("half of effect_sd", spec$assumptions)))

  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 7)

  # Independent marginal-likelihood ratio oracle for every LOO score on both models.
  marginal <- function(design, y, prior) {
    n <- length(y)
    covariance <- diag(n) + design %*% diag(prior$v_diagonal) %*% t(design)
    residual <- y - drop(design %*% prior$mean)
    rate <- prior$rate +
      drop(crossprod(residual, solve(covariance, residual))) / 2
    lgamma(prior$shape + n / 2) -
      lgamma(prior$shape) +
      prior$shape * log(prior$rate) -
      (prior$shape + n / 2) * log(rate) -
      n / 2 * log(2 * pi) -
      as.numeric(determinant(covariance, logarithm = TRUE)$modulus) / 2
  }
  for (k in seq_along(spec$priors)) {
    prior <- spec$priors[[k]]
    design <- regression_design_matrix(f$data[-1], spec, prior$label)
    full <- marginal(design, f$rows$outcome, prior)
    expected <- vapply(
      seq_len(nrow(design)),
      function(i) {
        full - marginal(design[-i, , drop = FALSE], f$rows$outcome[-i], prior)
      },
      numeric(1)
    )
    actual <- vapply(fit$fits[[k]]$loo, `[[`, numeric(1), "log_score")
    expect_equal(actual, expected, tolerance = 1e-10)
  }
})

test_that("Arrhenius enforces strict temperature units, converts C/F to K identically, and rejects T_K <= 0", {
  fc <- multi_predictor_fixture(24, temp_unit = "degC", seed = 55)
  fk <- multi_predictor_fixture(24, temp_unit = "K", seed = 55)
  ff <- multi_predictor_fixture(24, temp_unit = "\u00b0F", seed = 55)
  mod <- regression_model(
    "duration",
    derived = list(feature_arrhenius(
      "temperature",
      "Thermal activation kinetics"
    ))
  )
  sc <- regression_prior(
    fc$record,
    fc$design$id,
    baseline = mod,
    location = 58,
    effect_sd = 10,
    derived_sd = 8,
    noise_sd = 3
  )
  sk <- regression_prior(
    fk$record,
    fk$design$id,
    baseline = mod,
    location = 58,
    effect_sd = 10,
    derived_sd = 8,
    noise_sd = 3
  )
  sf <- regression_prior(
    ff$record,
    ff$design$id,
    baseline = mod,
    location = 58,
    effect_sd = 10,
    derived_sd = 8,
    noise_sd = 3
  )
  expect_false(sc$settings$derived_sd_suggested)
  expect_true(any(grepl("converts degC to Kelvin", sc$assumptions)))
  expect_true(any(grepl("converts \u00b0F to Kelvin", sf$assumptions)))
  expect_true(any(grepl("directly from Kelvin", sk$assumptions)))

  fit_c <- fit_regression(fc$record, sc, TRUE, TRUE, draws = 200, seed = 11)
  fit_k <- fit_regression(fk$record, sk, TRUE, TRUE, draws = 200, seed = 11)
  fit_f <- fit_regression(ff$record, sf, TRUE, TRUE, draws = 200, seed = 11)
  expect_equal(
    fit_c$fits[[1]]$posterior$mean,
    fit_k$fits[[1]]$posterior$mean,
    tolerance = 1e-10
  )
  expect_equal(
    fit_f$fits[[1]]$posterior$mean,
    fit_k$fits[[1]]$posterior$mean,
    tolerance = 1e-10
  )
  expect_equal(fit_c$fits[[1]]$elpd, fit_k$fits[[1]]$elpd, tolerance = 1e-10)
  expect_equal(fit_f$fits[[1]]$elpd, fit_k$fits[[1]]$elpd, tolerance = 1e-10)

  # Reject non-temperature units.
  expect_error(
    regression_prior(
      fc$record,
      fc$design$id,
      baseline = regression_model(
        "temperature",
        derived = list(feature_arrhenius("duration", "Invalid non-temp unit"))
      )
    ),
    class = "suppose_units"
  )

  # Reject T_K <= 0 in fitting data.
  bad_f <- multi_predictor_fixture(12, temp_unit = "degC", seed = 55)
  bad_data <- bad_f$data
  bad_data$temperature[1] <- -273.15
  bad_pred <- regression_predictors(
    bad_f$record,
    bad_f$record$observations[[1]]$id,
    bad_data,
    bad_f$units,
    "synthetic:abs-zero",
    "Analyst"
  )
  bad_rec <- record_predictors(bad_f$record, bad_pred)
  expect_error(
    regression_prior(
      bad_rec,
      bad_pred$id,
      baseline = regression_model(
        derived = list(feature_arrhenius(
          "temperature",
          "Absolute zero invalid"
        ))
      )
    ),
    class = "suppose_domain"
  )
})

test_that("domain restrictions reject invalid predictor values in prior and predict_regression", {
  f <- multi_predictor_fixture(18)
  # catalyst has 0, so sqrt succeeds while log and reciprocal fail.
  expect_error(
    regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(
        derived = list(feature_log("catalyst", "Log zero invalid"))
      )
    ),
    class = "suppose_domain"
  )
  expect_error(
    regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(
        derived = list(feature_reciprocal(
          "catalyst",
          "Reciprocal zero invalid"
        ))
      )
    ),
    class = "suppose_domain"
  )
  sqrt_spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(
      "temperature",
      derived = list(
        feature_sqrt("catalyst", "Valid at zero"),
        feature_log("duration", "Positive duration"),
        feature_arrhenius("temperature", "Kelvin kinetics")
      )
    ),
    location = 58
  )
  fit <- fit_regression(f$record, sqrt_spec, TRUE, TRUE, draws = 200)
  # predict_regression takes ONLY original source_predictors in original units.
  pred <- predict_regression(
    fit,
    data.frame(
      temperature = c(150, 200),
      catalyst = c(0, 1),
      duration = c(45, 50)
    )
  )
  expect_identical(
    pred$source_predictors,
    c("temperature", "catalyst", "duration")
  )
  expect_identical(
    vapply(pred$rows, `[[`, logical(1), "outside_observed_range"),
    c(FALSE, TRUE)
  )
  expect_identical(pred$rows[[2]]$outside_predictors, "temperature")

  # Domain-violating prediction inputs fail early.
  expect_error(
    predict_regression(
      fit,
      data.frame(temperature = 150, catalyst = -0.1, duration = 45)
    ),
    class = "suppose_domain"
  )
  expect_error(
    predict_regression(
      fit,
      data.frame(temperature = 150, catalyst = 0.5, duration = 0)
    ),
    class = "suppose_domain"
  )
  expect_error(
    predict_regression(
      fit,
      data.frame(temperature = -280, catalyst = 0.5, duration = 45)
    ),
    class = "suppose_domain"
  )
})

test_that("nested comparisons preserve identical shared priors and conditional prior_changes expose interaction/curvature", {
  f <- multi_predictor_fixture(24)
  base <- regression_model(c("temperature", "duration"))
  ext <- regression_model(
    c("temperature", "duration"),
    derived = list(
      feature_interaction("temperature", "duration", "Coupling"),
      feature_quadratic("temperature", "Thermal peak")
    )
  )
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = base,
    extended = ext,
    location = 58,
    intercept_sd = 10,
    effect_sd = 12,
    derived_sd = 6,
    noise_sd = 3
  )
  expect_identical(spec$comparison_type, "nested")
  expect_identical(spec$priors[[1]]$mean, spec$priors[[2]]$mean[1:3])
  expect_identical(
    spec$priors[[1]]$v_diagonal,
    spec$priors[[2]]$v_diagonal[1:3]
  )

  # Conditional prior changes include low/high partner and lower/upper half curvature.
  conds <- vapply(
    spec$prior_changes,
    function(x) x$conditioning %||% "",
    character(1)
  )
  expect_true(any(grepl("lower half", conds)))
  expect_true(any(grepl("upper half", conds)))
  expect_true(any(grepl("duration = 20 minutes \\(low\\)", conds)))
  expect_true(any(grepl("duration = 90 minutes \\(high\\)", conds)))
  expect_true(any(grepl("temperature = 130 degC \\(low\\)", conds)))
  expect_true(any(grepl("temperature = 170 degC \\(high\\)", conds)))
})

test_that("sample-size, collinearity, and LOO fold rank guardrails fail cleanly", {
  # n = 10 with 8 non-intercept terms -> p = 9 -> needs max(6, 12) = 12.
  small <- multi_predictor_fixture(10)
  big_mod <- regression_model(
    c("temperature", "duration", "humidity", "catalyst", "thickness"),
    derived = list(
      feature_interaction("temperature", "duration", "r1"),
      feature_quadratic("temperature", "r2"),
      feature_log("duration", "r3")
    )
  )
  expect_error(
    regression_prior(small$record, small$design$id, baseline = big_mod),
    class = "suppose_design"
  )

  # Two-level predictor with quadratic term is collinear with intercept (z^2 == 1).
  f2 <- regression_fixture(12)
  two_lvl <- f2$data
  two_lvl$temperature <- rep(c(140, 160), 6)
  p2 <- regression_predictors(
    f2$record,
    f2$record$observations[[1]]$id,
    two_lvl,
    c(temperature = "degC", duration = "minutes"),
    "synthetic:two-level",
    "Analyst"
  )
  rec2 <- record_predictors(f2$record, p2)
  spec2 <- regression_prior(
    rec2,
    p2$id,
    baseline = regression_model(
      "temperature",
      derived = list(feature_quadratic("temperature", "Cannot fit on 2 levels"))
    )
  )
  expect_error(
    fit_regression(rec2, spec2, TRUE, TRUE, draws = 200),
    class = "suppose_design"
  )

  # Single third level at row 1: full design has rank 3, but LOO fold -1 drops to rank 2!
  fragile <- two_lvl
  fragile$temperature[1] <- 150
  p3 <- regression_predictors(
    f2$record,
    f2$record$observations[[1]]$id,
    fragile,
    c(temperature = "degC", duration = "minutes"),
    "synthetic:loo-fragile",
    "Analyst"
  )
  rec3 <- record_predictors(f2$record, p3)
  spec3 <- regression_prior(
    rec3,
    p3$id,
    baseline = regression_model(
      "temperature",
      derived = list(feature_quadratic("temperature", "Fragile curvature"))
    )
  )
  expect_error(
    fit_regression(rec3, spec3, TRUE, TRUE, draws = 200),
    class = "suppose_design"
  )
})

test_that("derived-feature and pure-derived regressions round-trip cleanly through JSON and record_summary", {
  f <- multi_predictor_fixture(24)
  base <- regression_model(c("temperature", "duration"))
  ext <- regression_model(
    derived = list(
      feature_arrhenius("temperature", "Kinetic scaling"),
      feature_log("duration", "Log-time diminishing returns", ref = 45)
    )
  )
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = base,
    extended = ext,
    location = 58,
    effect_sd = 12,
    derived_sd = 8,
    noise_sd = 3
  )
  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 3)
  rec <- record_regression(
    f$record,
    fit,
    "extended",
    "Reviewer",
    "Non-nested kinetic/log-time comparison retained for inspection",
    TRUE
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(rec, path)
  reopened <- read_record(path)
  expect_identical(json_data(reopened), json_data(rec))
  expect_identical(
    reopened$regressions[[1]]$result$spec$models[[2]]$predictors,
    character()
  )
  expect_equal(
    reopened$regressions[[1]]$result$spec$models[[2]]$derived[[2]]$ref,
    45
  )
  expect_identical(
    reopened$regressions[[1]]$result$spec$models[[2]]$derived[[1]]$rationale,
    "Kinetic scaling"
  )
  summary <- record_summary(reopened)
  expect_length(summary$regressions, 1L)
  expect_identical(
    summary$regressions[[1]]$result$spec$comparison_type,
    "non_nested"
  )
})

test_that("the same interaction written either way round is the same term", {
  f <- multi_predictor_fixture(24)
  one <- list(feature_interaction("temperature", "duration", "Coupling"))
  other <- list(feature_interaction("duration", "temperature", "Coupling"))
  additive <- c("temperature", "duration")
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(additive, one),
    extended = regression_model(c(additive, "humidity"), other)
  )
  expect_identical(spec$comparison_type, "nested")
  expect_error(
    regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(additive, one),
      extended = regression_model(additive, other)
    ),
    "must differ",
    class = "suppose_design"
  )
})

test_that("half-range prior changes split the observed range, not a supplied center", {
  f <- multi_predictor_fixture(24)
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model(
      "temperature",
      feature_quadratic("temperature", "Thermal peak")
    ),
    centers = c(temperature = 100)
  )
  ends <- lapply(spec$prior_changes, function(d) c(d$from, d$to))
  expect_equal(ends, list(c(130, 150), c(150, 170)))
})

test_that("a non-nested comparison previews what each model's priors imply", {
  f <- multi_predictor_fixture(24)
  additive <- regression_model(c("temperature", "duration"))
  replaced <- regression_model(
    "temperature",
    feature_log("duration", "Diminishing return")
  )
  models_shown <- function(extended) {
    spec <- regression_prior(f$record, f$design$id, additive, extended)
    unique(vapply(spec$prior_changes, `[[`, character(1), "model"))
  }
  expect_identical(models_shown(replaced), c("baseline", "extended"))
  # Nested models share their priors, so the extended model shows them all.
  nested <- regression_model(c("temperature", "duration", "humidity"))
  expect_identical(models_shown(nested), "extended")
})

# The shape a regression had before derived features: one ordered set of
# predictors, a flat list of transforms, and fits that name only their terms.
earlier_regression_record <- function(f, fit) {
  spec <- unclass(fit$spec)
  spec$predictors <- spec$source_predictors
  spec$transforms <- spec$transforms$predictors
  spec$priors <- lapply(spec$priors, function(p) {
    p[c("mean", "v_diagonal", "shape", "rate", "terms", "label")]
  })
  spec$settings[c("derived_sd", "derived_sd_suggested")] <- NULL
  spec[c("source_predictors", "models", "comparison_type")] <- NULL
  result <- unclass(fit)
  result$spec <- seal(
    spec[setdiff(names(spec), c("type", "id"))],
    "suppose_regression_spec"
  )
  result$fits <- lapply(result$fits, function(x) {
    x[setdiff(names(x), c("source_predictors", "model_terms", "derived"))]
  })
  result$comparison$comparison_type <- NULL
  result <- result[setdiff(names(result), c("type", "id", "search_history"))]
  record_regression(
    f$record,
    seal(result, "suppose_regression"),
    "extended",
    "Reviewer",
    "Retained before derived features existed",
    TRUE
  )
}

test_that("a regression saved before derived features still predicts and continues", {
  f <- regression_fixture(12)
  fit <- fit_regression(
    f$record,
    regression_test_prior(f),
    TRUE,
    TRUE,
    draws = 200
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(earlier_regression_record(f, fit), path)
  record <- read_record(path)
  entry <- record$regressions[[1]]
  expect_null(entry$result$spec$models)

  new_case <- data.frame(temperature = 155, duration = 65)
  expect_equal(
    predict_regression(entry$result, new_case)$rows,
    predict_regression(fit, new_case)$rows
  )
  expect_identical(
    regression_inventory(record)[[1]]$source_predictors,
    c("temperature", "duration")
  )
  details <- as.character(regression_prior_details(entry$result$spec))
  expect_match(
    details,
    "expected outcome 54 MPa, marginal prior SD 10",
    fixed = TRUE
  )
  expect_match(details, "marginal SD 20 per meaningful change", fixed = TRUE)
  expect_no_match(details, "derived features use")
  continued <- workbench_form_preview(record, "regression", list())$fit
  expect_identical(
    lapply(continued$models, `[[`, "model_terms"),
    list("temperature", c("temperature", "duration"))
  )
})

test_that("prior changes work when a supplied center is outside a feature's domain", {
  fx <- multi_predictor_fixture()
  preview <- function(feature, centers) {
    regression_prior(
      fx$record,
      fx$design$id,
      regression_model(c("temperature", "duration"), derived = list(feature)),
      location = 58,
      centers = centers
    )
  }
  why <- "Response may level off"
  # Every measured value is allowed; only the reference value is not.
  cases <- list(
    list(feature_log("duration", rationale = why), c(duration = 0)),
    list(feature_reciprocal("duration", rationale = why), c(duration = 0)),
    list(feature_sqrt("duration", rationale = why), c(duration = -5)),
    list(
      feature_arrhenius("temperature", rationale = why),
      c(temperature = -300)
    )
  )
  for (case in cases) {
    outside <- preview(case[[1]], case[[2]])
    inside <- preview(case[[1]], NULL)
    # These terms add up, so where the other predictor is held cannot matter.
    expect_equal(
      lapply(outside$prior_changes, `[`, c("from", "to", "mean", "upper")),
      lapply(inside$prior_changes, `[`, c("from", "to", "mean", "upper"))
    )
  }
})

test_that("models made only of derived features compare as nested or not", {
  f <- regression_fixture()
  log_duration <- feature_log("duration", rationale = "Diminishing returns")
  sqrt_temperature <- feature_sqrt("temperature", rationale = "Softer rise")
  compare <- function(baseline, extended) {
    regression_prior(
      f$record,
      f$design$id,
      baseline = regression_model(derived = baseline),
      extended = regression_model(derived = extended),
      location = 54,
      intercept_sd = 10,
      effect_sd = 20,
      noise_sd = 3
    )$comparison_type
  }
  expect_identical(
    compare(list(log_duration), list(log_duration, sqrt_temperature)),
    "nested"
  )
  expect_identical(
    compare(list(log_duration), list(sqrt_temperature)),
    "non_nested"
  )
  expect_error(
    compare(list(log_duration), list(log_duration)),
    class = "suppose_design"
  )
})
