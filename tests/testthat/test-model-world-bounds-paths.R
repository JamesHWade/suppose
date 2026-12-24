test_that("censored observations are marked, and predictions describe the outcome itself", {
  skip_if_not_installed("brms")
  skip_if_not_installed("ggplot2")

  d_cens <- data.frame(
    x = seq(1, 10, length.out = 12),
    y = c(5, 6, 7, 8, 9, 10, 10, 10, 4, 5, 6, 7),
    status = c(
      "none",
      "none",
      "none",
      "none",
      "right",
      "right",
      "left",
      "left",
      "interval",
      "interval",
      "none",
      "none"
    ),
    y2 = c(NA, NA, NA, NA, NA, NA, NA, NA, 6, 7.5, NA, NA)
  )
  fit_cens <- make_mock_brmsfit(
    y | cens(status, y2) ~ x,
    data = d_cens,
    family = stats::gaussian()
  )
  scen <- data.frame(x = seq(1, 10, by = 1))

  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 4 + 0.7 * newdata$x, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 4 + 0.7 * newdata$x, "*") + 0.5
    },
    code = {
      w_cens <- inspect_defaults(
        fit_cens,
        scen,
        "x",
        c(x = "hr"),
        threshold = 8
      )
      expect_true(isTRUE(w_cens$censoring_disclosed))
      expect_true(any(grepl("uncensored latent outcome", w_cens$structure)))
      statuses <- vapply(
        w_cens$fitting_points,
        function(pt) pt$censoring,
        character(1)
      )
      expect_setequal(unique(statuses), c("exact", "right", "left", "interval"))
      iv_pts <- Filter(
        function(pt) identical(pt$censoring, "interval"),
        w_cens$fitting_points
      )
      expect_true(all(vapply(
        iv_pts,
        function(pt) is.numeric(pt$y_upper) && pt$y_upper >= pt$y,
        logical(1)
      )))
      p <- plot_model_world(w_cens)
      expect_s3_class(p, "ggplot")
      geom_classes <- vapply(
        p$layers,
        function(l) class(l$geom)[1],
        character(1)
      )
      expect_true("GeomSegment" %in% geom_classes)
      rec <- record_model_implication(
        elicitation_record(claim("Censored check", "A")),
        w_cens,
        claim("Latent curve exceeds observed right-censored cap.", "A"),
        position = "qualify",
        reason = "Right censoring at 10.",
        challenge = "Extend observation window.",
        author = "A",
        reviewed = TRUE,
        scenario = 5L
      )
      path <- withr::local_tempfile(fileext = ".json")
      write_record(rec, path)
      expect_equal(read_record(path), rec)
    }
  )
})

test_that("truncated predictions are finite and stay inside the bounds", {
  skip_if_not_installed("brms")
  d_tr <- data.frame(x = 1:10, y = seq(10, 80, length.out = 10))
  fit_tr <- make_mock_brmsfit(
    y | trunc(lb = 0, ub = 100) ~ x,
    data = d_tr,
    family = stats::gaussian()
  )
  scen <- data.frame(x = 1:10)

  # Failure path: non-finite brms truncated expectation
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      matrix(NaN, length(draw_ids), nrow(newdata))
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      matrix(50, length(draw_ids), nrow(newdata))
    },
    code = {
      expect_error(
        inspect_defaults(fit_tr, scen, "x", c(x = "u"), threshold = 50),
        class = "suppose_prediction"
      )
    }
  )

  # Failure path: out-of-bounds prediction
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      matrix(120, length(draw_ids), nrow(newdata))
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      matrix(50, length(draw_ids), nrow(newdata))
    },
    code = {
      expect_error(
        inspect_defaults(fit_tr, scen, "x", c(x = "u"), threshold = 50),
        class = "suppose_prediction"
      )
    }
  )

  # Success path
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 10 + 7 * newdata$x, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 10 + 7 * newdata$x, "*") + 1
    },
    code = {
      w_tr <- inspect_defaults(fit_tr, scen, "x", c(x = "u"), threshold = 50)
      expect_equal(w_tr$truncation_bounds, list(lb = 0, ub = 100))
      expect_true(any(grepl("Truncated response", w_tr$structure)))
    }
  )
})

test_that("temporal autocorrelation needs a scope, and spatial terms are refused", {
  skip_if_not_installed("brms")
  d_ar <- data.frame(t = 1:10, y = cumsum(rnorm(10)))
  fit_ar <- make_mock_brmsfit(
    brms::bf(y ~ t + ar(time = t, p = 1)),
    data = d_ar,
    family = stats::gaussian()
  )
  scen <- data.frame(t = 1:10)

  # Missing autocor_scope rejected
  expect_error(
    inspect_defaults(fit_ar, scen, "t", c(t = "day"), threshold = 0),
    class = "suppose_autocor_scope"
  )
  # Invalid autocor_scope rejected
  expect_error(
    inspect_defaults(
      fit_ar,
      scen,
      "t",
      c(t = "day"),
      threshold = 0,
      autocor_scope = "invalid"
    ),
    class = "suppose_autocor_scope"
  )
  # Spatial car rejected
  fit_car <- make_mock_brmsfit(
    brms::bf(y ~ t + car(W)),
    data = d_ar,
    family = stats::gaussian()
  )
  expect_error(
    inspect_defaults(fit_car, scen, "t", c(t = "day"), threshold = 0),
    class = "suppose_unsupported"
  )

  # sequential_path vs marginal_no_autocor
  cap_ac <- with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 0.5 * newdata$t, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 0.5 * newdata$t, "*") + 0.2
    },
    code = {
      w_seq <- inspect_defaults(
        fit_ar,
        scen,
        "t",
        c(t = "day"),
        threshold = 2,
        autocor_scope = "sequential_path"
      )
      w_marg <- inspect_defaults(
        fit_ar,
        scen,
        "t",
        c(t = "day"),
        threshold = 2,
        autocor_scope = "marginal_no_autocor"
      )
      expect_identical(w_seq$autocor_scope, "sequential_path")
      expect_true(any(grepl(
        "correlated sequential trajectory",
        w_seq$structure
      )))
      expect_identical(w_marg$autocor_scope, "marginal_no_autocor")
      expect_true(any(grepl(
        "omitted from these scenario predictions",
        w_marg$structure
      )))
      expect_false(world_comparable(w_seq, w_marg))
      rec <- record_model_implication(
        elicitation_record(claim("Autocor check", "A")),
        w_seq,
        claim("Sequential trajectory reflects AR(1) persistence.", "A"),
        position = "qualify",
        reason = "Persistence across adjacent days.",
        challenge = "Measure next 5 days.",
        author = "A",
        reviewed = TRUE,
        scenario = 5L
      )
      path <- withr::local_tempfile(fileext = ".json")
      write_record(rec, path)
      expect_equal(read_record(path), rec)
    }
  )
  expect_true(cap_ac$calls[[1]]$incl_autocor)
  expect_false(cap_ac$calls[[2]]$incl_autocor)
})

test_that("cens() may be an expression", {
  skip_if_not_installed("brms")
  d <- data.frame(x = 1:6, time = 1:6, event = c(1, 1, 1, 1, 0, 0))
  fit <- brms_fit_with_draws(
    time | cens(1 - event) ~ x,
    d,
    cbind(b_Intercept = 0, b_x = rep(0.1, 60), sigma = 1, Intercept = 0),
    family = brms::lognormal()
  )
  w <- inspect_defaults(
    fit,
    data.frame(x = 1:3),
    "x",
    c(x = "mm"),
    threshold = 1
  )
  # Where no event was seen, the true time is only known to be longer.
  expect_identical(
    vapply(w$fitting_points, `[[`, "", "censoring"),
    c(rep("exact", 4), rep("right", 2))
  )
})

test_that("an interval of counts is shown on the scale of the outcome", {
  skip_if_not_installed("brms")
  d <- data.frame(
    x = 1:6,
    n = c(10L, 20L, 10L, 20L, 10L, 20L),
    y = c(4L, 4L, 5L, 6L, 7L, 8L),
    upper = c(8L, 8L, 5L, 6L, 7L, 8L),
    seen = c("interval", "interval", rep("none", 4))
  )
  fit <- function(formula) {
    brms_fit_with_draws(
      formula,
      d,
      cbind(b_Intercept = 0, b_x = rep(0, 60), Intercept = 0),
      family = stats::binomial()
    )
  }
  look <- function(fit) {
    inspect_defaults(
      fit,
      data.frame(x = 1:3, n = 10L),
      "x",
      c(x = "mm", n = "accounts"),
      threshold = 0.5
    )$fitting_points
  }
  shown <- look(fit(y | trials(n) + cens(seen, upper) ~ x))
  # 4 to 8 successes of 10, then of 20.
  expect_equal(vapply(shown[1:2], `[[`, 0, "y"), c(0.4, 0.2))
  expect_equal(vapply(shown[1:2], `[[`, 0, "y_upper"), c(0.8, 0.4))
  expect_null(shown[[3]]$y_upper)
  # The bound may be the number of trials itself.
  shown <- look(fit(y | trials(n) + cens(seen, n) ~ x))
  expect_equal(vapply(shown[1:2], `[[`, 0, "y_upper"), c(1, 1))
})

test_that("cens() and trunc() arguments may be named, in any order", {
  skip_if_not_installed("brms")
  d <- data.frame(low = c(1, 2, 3), high = c(4, 2, 3), seen = c(2, 0, 1))
  adforms <- function(formula) {
    brms::brmsterms(brms::bf(formula))$adforms
  }
  for (formula in list(
    low | cens(seen, high) ~ 1,
    low | cens(y2 = high, x = seen) ~ 1,
    low | cens(y2 = high, seen) ~ 1
  )) {
    cens <- brms_parse_cens(adforms(formula), d)
    expect_identical(cens$status, c("interval", "exact", "right"))
    expect_identical(cens$y2, d$high)
  }
  for (formula in list(
    low | trunc(0, 5) ~ 1,
    low | trunc(ub = 5, lb = 0) ~ 1,
    low | trunc(ub = 5, 0) ~ 1
  )) {
    trunc <- brms_parse_trunc(adforms(formula))
    expect_identical(c(trunc$lb, trunc$ub), c(0, 5))
  }
  expect_null(brms_parse_trunc(adforms(low | trunc(ub = 5) ~ 1))$lb)
})

test_that("a column that marks censoring can also be a predictor", {
  skip_if_not_installed("brms")
  d <- data.frame(x = 1:6, time = 1:6, event = c(1, 1, 1, 1, 0, 0))
  fit <- brms_fit_with_draws(
    time | cens(1 - event) ~ x + event,
    d,
    cbind(
      b_Intercept = 1,
      b_x = rep(0, 60),
      b_event = 2,
      sigma = 1,
      Intercept = 0
    ),
    family = stats::gaussian()
  )
  look <- function(...) {
    scenarios <- data.frame(x = 1:3, ...)
    units <- stats::setNames(rep("unit", ncol(scenarios)), names(scenarios))
    inspect_defaults(fit, scenarios, "x", units, threshold = 1)
  }
  expect_equal(unique(unlist(look(event = 1)$expected)), 3)
  expect_error(look(), "Missing: \"event\"")
})

series_fit <- function(ac, draws, extra = NULL, family = stats::gaussian()) {
  d <- expand.grid(day = 1:5, site = c("a", "b"), stringsAsFactors = TRUE)
  d$x <- as.numeric(d$day)
  d$y <- as.numeric(d$day)
  brms_fit_with_draws(
    stats::as.formula(paste("y ~ 1 + x +", ac)),
    d,
    cbind(
      b_Intercept = rep(10, draws),
      b_x = 0,
      extra,
      sigma = 2,
      Intercept = 10
    ),
    family = family
  )
}

series_world <- function(fit, scope, scenarios, units, draws) {
  inspect_defaults(
    fit,
    scenarios,
    "day",
    units,
    threshold = 1,
    autocor_scope = scope,
    draws = draws
  )
}

test_that("a sequential path carries each outcome's residual into the next", {
  skip_if_not_installed("brms")
  n <- 1000
  days <- data.frame(day = 1:4, x = 1, site = "new series")
  units <- c(day = "day", x = "mm", site = "site")
  rho <- 0.8
  # Both ways of writing the same term; the second relies on argument order.
  for (term in c("ar(time = day, gr = site)", "ar(day, site)")) {
    fit <- series_fit(term, n, cbind(`ar[1]` = rep(rho, n)))
    w <- series_world(fit, "sequential_path", days, units, n)
    path <- world_matrix(w, "future")
    expect_equal(unique(unlist(w$expected)), 10)
    expect_equal(
      apply(path, 2, stats::sd),
      2 * sqrt(cumsum(rho^(2 * 0:3))),
      tolerance = 0.1
    )
    expect_equal(
      stats::cor(path[, 1], path[, 2]),
      rho / sqrt(1 + rho^2),
      tolerance = 0.1
    )
    apart <- world_matrix(
      series_world(fit, "marginal_no_autocor", days, units, n),
      "future"
    )
    expect_lt(abs(stats::cor(apart[, 1], apart[, 2])), 0.1)
  }
})

test_that("lagged paths have the covariance their coefficients imply", {
  n <- 1e5
  flat <- function(value, columns = 4) matrix(value, n, columns)
  none <- matrix(0, n, 0)
  simulate <- function(ar = none, ma = none, nu = NULL) {
    withr::with_seed(2, simulate_lagged_path(flat(10), flat(2), nu, ar, ma))
  }
  # Each outcome is a weighted sum of the noise so far; `weights` holds how much
  # of the noise 0, 1, 2 and 3 steps back is left.
  covariance <- function(weights) {
    spread <- stats::toeplitz(weights) * lower.tri(diag(4), diag = TRUE)
    4 * spread %*% t(spread)
  }
  # ARMA(1, 1) in brms: the autoregressive part acts on residuals that already
  # leave out the moving-average part.
  phi <- 0.5
  theta <- 0.3
  cases <- list(
    ar1 = list(simulate(ar = flat(0.8, 1)), 0.8^(0:3)),
    ar2 = list(
      simulate(ar = cbind(flat(0.5, 1), flat(0.3, 1))),
      c(1, 0.5, 0.55, 0.425)
    ),
    ma1 = list(simulate(ma = flat(0.6, 1)), c(1, 0.6, 0, 0)),
    arma = list(
      simulate(ar = flat(phi, 1), ma = flat(theta, 1)),
      c(1, phi + theta, phi * (phi + theta), phi^2 * (phi + theta))
    )
  )
  for (name in names(cases)) {
    path <- cases[[name]][[1]]
    expect_equal(colMeans(path), rep(10, 4), tolerance = 0.005, info = name)
    expect_equal(
      stats::cov(path),
      covariance(cases[[name]][[2]]),
      tolerance = 0.03,
      info = name
    )
  }
  heavy <- simulate(ar = flat(0.5, 1), nu = flat(5))
  expect_equal(
    stats::quantile((heavy[, 1] - 10) / 2, c(0.05, 0.95), names = FALSE),
    stats::qt(c(0.05, 0.95), 5),
    tolerance = 0.03
  )
})

test_that("a path with one covariance for all rows comes straight from brms", {
  skip_if_not_installed("brms")
  n <- 1000
  w <- series_world(
    series_fit("cosy(day, site)", n, cbind(cosy = rep(0.7, n))),
    "sequential_path",
    data.frame(day = 1:4, x = 1, site = "a"),
    c(day = "day", x = "mm", site = "site"),
    n
  )
  correlation <- stats::cor(world_matrix(w, "future"))
  expect_equal(mean(correlation[lower.tri(correlation)]), 0.7, tolerance = 0.05)
  expect_false(any(grepl("lags count rows", w$structure)))
})

test_that("a marginal scope does not ask for the series or its times", {
  skip_if_not_installed("brms")
  fit <- series_fit("ar(day, site)", 60, cbind(`ar[1]` = rep(0.8, 60)))
  look <- function(scope) {
    inspect_defaults(
      fit,
      data.frame(x = 1:3),
      "x",
      c(x = "mm"),
      threshold = 1,
      autocor_scope = scope
    )
  }
  expect_equal(unique(unlist(look("marginal_no_autocor")$expected)), 10)
  expect_error(look("sequential_path"), class = "suppose_autocor_scope")
})

test_that("a path that brms cannot describe is refused with the way out", {
  skip_if_not_installed("brms")
  d <- expand.grid(day = 1:5, site = c("a", "b"))
  d$y <- rep(1:5, 2)
  look <- function(formula, scenarios, family = stats::gaussian()) {
    inspect_defaults(
      make_mock_brmsfit(formula, d, family),
      scenarios,
      names(scenarios)[1],
      c(day = "day", site = "site")[names(scenarios)],
      threshold = 1,
      autocor_scope = "sequential_path"
    )
  }
  days <- data.frame(day = 1:3, site = "a")
  expect_error(
    look(y ~ 1 + ar(day, site), days, stats::poisson()),
    "cov = TRUE",
    class = "suppose_unsupported"
  )
  expect_error(
    look(y | trunc(lb = 0) ~ 1 + ar(day, site), days),
    "marginal_no_autocor",
    class = "suppose_unsupported"
  )
  expect_error(
    look(
      y ~ 1 + ar(day, site),
      data.frame(day = 1:2, site = c("a", "b"))
    ),
    "one series",
    class = "suppose_autocor_scope"
  )
})

test_that("a truncated Gaussian is not said to permit negative outcomes", {
  skip_if_not_installed("brms")
  fit <- brms_fit_with_draws(
    y | trunc(lb = 0) ~ x,
    data.frame(x = 1:8, y = 1:8),
    cbind(b_Intercept = 0, b_x = rep(0.2, 60), sigma = 1, Intercept = 0)
  )
  w <- inspect_defaults(
    fit,
    data.frame(x = 1:3),
    "x",
    c(x = "mm"),
    threshold = 1
  )
  expect_match(w$structure, "does not permit negative outcomes", all = FALSE)
  expect_gte(min(unlist(w$future)), 0)
  # The mean of a normal cut off at zero sits above the uncut mean.
  mu <- 0.2 * 1:3
  expect_equal(
    w$expected[[1]],
    mu + stats::dnorm(mu) / stats::pnorm(mu),
    tolerance = 1e-6
  )
})
