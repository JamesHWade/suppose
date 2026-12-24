# Fixtures for compare_submodels(). Nothing here compiles or runs Stan.

# Draws from the usual large-sample posterior of a (generalized) linear model,
# under the names brms gives them.
posterior_like <- function(fit, extra = list(), n = 100L) {
  b <- stats::coef(fit)
  noise <- withr::with_seed(1, matrix(stats::rnorm(n * length(b)), n))
  draws <- sweep(noise %*% chol(stats::vcov(fit)), 2, b, `+`)
  colnames(draws) <- paste0("b_", c("Intercept", names(b)[-1]))
  as.data.frame(c(as.data.frame(draws), extra, list(Intercept = 0)))
}

yield_data <- function(n = 40L) {
  withr::with_seed(4, {
    d <- data.frame(
      heat = stats::rnorm(n),
      flow = stats::rnorm(n),
      site = factor(rep(c("a", "b", "c", "d"), length.out = n)),
      day = rep(seq_len(n / 2), each = 2)
    )
    d$probe <- d$heat + stats::rnorm(n, sd = 0.1)
    d$yield <- 1 + 2 * d$heat + 0.6 * d$flow + stats::rnorm(n)
    d
  })
}

yield_fit <- function(
  formula = yield ~ heat + flow + probe,
  data = yield_data(),
  shift = 0,
  ...
) {
  draws <- posterior_like(stats::lm(formula, data), list(sigma = 1))
  draws$b_Intercept <- draws$b_Intercept + shift
  brms_fit_with_draws(formula, data, draws, ...)
}

# A model with group-level effects of site.
site_fit <- function(
  formula = yield ~ heat + flow + (1 | site),
  data = yield_data()
) {
  draws <- posterior_like(
    stats::lm(yield ~ heat + flow, data),
    list(sd_site__Intercept = 0.3, sigma = 1)
  )
  effects <- matrix(0.1, nrow(draws), nlevels(data$site))
  colnames(effects) <- sprintf("r_site[%s,Intercept]", levels(data$site))
  brms_fit_with_draws(
    formula,
    data,
    cbind(draws, effects)
  )
}

yield_world <- function(fit, ..., scenarios = NULL) {
  predictors <- setdiff(names(fit$data), c("yield", "site"))
  if (is.null(scenarios)) {
    scenarios <- as.data.frame(c(
      list(heat = c(-1, 0, 1)),
      stats::setNames(
        rep(list(0), length(predictors) - 1L),
        setdiff(predictors, "heat")
      )
    ))
  }
  inspect_defaults(
    fit,
    scenarios,
    "heat",
    stats::setNames(rep("units", length(scenarios)), names(scenarios)),
    threshold = 1,
    ...
  )
}

# Every family, with draws that differ in each parameter.
family_cases <- function() {
  b <- list(b_Intercept = 0.2, b_heat = (1:100) / 500, Intercept = 0)
  steps <- list(
    `b_Intercept[1]` = -1,
    `b_Intercept[2]` = 1,
    b_heat = (1:100) / 200,
    disc = 1
  )
  shape <- list(shape = 2:101)
  sigma <- list(sigma = 1 + (1:100) / 100)
  latent <- "latent_response_scale"
  list(
    gaussian = list("yield", stats::gaussian(), c(b, sigma), "traditional"),
    lognormal = list("size", brms::lognormal(), c(b, sigma), latent),
    student = list("yield", brms::student(), c(b, sigma, nu = 5), latent),
    gamma = list("size", stats::Gamma("log"), c(b, shape), latent),
    beta = list("share", brms::Beta(), c(b, list(phi = 2:101)), latent),
    poisson = list("count", stats::poisson(), b, "traditional"),
    negbinomial = list("count", brms::negbinomial(), c(b, shape), latent),
    bernoulli = list("sold", brms::bernoulli(), b, "traditional"),
    binomial = list("count", stats::binomial(), b, "traditional"),
    cumulative = list("grade", brms::cumulative(), steps, latent),
    categorical = list(
      "kind",
      brms::categorical(),
      list(
        b_mulow_Intercept = 0.3,
        b_mumid_Intercept = -0.2,
        b_mulow_heat = 0.5,
        b_mumid_heat = (1:100) / 100,
        Intercept_mulow = 0,
        Intercept_mumid = 0
      ),
      "augmented_data"
    )
  )
}

family_data <- function() {
  d <- yield_data()
  d$count <- rep(c(0, 1, 3, 7), 10)
  d$share <- stats::plogis(d$yield / 3)
  d$size <- exp(d$yield / 3)
  d$sold <- rep(0:1, 20)
  d$trials <- 8
  d$kind <- factor(rep(c("low", "mid", "high", "mid"), 10))
  d$grade <- factor(d$kind, c("low", "mid", "high"), ordered = TRUE)
  d
}

family_fit <- function(case, data = family_data(), left = case[[1]]) {
  if (identical(case[[2]]$family, "binomial")) {
    left <- paste(left, "| trials(trials)")
  }
  # Shuffled, so that the draws look like a chain and not like a trend.
  mixed <- withr::with_seed(2, sample.int(100))
  brms_fit_with_draws(
    stats::as.formula(paste(left, "~ heat")),
    data,
    as.data.frame(case[[3]], optional = TRUE)[mixed, ],
    family = case[[2]]
  )
}

# A model world for a fit of any family with `heat` among its predictors.
family_world <- function(fit) {
  shown <- intersect(c("heat", "flow", "trials", "tries"), names(fit$data))
  scenarios <- fit$data[c(1, 1), shown, drop = FALSE]
  scenarios$heat <- c(-1, 1)
  settings <- switch(
    fit$family$family,
    cumulative = list(threshold_category = "mid"),
    categorical = list(target_category = "mid"),
    list(threshold = 0.5)
  )
  do.call(
    inspect_defaults,
    c(
      list(
        fit,
        scenarios,
        "heat",
        stats::setNames(rep("units", length(scenarios)), names(scenarios))
      ),
      settings
    )
  )
}

# Stands in for projpred: answers with these scores, and notes what it was asked.
mock_projpred <- function(
  terms = c("heat", "flow", "probe"),
  elpd_diff = c(-30, -4, 0.5, 0),
  se = c(6, 2, 1, 0),
  suggested = 2,
  shares = diag(length(terms)),
  complete = TRUE,
  high_k = 0L,
  predict = NULL,
  diagnostics = list(max_rhat = 1.002, min_bulk_ess = 850, divergences = 0L),
  fold_diagnostics = diagnostics,
  during_search = function() NULL,
  env = rlang::caller_env()
) {
  asked <- new.env(parent = emptyenv())
  colnames(shares) <- terms
  scores <- list(
    perf_sub = data.frame(
      size = seq_along(elpd_diff) - 1,
      ranking_fulldata = c("(Intercept)", terms),
      elpd = -60 + elpd_diff,
      elpd.se = 5,
      elpd.diff = elpd_diff,
      elpd.diff.se = se
    ),
    perf_ref = c(elpd = -60, elpd.se = 5),
    full_ref_size = if (complete) length(terms),
    pareto_k_high = list(ref = c(n_high = high_k, n = 40, threshold = 0.5))
  )
  answers <- list(
    get_refmodel = function(object, ...) {
      asked$refmodel <- list(built_by = "projpred", ...)
      "reference"
    },
    init_refmodel = function(object, ...) {
      asked$refmodel <- list(built_by = "suppose", ...)
      "reference"
    },
    run_cvfun = function(object, folds, seed) {
      asked$folds <- folds
      rep(list("refit"), max(folds))
    },
    cv_varsel = function(object, ...) {
      asked$search <- list(...)
      during_search()
      structure(
        list(
          loo_ref = list(diagnostics = list(pareto_k = c(0.1, 0.4))),
          nprjdraws_search = 20L,
          nprjdraws_eval = 100L,
          projpred_version = package_version("3.1.0")
        ),
        class = "vsel"
      )
    },
    ranking = function(object) NULL,
    cv_proportions = function(object) shares,
    suggest_size = function(object, warnings) suggested,
    project = function(object, ...) {
      asked$projection <- list(...)
      # Every other posterior draw, up to the number asked for.
      list(cl_ref = c(rbind(seq_len(asked$projection$ndraws), NA)))
    },
    proj_epred = function(object, newdata, .seed) {
      asked$newdata <- newdata
      asked$expected_seed <- .seed
      predict$expected
    },
    proj_predict = function(object, newdata, .seed) {
      asked$future_seed <- .seed
      predict$future
    },
    cl_agg = function(draws, cl, wdraws) draws
  )
  testthat::local_mocked_bindings(
    projpred_fun = function(name) answers[[name]],
    require_projpred = function() NULL,
    brms_extract_diagnostics = function(model) {
      if (identical(model, "refit")) fold_diagnostics else diagnostics
    },
    .env = env
  )
  testthat::local_mocked_s3_method(
    "summary",
    "vsel",
    function(object, ...) scores,
    frame = env
  )
  asked
}

# A comparison made with a stand-in for projpred, which is gone on return.
quick_comparison <- function(fit, world, terms = "heat", ...) {
  smaller <- length(terms) - 1
  mock_projpred(
    terms,
    c(-5, rep(-0.5, smaller), 0),
    c(1, rep(1, smaller), 0),
    suggested = 1
  )
  compare_submodels(fit, world, "loo", ...)
}

# Predictions that rise with the draw, so that their order can be followed.
some_predictions <- function(draws = 60, scenarios = 3) {
  expected <- matrix(seq_len(draws * scenarios) / 100, draws)
  list(expected = expected, future = expected + 1)
}
