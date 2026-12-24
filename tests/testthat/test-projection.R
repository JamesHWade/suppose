test_that("a comparison keeps projpred's validated answer, linked to its model", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  asked <- mock_projpred()
  p <- compare_submodels(fit, world, "loo", max_terms = 3)

  expect_true(asked$search$validate_search)
  expect_identical(asked$search$cv_method, "LOO")
  expect_equal(asked$search$loo_perturb_alpha, 10)
  expect_equal(asked$search$nterms_max, 3)

  expect_s3_class(p, "suppose_projection")
  expect_identical(p$reference$model_id, world$id)
  hashes <- c("model_hash", "data_hash")
  expect_identical(p$reference[hashes], world$provenance[hashes])
  expect_equal(p$path$size, 0:3)
  expect_equal(p$path$elpd_diff, c(-30, -4, 0.5, 0))
  expect_equal(p$path$elpd_diff_se, c(6, 2, 1, 0))
  expect_equal(p$path$elpd, c(-90, -64, -59.5, -60))
  expect_equal(p$suggested_size, 2)
  expect_equal(p$reference_size, 3)
  expect_true(p$validation$search_validated)
  expect_identical(p$projection_mode, "traditional")
  expect_identical(p$evaluation_scale, "response")
  expect_length(p$concerns, 0)

  # Numbers and text only: nothing live can hide in a field.
  leaves <- rapply(unclass(p), typeof, how = "unlist")
  expect_in(leaves, c("character", "double", "integer", "logical"))
})

test_that("a comparison reads as text", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  mock_projpred(
    shares = rbind(c(0.7, 0, 0.3), c(0.2, 0.8, 0), c(0.1, 0.2, 0.7)),
    high_k = 2L,
    diagnostics = list(max_rhat = 1.03, min_bulk_ess = NULL, divergences = 1L)
  )
  p <- compare_submodels(
    fit,
    yield_world(fit),
    "loo",
    predictor_costs = c(heat = 120, flow = 5, probe = 8),
    cost_units = "USD"
  )
  expect_snapshot(print(p))
})

test_that("the way to validate has to be chosen, and has to be complete", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred()
  expect_snapshot(error = TRUE, {
    compare_submodels(fit, world)
    compare_submodels(fit, world, "varsel")
    compare_submodels(fit, world, "loo", folds = rep(1:2, 20), group = "heat")
    compare_submodels(fit, world, "loo", loo_perturb_alpha = 0)
    compare_submodels(fit, world, "kfold")
    compare_submodels(fit, world, "kfold", time = 1:40, folds = 1:40)
    compare_submodels(fit, world, "kfold", time = 1:40, loo_perturb_alpha = 5)
    compare_submodels(fit, world, "kfold", group = "site")
    compare_submodels(fit, world, "kfold", time = rep("may", 40))
    compare_submodels(fit, world, "kfold", folds = rep(1, 40))
  })
})

test_that("folds keep groups and times whole", {
  groups <- rep(c("a", "b", "c", "d", "e"), c(10, 9, 3, 2, 6))
  folds <- group_folds(groups, 3, seed = 1)
  expect_setequal(folds, 1:3)
  expect_true(all(rowSums(table(groups, folds) > 0) == 1))
  expect_equal(sort(tabulate(folds)), c(9, 10, 11))
  expect_identical(folds, group_folds(groups, 3, seed = 1))
  # With fewer groups than folds, each group is a fold.
  expect_equal(max(group_folds(groups, 20, seed = 1)), 5)

  day <- c(5, 1, 1, 2, 3, 3, 4, 5, 9, 10)
  blocks <- time_folds(day, 3, NULL)
  expect_false(is.unsorted(blocks[order(day)]))
  expect_true(all(rowSums(table(day, blocks) > 0) == 1))
  expect_setequal(blocks, 1:3)
  # One crowded day fills several blocks' worth of rows.
  expect_setequal(time_folds(c(1, rep(2, 20), 3), 4, NULL), 1:2)

  skip_if_not_installed("brms")
  fit <- yield_fit()
  asked <- mock_projpred()
  # Any labels will do, and a column of the data can be named.
  p <- compare_submodels(
    fit,
    yield_world(fit),
    "kfold",
    folds = rep(c("first", "second"), c(30, 10))
  )
  expect_equal(asked$folds, rep(1:2, c(30, 10)))
  expect_identical(asked$search$cv_method, "kfold")
  expect_null(asked$search$loo_perturb_alpha)
  expect_equal(p$validation$fold_rows, c(30, 10))
  expect_null(p$diagnostics$pareto_k)

  p <- compare_submodels(fit, yield_world(fit), "kfold", time = "flow", k = 4)
  expect_false(is.unsorted(asked$folds[order(fit$data$flow)]))
  expect_identical(p$validation$fold_basis, "time")
  expect_match(p$limitations, "not a test of a forecast", all = FALSE)
})

test_that("a category seen in one fold only is caught before any refit", {
  skip_if_not_installed("brms")
  fit <- yield_fit(yield ~ heat + site)
  world <- yield_world(
    fit,
    scenarios = data.frame(heat = c(-1, 1), site = "a")
  )
  asked <- mock_projpred(terms = c("heat", "site"), c(-9, 0, 0), c(1, 1, 0), 1)
  expect_snapshot(
    error = TRUE,
    compare_submodels(fit, world, "kfold", group = "site")
  )
  expect_null(asked$folds)
  expect_no_error(
    compare_submodels(fit, world, "kfold", folds = rep(1:2, each = 20))
  )
})

test_that("splitting a known group needs a reason", {
  skip_if_not_installed("brms")
  fit <- site_fit()
  world <- yield_world(fit, group_scope = "population_mean")
  asked <- mock_projpred(c("heat", "flow", "(1 | site)"))
  expect_snapshot(error = TRUE, {
    compare_submodels(fit, world, "loo")
    compare_submodels(fit, world, "kfold", folds = rep(1:2, each = 20))
  })
  expect_null(asked$search)

  p <- compare_submodels(
    fit,
    world,
    "loo",
    known_groups_reason = "We will keep running these four sites."
  )
  expect_identical(p$validation$known_groups, list("site"))
  expect_match(p$validation$known_groups_reason, "four sites")
  expect_match(p$limitations, "do not describe a new one", all = FALSE)

  # Leaving out whole sites splits none, so there is nothing to explain.
  p <- compare_submodels(fit, world, "kfold", group = "site")
  expect_null(p$validation$known_groups)
  expect_true(all(rowSums(table(fit$data$site, asked$folds) > 0) == 1))
  expect_snapshot(
    error = TRUE,
    compare_submodels(
      fit,
      world,
      "kfold",
      group = "site",
      known_groups_reason = "Same sites."
    )
  )
})

test_that("each predictor is paid for once, and an offset always", {
  costs <- c(heat = 10, flow = 3, site = 1, hours = 100)
  terms <- c("(Intercept)", "heat", "heat:flow", "s(heat, k = 5)", "(1 | site)")
  expect_equal(cumulative_costs(terms, costs), c(0, 10, 13, 13, 14))
  expect_equal(
    cumulative_costs(terms, costs, always = "hours"),
    c(100, 110, 113, 113, 114)
  )

  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred()
  p <- compare_submodels(
    fit,
    world,
    "loo",
    predictor_costs = c(probe = 8, heat = 120, flow = 0),
    cost_units = "USD"
  )
  expect_equal(p$path$cumulative_cost, c(0, 120, 120, 128))
  expect_equal(unlist(p$costs$predictors), c(heat = 120, flow = 0, probe = 8))
  expect_snapshot(error = TRUE, {
    compare_submodels(fit, world, "loo", predictor_costs = c(heat = 1))
    compare_submodels(fit, world, "loo", cost_units = "USD")
    compare_submodels(
      fit,
      world,
      "loo",
      predictor_costs = c(heat = 1, humidity = 2),
      cost_units = "USD"
    )
    compare_submodels(
      fit,
      world,
      "loo",
      predictor_costs = c(heat = 1, flow = -2, probe = 0),
      cost_units = "USD"
    )
  })
})

test_that("predictors that can stand in for each other are listed", {
  d <- data.frame(
    a = 1:12,
    b = -(1:12) + rep(c(0, 0.5), 6),
    c = rep(c(1, 5, 2, 4), 3),
    fixed = 1
  )
  d$kind <- factor(rep(c("low", "middle", "high"), each = 4))
  pairs <- correlated_predictors(d, 0.7)
  expect_identical(
    lapply(pairs, function(p) c(p$first, p$second)),
    list(c("a", "b"), c("b", "kind"), c("a", "kind"))
  )
  expect_equal(pairs[[1]]$value, stats::cor(d$a, d$b))
  expect_lt(pairs[[1]]$value, 0)
  # For a category, the share of variation its groups explain.
  expect_equal(pairs[[2]]$kind, "multiple correlation")
  expect_equal(
    pairs[[2]]$value,
    sqrt(summary(stats::lm(b ~ kind, d))$r.squared)
  )
  expect_length(correlated_predictors(d["a"], 0.7), 0)
  expect_length(correlated_predictors(d, 1), 0)

  skip_if_not_installed("brms")
  fit <- yield_fit()
  mock_projpred()
  p <- compare_submodels(fit, yield_world(fit), "loo")
  expect_length(p$correlated$pairs, 1)
  expect_identical(
    p$correlated$pairs[[1]][1:2],
    list(
      first = "heat",
      second = "probe"
    )
  )
  expect_match(p$correlated$note, "does not show that it is the cause")
})

test_that("only the fit a snapshot describes can be compared under it", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  asked <- mock_projpred()
  expect_snapshot(error = TRUE, {
    compare_submodels(yield_fit(shift = 1), world, "loo")
    compare_submodels(fit, unclass(world)["id"], "loo")
  })
  edited <- yield_data()
  edited$flow[1] <- 0
  expect_error(
    compare_submodels(yield_fit(data = edited), world, "loo"),
    class = "suppose_model_mismatch"
  )
  reseal <- function(w, field, value) {
    w$provenance[[field]] <- value
    w$id <- NULL
    seal(unclass(w), "suppose_model_world")
  }
  expect_error(
    compare_submodels(fit, reseal(world, "data_hash", "other"), "loo"),
    class = "suppose_data_mismatch"
  )
  expect_null(asked$search)
  # Older snapshots identify the R object. It is still the same fit.
  older <- reseal(world, "model_hash", digest::digest(fit))
  expect_no_error(compare_submodels(fit, older, "loo"))
})

# Every family, with draws that differ in each parameter.
family_cases <- function() {
  b <- list(b_Intercept = 0.2, b_heat = (1:100) / 500, Intercept = 0)
  steps <- list(
    `b_Intercept[1]` = -1,
    `b_Intercept[2]` = 1,
    b_heat = (1:100) / 200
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

test_that("every family says how it was projected, and is scored on the outcome", {
  skip_if_not_installed("brms")
  cases <- family_cases()
  expect_setequal(names(cases), names(projection_families()))
  expect_setequal(names(cases), names(brms_supported_families()))
  limits <- list()
  for (name in names(cases)) {
    fit <- family_fit(cases[[name]])
    asked <- mock_projpred("heat", c(-5, 0), c(1, 0), 1, matrix(1))
    p <- compare_submodels(fit, family_world(fit), "loo")
    mode <- cases[[name]][[4]]
    expect_identical(p$projection_mode, mode, label = name)
    expect_identical(p$evaluation_scale, "response")
    # Suppose supplies a likelihood exactly where projpred has none.
    supplied <- mode == "latent_response_scale" && name != "cumulative"
    expect_identical(
      asked$refmodel$built_by,
      if (supplied) "suppose" else "projpred",
      label = name
    )
    expect_identical(
      isTRUE(asked$refmodel$latent),
      mode == "latent_response_scale",
      label = name
    )
    limits[[name]] <- p$limitations[-(1:2)]
  }
  expect_snapshot(limits)
})

test_that("the likelihood given to projpred is the one brms uses", {
  skip_if_not_installed("brms")
  d <- family_data()
  sides <- c("none", "right", "left", "interval")
  d$side <- rep(sides, each = 2, length.out = 40)
  for (name in names(Filter(\(f) !is.null(f$latent), projection_families()))) {
    case <- family_cases()[[name]]
    y <- d[[case[[1]]]]
    d$upto <- if (name == "beta") (1 + y) / 2 else y + 2
    fits <- list(
      plain = family_fit(case, d),
      censored = family_fit(case, d, paste(case[[1]], "| cens(side, upto)"))
    )
    for (kind in names(fits)) {
      if (kind == "plain" && case[[4]] == "traditional") {
        next
      }
      fit <- fits[[kind]]
      asked <- mock_projpred("heat", c(-5, 0), c(1, 0), 1, matrix(1))
      p <- compare_submodels(fit, family_world(fit), "loo")
      expect_identical(p$projection_mode, "latent_response_scale")
      expect_equal(
        any(grepl("^A censored observation", p$limitations)),
        kind == "censored"
      )
      ref <- asked$refmodel
      expect_identical(all.vars(ref$formula), c(case[[1]], "heat"))
      linear <- brms::posterior_linpred(fit)
      ours <- ref$latent_ll_oscale(
        ref$family$linkinv(linear),
        dis = ref$dis,
        y_oscale = fit$data[[case[[1]]]],
        cens = if (kind == "censored") {
          model.matrix(attr(ref$latent_ll_oscale, "cens_var"), ref$data)[, -1]
        },
        # Averaged over no clusters.
        cl_ref = 1:100
      )
      label <- paste(name, kind)
      expect_true(all(is.finite(ours)), label = label)
      expect_equal(ours, brms::log_lik(fit), ignore_attr = TRUE, label = label)
      expect_equal(ref$ref_predfun(fit), t(linear), ignore_attr = TRUE)
    }
  }
})

test_that("the chance of an interval survives rounding in either tail", {
  normal <- function(q, ...) stats::pnorm(q, ...)
  middle <- log(diff(stats::pnorm(c(-0.5, 1))))
  expect_equal(log_interval(normal, -0.5, 1), middle)
  # 30 standard deviations out, both ends are 0 or 1 as plain numbers.
  far <- log_interval(normal, -31, -30)
  expect_equal(far, stats::pnorm(-30, log.p = TRUE), tolerance = 1e-10)
  expect_equal(log_interval(normal, 30, 31), far)
})

test_that("an outcome category must be known to every fold", {
  skip_if_not_installed("brms")
  d <- family_data()
  d$grade[d$grade == "high"][-1] <- "low"
  fit <- family_fit(family_cases()$cumulative, d)
  asked <- mock_projpred("heat", c(-5, 0), c(1, 0), 1, matrix(1))
  expect_snapshot(
    error = TRUE,
    compare_submodels(fit, family_world(fit), "kfold", folds = rep(1:2, 20))
  )
  expect_null(asked$folds)
})

test_that("models projpred cannot reduce are refused by name", {
  skip_if_not_installed("brms")
  d <- yield_data()
  d$sold <- rep(0:1, 20)
  world <- yield_world(yield_fit())
  asked <- mock_projpred()
  d$tries <- 8
  d$kind <- factor(d$site)
  d$shut <- rep(c("none", "right"), 20)
  models <- list(
    make_mock_brmsfit(
      sold | trials(tries) + cens(shut) ~ heat,
      d,
      stats::binomial()
    ),
    make_mock_brmsfit(yield | trunc(lb = -9) ~ heat, d),
    make_mock_brmsfit(
      kind ~ heat + offset(flow),
      d,
      brms::categorical()
    ),
    make_mock_brmsfit(yield ~ heat, d, stats::gaussian("log")),
    make_mock_brmsfit(yield ~ heat + ar(day, site), d),
    make_mock_brmsfit(
      brms::bf(yield ~ a * heat, a ~ 1, nl = TRUE),
      d
    ),
    make_mock_brmsfit(brms::bf(yield ~ heat, sigma ~ flow), d),
    make_mock_brmsfit(yield ~ heat, d, algorithm = "meanfield"),
    make_mock_brmsfit(yield ~ heat, d, stanvars = list("real a;")),
    make_mock_brmsfit(yield ~ heat, d, data2 = list(M = diag(4)))
  )
  expect_snapshot(
    for (model in models) {
      tryCatch(
        compare_submodels(model, world, "loo"),
        suppose_unsupported = function(e) cat(conditionMessage(e), "\n\n")
      )
    }
  )
  expect_error(
    compare_submodels(make_mock_brmsfit(yield ~ 1, d), world, "loo"),
    class = "suppose_error"
  )
  expect_null(asked$search)
})

test_that("a size that is not good enough is not called a suggestion", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  # projpred names the largest size it searched when none passes its rule.
  mock_projpred("heat", c(-30, -20), c(6, 4), 1, matrix(1), complete = FALSE)
  p <- compare_submodels(fit, yield_world(fit), "loo", max_terms = 1)
  expect_null(p$suggested_size)
  expect_null(p$reference_size)
  expect_match(p$concerns, "none is suggested")
})

test_that("doubts about the reference model and the refits stay attached", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred(
    fold_diagnostics = list(
      max_rhat = 2.7,
      min_bulk_ess = 3,
      divergences = NULL
    )
  )
  p <- compare_submodels(fit, world, "kfold", time = 1:40, k = 2)
  expect_equal(
    p$concerns,
    c(
      "R-hat reaches 2.700 for the models refitted for the folds, so its chains may not agree.",
      "Effective sample size falls to 3 for the models refitted for the folds.",
      "Divergent transitions could not be read for the models refitted for the folds."
    )
  )
  # Unknown for one refit is unknown for them together.
  worst <- worst_diagnostics(list(
    list(max_rhat = 1, min_bulk_ess = 50, divergences = 2L),
    list(max_rhat = 1.2, min_bulk_ess = 90, divergences = NULL)
  ))
  expect_equal(worst$max_rhat, 1.2)
  expect_equal(worst$min_bulk_ess, 50)
  expect_null(worst$divergences)

  mock_projpred(high_k = 3L)
  p <- compare_submodels(fit, world, "loo")
  expect_match(p$concerns, "unreliable for 3 of 40 observations")
  expect_equal(p$diagnostics$pareto_k$max, 0.4)
})

test_that("projpred's warnings are kept, and its failures retain nothing", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred(during_search = function() warning("Some k-values are high."))
  expect_no_warning(p <- compare_submodels(fit, world, "loo"))
  expect_identical(p$warnings, "Some k-values are high.")

  mock_projpred(during_search = function() stop("singular fit"))
  # An error is not a result: it must not print, or pass a check, as one.
  failed <- tryCatch(compare_submodels(fit, world, "loo"), error = identity)
  expect_s3_class(failed, "suppose_projection_failed")
  expect_false(inherits(failed, "suppose_projection"))
  expect_snapshot(error = TRUE, compare_submodels(fit, world, "loo"))
  mock_projpred(elpd_diff = c(-30, NA, 0.5, 0))
  expect_error(
    compare_submodels(fit, world, "loo"),
    "did not score every submodel",
    class = "suppose_projection_failed"
  )
})

test_that("a comparison leaves the random numbers as they were", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred(during_search = function() stats::runif(3))
  withr::local_seed(9)
  before <- .Random.seed
  compare_submodels(fit, world, "kfold", group = 1:40)
  expect_identical(.Random.seed, before)
})

test_that("a record keeps a comparison with its model, and nothing else changes", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred(during_search = function() warning("One."))
  p <- compare_submodels(fit, world, "loo")
  x <- elicitation_record(claim(
    "Heat raises yield.",
    author = "Engineer",
    target = "Yield",
    scope = "Pilot runs"
  ))
  expect_snapshot(error = TRUE, record_projection(x, p))
  x <- record_model_world(x, world)
  y <- record_projection(x, p)
  expect_equal(y$schema_version, 18)
  kept <- setdiff(names(x), "schema_version")
  expect_identical(unclass(y)[kept], unclass(x)[kept])
  expect_identical(record_projection(y, p), y)

  path <- withr::local_tempfile(fileext = ".json")
  write_record(y, path)
  z <- read_record(path)
  expect_equal(z$projections[[1]], p)
  expect_no_error(record_projection(z, p))
  expect_match(
    paste(capture_messages(print(z)), collapse = ""),
    "Comparisons of submodels"
  )

  edited <- sub(
    '"suggested_size": [2]',
    '"suggested_size": [3]',
    fixed = TRUE,
    {
      readLines(path)
    }
  )
  expect_false(identical(edited, readLines(path)))
  writeLines(edited, path)
  expect_error(read_record(path), class = "suppose_integrity")
  y$schema_version <- 17L
  expect_error(validate_record(y), class = "suppose_record")
})

test_that("a comparison that contradicts itself is refused", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  mock_projpred()
  p <- compare_submodels(
    fit,
    yield_world(fit),
    "loo",
    predictor_costs = c(heat = 1, flow = 1, probe = 1),
    cost_units = "USD"
  )
  change <- function(at, value) {
    q <- unclass(p)
    q$id <- NULL
    q[[at]] <- value
    seal(q, "suppose_projection")
  }
  broken <- list(
    change("evaluation_scale", "latent"),
    change("projection_mode", "varsel"),
    change(c("validation", "search_validated"), FALSE),
    change(c("validation", "scheme"), "none"),
    change(c("path", "elpd_diff"), c(0, 1)),
    change(c("path", "size"), c(0, 1, 3, 2)),
    change(c("path", "cumulative_cost"), c(0, 3, 2, 4)),
    # Size 1 is two standard errors below the reference model.
    change("suggested_size", 1),
    change("suggested_size", 7),
    change("ranking", list(terms = "heat", shares = list(2)))
  )
  for (q in broken) {
    expect_error(validate_projection(q), class = "suppose_record")
  }
  expect_no_error(validate_projection(change("suggested_size", 3)))
})
