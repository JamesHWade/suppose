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

test_that("a submodel is a snapshot that stands beside its reference", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  comparison <- quick_comparison(fit, world, c("heat", "flow", "probe"))
  answer <- some_predictions(length(world$expected))
  asked <- mock_projpred(predict = answer)
  reduced <- project_submodel(fit, world, comparison, size = 2)

  expect_identical(asked$projection$predictor_terms, c("heat", "flow"))
  expect_equal(asked$projection$ndraws, length(world$expected))
  # A new group must have one effect, not one for each kind of outcome.
  expect_identical(asked$expected_seed, asked$future_seed)
  expect_equal(asked$newdata, world_scenarios(world))

  expect_s3_class(reduced, "suppose_model_world")
  expect_identical(reduced$provenance$engine, "projpred")
  expect_identical(reduced$reference_model_id, world$id)
  expect_identical(reduced$projection_id, comparison$id)
  expect_identical(reduced$selected_terms, c("heat", "flow"))
  expect_equal(do.call(rbind, reduced$expected), answer$expected)
  expect_equal(do.call(rbind, reduced$future), answer$future)
  expect_equal(reduced$provenance$draw_ids, seq(1, by = 2, length.out = 60))
  expect_snapshot({
    writeLines(c(reduced$title, reduced$formula, reduced$priors))
    writeLines(reduced$structure)
    writeLines(reduced$limitations)
    writeLines(reduced$provenance$diagnostics)
  })

  expect_true(world_comparable(world, reduced))
  plotted <- plot_model_world(world, comparison = reduced)
  expect_match(plotted$labels$caption, "dashed line")
  # It is not the fit it came from.
  expect_false(reduced$provenance$model_hash == world$provenance$model_hash)
  expect_error(
    compare_submodels(fit, reduced, "loo"),
    "describes a submodel",
    class = "suppose_model_mismatch"
  )
})

test_that("a submodel can be reviewed, saved and read again", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  comparison <- quick_comparison(fit, world, c("heat", "flow", "probe"))
  mock_projpred(predict = some_predictions())
  # With no terms at all, there is an empty list to bring back from JSON.
  nothing <- project_submodel(fit, world, comparison, size = 0)
  one <- project_submodel(
    fit,
    world,
    comparison,
    terms = "flow",
    title = "Flow"
  )
  expect_identical(one$title, "Flow")
  expect_true(
    "The comparison did not score this combination of terms." %in%
      one$limitations
  )
  about <- claim(
    "Heat raises yield.",
    author = "Engineer",
    target = "Yield",
    scope = "Pilot runs"
  )
  x <- record_model_world(elicitation_record(about), world)
  expect_lt(x$schema_version, 18)
  x <- record_model_implication(
    x,
    world,
    about,
    "qualify",
    reason = "Heat matters.",
    challenge = "Vary heat alone.",
    author = "Engineer",
    reviewed = TRUE,
    comparison = nothing
  )
  x <- record_model_world(record_projection(x, comparison), one)
  expect_equal(x$schema_version, 18)
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  back <- read_record(path)
  expect_identical(
    lapply(back$model_worlds, `[[`, "id"),
    list(world$id, nothing$id, one$id)
  )
  expect_identical(back$model_worlds[[2]]$selected_terms, character())
  expect_identical(back$model_worlds[[3]]$selected_terms, "flow")

  old <- x
  old$schema_version <- 17L
  old$projections <- NULL
  expect_error(validate_record(old), "schema_version >= 18")
  reseal <- function(change) {
    seal(utils::modifyList(unclass(one), change), "suppose_model_world")
  }
  for (change in list(
    list(provenance = list(engine = "brms")),
    list(reference_model_id = NULL),
    list(projection_id = ""),
    list(selected_terms = c("flow", "flow")),
    list(selected_terms = NULL)
  )) {
    expect_error(validate_model_world(reseal(change)), class = "suppose_error")
  }
})

test_that("someone chooses the submodel, from what was compared", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  comparison <- quick_comparison(fit, world, c("heat", "flow", "probe"))
  asked <- mock_projpred(predict = some_predictions())
  expect_snapshot(error = TRUE, {
    project_submodel(fit, world, comparison)
    project_submodel(fit, world, comparison, size = 1, terms = "heat")
    project_submodel(fit, world, comparison, size = 4)
    project_submodel(fit, world, comparison, size = 3)
    project_submodel(fit, world, comparison, terms = c("probe", "heat", "flow"))
    project_submodel(fit, world, comparison, terms = "humidity")
    project_submodel(fit, world, comparison, terms = c("heat", "heat"))
    project_submodel(fit, world, comparison, size = 1, draws = 101)
  })
  other <- yield_world(
    fit,
    scenarios = data.frame(heat = 0:1, flow = 0, probe = 0)
  )
  expect_error(
    project_submodel(fit, other, comparison, size = 1),
    "another snapshot",
    class = "suppose_model_mismatch"
  )
  expect_error(
    project_submodel(yield_fit(shift = 1), world, comparison, size = 1),
    "not the one",
    class = "suppose_model_mismatch"
  )
  expect_null(asked$projection)

  mock_projpred(predict = list(expected = NA, future = NA))
  expect_error(
    project_submodel(fit, world, comparison, size = 1),
    class = "suppose_projection_failed"
  )
})

test_that("proportions, counts and categories keep the snapshot's own terms", {
  skip_if_not_installed("brms")
  chance <- matrix(seq(0.2, 0.7, length.out = 200), 100)
  events <- matrix(rep(0:7, 25), 100)
  fit <- family_fit(family_cases()$binomial)
  for (scale in c("proportion", "count")) {
    world <- inspect_defaults(
      fit,
      data.frame(heat = c(-1, 1), trials = 8),
      "heat",
      c(heat = "units", trials = "tries"),
      threshold = 0.5,
      scale = scale
    )
    comparison <- quick_comparison(fit, world)
    mock_projpred(
      predict = list(expected = chance[1:60, ], future = events[1:60, ])
    )
    p <- project_submodel(fit, world, comparison, size = 0)
    times <- if (scale == "count") c(8, 1) else c(1, 1 / 8)
    expect_equal(do.call(rbind, p$expected), chance[1:60, ] * times[1])
    expect_equal(do.call(rbind, p$future), events[1:60, ] * times[2])
  }

  fit <- family_fit(family_cases()$cumulative)
  world <- family_world(fit)
  comparison <- quick_comparison(fit, world)
  # projpred may list the categories in an order of its own.
  mixed <- c("high", "low", "mid")
  answer <- list(
    expected = array(rep(c(0.5, 0.2, 0.3), each = 120), c(60, 2, 3)),
    future = structure(matrix(rep(1:3, 40), 60), cats = mixed)
  )
  mock_projpred(predict = answer)
  p <- project_submodel(fit, world, comparison, size = 0)
  expect_identical(p$categories, c("low", "mid", "high"))
  expect_equal(p$expected[[1]][[1]], c(0.2, 0.3, 0.5))
  expect_identical(p$future[[2]], mixed[answer$future[2, ]])
})

test_that("a group-level term follows the snapshot's prediction level", {
  skip_if_not_installed("brms")
  expect_identical(
    submodel_groups(c("heat", "(1 | site)", "(heat | site:day)")),
    c("site", "site:day")
  )
  fit <- site_fit()
  terms <- c("heat", "(1 | site)", "flow")
  scenarios <- data.frame(heat = c(-1, 0, 1), flow = 0, site = "new")
  worlds <- list(
    new_group = yield_world(
      fit,
      scenarios = scenarios,
      group_scope = "new_group"
    ),
    observed_group = yield_world(
      fit,
      scenarios = transform(scenarios, site = "b"),
      group_scope = "observed_group"
    ),
    population_mean = yield_world(
      fit,
      scenarios = scenarios[1:2],
      group_scope = "population_mean"
    )
  )
  said <- list()
  for (scope in names(worlds)) {
    comparison <- quick_comparison(
      fit,
      worlds[[scope]],
      terms,
      known_groups_reason = "The same four sites."
    )
    asked <- mock_projpred(predict = some_predictions())
    without <- project_submodel(fit, worlds[[scope]], comparison, size = 1)
    said[[scope]] <- grep("effect of site", without$limitations, value = TRUE)
    if (scope == "population_mean") {
      expect_snapshot(
        error = TRUE,
        project_submodel(fit, worlds[[scope]], comparison, size = 2)
      )
      next
    }
    p <- project_submodel(fit, worlds[[scope]], comparison, size = 2)
    said[[paste(scope, "kept")]] <- grep(
      "group_scope",
      p$structure,
      value = TRUE
    )
    expect_identical(
      levels(asked$newdata$site),
      c("a", "b", "c", "d", if (scope == "new_group") "new")
    )
    expect_true(world_comparable(p, worlds[[scope]]))
    # The line that explains the comparison must fit on the page.
    caption <- plot_model_world(worlds[[scope]], comparison = p)$labels$caption
    expect_match(caption, "dashed line")
    expect_lte(max(nchar(strsplit(caption, "\n")[[1]])), 90)
  }
  expect_snapshot(said)
})

test_that("an offset stays in the formula, and other parameters stay as they were", {
  skip_if_not_installed("brms")
  d <- family_data()
  d$days <- 2
  draws <- c(family_cases()$poisson[[3]], b_flow = 0.1)
  said <- function(family, extra = NULL) {
    fit <- brms_fit_with_draws(
      count ~ heat + flow + offset(log(days)),
      d,
      # Shuffled, so that the draws look like a chain and not like a trend.
      as.data.frame(c(draws, extra))[withr::with_seed(2, sample.int(100)), ],
      family = family
    )
    world <- inspect_defaults(
      fit,
      data.frame(heat = c(-1, 0, 1), flow = 0, days = 7),
      "heat",
      c(heat = "units", flow = "units", days = "days"),
      threshold = 1
    )
    comparison <- quick_comparison(fit, world, c("flow", "heat"))
    whole <- list(expected = matrix(1.5, 60, 3), future = matrix(2, 60, 3))
    mock_projpred(predict = whole)
    p <- project_submodel(fit, world, comparison, size = 1)
    writeLines(c(p$formula, p$limitations[-(1:3)]))
  }
  expect_snapshot({
    said(stats::poisson())
    said(brms::negbinomial(), list(shape = 5))
  })
})

# The rest runs projpred itself, on models whose draws are supplied.

skip_without_projpred <- function() {
  skip_if_not_installed("brms")
  skip_if_not_installed("projpred", "3.1.0")
}

test_that("with every term, a submodel predicts what the reference model does", {
  skip_without_projpred()
  scenarios <- data.frame(heat = c(-1, 0.5, 1))
  for (name in names(family_cases())) {
    fit <- family_fit(family_cases()[[name]])
    at <- scenarios
    at$trials <- if (name == "binomial") c(8, 3, 5)
    spec <- projection_spec(brms_introspect_model(fit))
    p <- projpred_predict(fit, spec, "heat", at, 60, 47)
    expect_length(p$draw_ids, 60)
    reference <- brms::posterior_epred(fit, at, draw_ids = p$draw_ids)
    if (name == "binomial") {
      reference <- sweep(reference, 2, at$trials, "/")
    }
    expect_equal(
      p$expected,
      reference,
      tolerance = 1e-3,
      ignore_attr = TRUE,
      label = name
    )
    if (name %in% c("cumulative", "categorical")) {
      expect_identical(attr(p$future, "cats"), levels(fit$data[[1]]))
    }
  }
})

test_that("simulated outcomes follow the likelihood that brms uses", {
  # Each outcome's own probability is spread evenly if it came from the right
  # distribution. Whole numbers get a random point within their step.
  n <- 4000
  mean <- c(0.4, 2.5)
  p <- list(shape = c(3, 1.5), phi = c(6, 9), nu = c(4, 20))
  for (name in names(Filter(\(f) !is.null(f$latent), projection_families()))) {
    latent <- projection_families()[[name]]$latent
    center <- if (name == "beta") mean / 4 else mean
    whole <- name %in% c("poisson", "negbinomial")
    withr::with_seed(3, {
      y <- latent$random(n, center, c(0.5, 2), p)
      at <- latent$cdf(y, center, c(0.5, 2), p)
      if (whole) {
        below <- latent$cdf(y - 1, center, c(0.5, 2), p)
        at <- below + stats::runif(n) * (at - below)
      }
    })
    expect_gt(stats::ks.test(at, "punif")$p.value, 0.01, label = name)
  }
})

test_that("a submodel is the closest one to each draw of the reference model", {
  skip_without_projpred()
  fit <- yield_fit()
  world <- yield_world(fit)
  comparison <- quick_comparison(fit, world, c("heat", "flow", "probe"))
  p <- project_submodel(fit, world, comparison, terms = "flow")
  # For a linear model, that is least squares on the draw's own predictions, and
  # what it cannot reproduce is added to sigma.
  draws <- as.data.frame(fit)[p$provenance$draw_ids, ]
  linear <- t(brms::posterior_linpred(fit, draw_ids = p$provenance$draw_ids))
  near <- stats::lm.fit(cbind(1, fit$data$flow), linear)
  expected <- do.call(rbind, p$expected)
  expect_equal(expected[, 1], unname(near$coefficients[1, ]), tolerance = 1e-6)
  sigma <- sqrt(draws$sigma^2 + colMeans(near$residuals^2))
  spread <- (do.call(rbind, p$future) - expected) / sigma
  expect_equal(stats::sd(spread), 1, tolerance = 0.15)
})

test_that("a categorical predictor keeps its categories", {
  skip_without_projpred()
  fit <- yield_fit(yield ~ heat + site)
  world <- inspect_defaults(
    fit,
    data.frame(site = c("d", "b"), heat = 0),
    "site",
    c(site = "site", heat = "units"),
    threshold = 1
  )
  comparison <- quick_comparison(fit, world, c("heat", "site"))
  p <- project_submodel(fit, world, comparison, terms = "site")
  # Least squares on site alone gives each site's average prediction.
  linear <- brms::posterior_linpred(fit, draw_ids = p$provenance$draw_ids)
  average <- sapply(c("d", "b"), function(site) {
    rowMeans(linear[, fit$data$site == site])
  })
  expect_equal(
    do.call(rbind, p$expected),
    average,
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})

test_that("a new group has one effect in each draw, for every scenario", {
  skip_without_projpred()
  d <- yield_data()
  draws <- posterior_like(
    stats::lm(yield ~ heat + flow, d),
    list(sd_site__Intercept = 5, sigma = 0.1)
  )
  effects <- outer(rep(1, nrow(draws)), c(-6, -2, 2, 6))
  colnames(effects) <- sprintf("r_site[%s,Intercept]", levels(d$site))
  fit <- brms_fit_with_draws(
    yield ~ heat + flow + (1 | site),
    d,
    cbind(draws, effects)
  )
  world <- yield_world(
    fit,
    scenarios = data.frame(heat = c(-1, 0, 1), flow = 0, site = "new"),
    group_scope = "new_group"
  )
  comparison <- quick_comparison(
    fit,
    world,
    c("(1 | site)", "heat", "flow"),
    known_groups_reason = "The same four sites."
  )
  p <- project_submodel(fit, world, comparison, terms = c("heat", "(1 | site)"))
  expected <- do.call(rbind, p$expected)
  future <- do.call(rbind, p$future)
  expect_gt(stats::sd(expected[, 1]), 3)
  # With an effect of its own, each outcome would be several units away.
  expect_lt(stats::sd(future - expected), 1.5)
  expect_gt(stats::cor(expected[, 1], expected[, 3]), 0.95)
})

test_that("every family can be reduced, and shown beside its reference", {
  skip_without_projpred()
  for (name in names(family_cases())) {
    fit <- family_fit(family_cases()[[name]])
    world <- family_world(fit)
    p <- project_submodel(fit, world, quick_comparison(fit, world), size = 0)
    expect_true(world_comparable(world, p), label = name)
    expect_s3_class(plot_model_world(world, comparison = p), "ggplot")
    # Nothing is left to tell the scenarios apart.
    first <- unlist(p$expected[[1]][1])
    expect_equal(unlist(p$expected[[1]][2]), first, label = name)
  }
})
