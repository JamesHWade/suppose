test_that("continuous and count families, smooths and nonlinear formulas are accepted", {
  skip_if_not_installed("brms")
  skip_if_not_installed("ggplot2")

  x_vals <- seq(1, 10, length.out = 20)
  scen <- data.frame(x = seq(1, 12, by = 1))

  scalar_cases <- list(
    list(
      fam = brms::student("identity"),
      y = 10 + 2 * x_vals,
      ot = "continuous",
      thr = 15
    ),
    list(
      fam = brms::student("log"),
      y = exp(1 + 0.1 * x_vals),
      ot = "continuous",
      thr = 5
    ),
    list(
      fam = stats::Gamma("log"),
      y = exp(1 + 0.1 * x_vals),
      ot = "continuous",
      thr = 5
    ),
    list(
      fam = stats::Gamma("identity"),
      y = 5 + x_vals,
      ot = "continuous",
      thr = 10
    ),
    list(
      fam = brms::Beta("logit"),
      y = stats::plogis(-1 + 0.2 * x_vals),
      ot = "continuous",
      thr = 0.5
    ),
    list(
      fam = stats::poisson("log"),
      y = round(exp(0.5 + 0.1 * x_vals)),
      ot = "count",
      thr = 4
    ),
    list(
      fam = brms::negbinomial("log"),
      y = round(exp(0.5 + 0.1 * x_vals)),
      ot = "count",
      thr = 4
    )
  )

  for (tc in scalar_cases) {
    fit <- make_mock_brmsfit(
      y ~ x,
      data = data.frame(x = x_vals, y = tc$y),
      family = tc$fam
    )
    with_mock_brms_preds(
      epred_fn = function(object, newdata, draw_ids, ...) {
        n_d <- length(draw_ids)
        n_s <- nrow(newdata)
        base <- if (tc$fam$family == "Beta") {
          stats::plogis(-1 + 0.2 * newdata$x)
        } else if (tc$ot == "count") {
          exp(0.5 + 0.1 * newdata$x)
        } else {
          5 + newdata$x
        }
        outer(seq(0.95, 1.05, length.out = n_d), base, "*")
      },
      predict_fn = function(object, newdata, draw_ids, ...) {
        n_d <- length(draw_ids)
        n_s <- nrow(newdata)
        base <- if (tc$fam$family == "Beta") {
          stats::plogis(-1 + 0.2 * newdata$x)
        } else if (tc$ot == "count") {
          round(exp(0.5 + 0.1 * newdata$x))
        } else {
          5 + newdata$x
        }
        mat <- outer(rep(1, n_d), base, "*")
        if (tc$ot == "count") {
          mat
        } else {
          mat + matrix(stats::rnorm(n_d * n_s, 0, 0.02), n_d, n_s)
        }
      },
      code = {
        w <- inspect_defaults(
          fit,
          scenarios = scen,
          varying = "x",
          units = c(x = "degC"),
          threshold = tc$thr
        )
        expect_s3_class(w, "suppose_model_world")
        expect_identical(world_outcome_type(w), tc$ot)
        expect_identical(tolower(w$family), tolower(tc$fam$family))
        expect_identical(w$link, tc$fam$link)
        expect_s3_class(plot_model_world(w), "ggplot")
        if (tc$ot == "count") {
          expect_true(any(grepl("non-negative integer counts", w$structure)))
        }
      }
    )
  }

  # Smooth s(x)
  fit_sm <- make_mock_brmsfit(
    y ~ s(x, k = 5),
    data = data.frame(x = x_vals, y = sin(x_vals)),
    family = stats::gaussian()
  )
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), sin(newdata$x), "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), sin(newdata$x), "*") + 0.1
    },
    code = {
      w_sm <- inspect_defaults(fit_sm, scen, "x", c(x = "degC"), threshold = 0)
      expect_true(any(grepl("Smooth term", w_sm$structure)))
    }
  )

  # Distributional subformula: requires z in scenarios, no constant-SD boilerplate
  d_dist <- data.frame(x = x_vals, z = rep(c(1, 2), each = 10), y = 10 + x_vals)
  fit_dist <- make_mock_brmsfit(
    brms::bf(y ~ x, sigma ~ z),
    data = d_dist,
    family = stats::gaussian()
  )
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 10 + newdata$x, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 10 + newdata$x, "*") + 0.5
    },
    code = {
      expect_error(
        inspect_defaults(fit_dist, scen, "x", c(x = "degC"), threshold = 12),
        class = "suppose_scenarios"
      )
      scen_dist <- data.frame(x = seq(1, 12, by = 1), z = 1)
      w_dist <- inspect_defaults(
        fit_dist,
        scen_dist,
        "x",
        c(x = "degC", z = "bar"),
        threshold = 12
      )
      expect_true(any(grepl("Distributional subformula", w_dist$structure)))
      expect_false(any(grepl("common residual SD", w_dist$structure)))
    }
  )

  # Nonlinear formula (nl = TRUE)
  fit_nl <- make_mock_brmsfit(
    brms::bf(y ~ a * exp(-b * x), a + b ~ 1, nl = TRUE),
    data = data.frame(x = x_vals, y = 10 * exp(-0.1 * x_vals)),
    family = stats::gaussian()
  )
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 10 * exp(-0.1 * newdata$x), "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 10 * exp(-0.1 * newdata$x), "*") + 0.1
    },
    code = {
      w_nl <- inspect_defaults(fit_nl, scen, "x", c(x = "min"), threshold = 5)
      expect_true(any(grepl("Nonlinear parameter formula", w_nl$structure)))
    }
  )
})

test_that("models outside the prediction contract are refused by name", {
  skip_if_not_installed("brms")
  d <- data.frame(
    x = 1:10,
    z = 1:10,
    y = 1:10,
    y2 = 1:10,
    se_y = rep(0.5, 10),
    w = rep(1, 10),
    expo = rep(2, 10)
  )
  scen <- data.frame(x = 1:5)

  bad_fits <- list(
    mv = suppressMessages(make_mock_brmsfit(
      brms::bf(mvbind(y, y2) ~ x),
      data = d
    )),
    stanvars = make_mock_brmsfit(y ~ x, data = d, stanvars = list("real foo;")),
    custom_fam = make_mock_brmsfit(
      y ~ x,
      data = d,
      family = brms::custom_family(
        "my_custom",
        dpars = "mu",
        links = "identity"
      )
    ),
    prior_only = make_mock_brmsfit(y ~ x, data = d, sample_prior = "only"),
    meanfield = make_mock_brmsfit(y ~ x, data = d, algorithm = "meanfield"),
    se_add = make_mock_brmsfit(y | se(se_y) ~ x, data = d),
    weights_add = make_mock_brmsfit(y | weights(w) ~ x, data = d),
    rate_add = make_mock_brmsfit(
      y | rate(expo) ~ x,
      data = d,
      family = stats::poisson()
    ),
    mi_add = make_mock_brmsfit(y | mi() ~ x, data = d),
    me_pred = make_mock_brmsfit(y ~ me(x, se_y), data = d),
    t2_smooth = make_mock_brmsfit(y ~ t2(x, z), data = d),
    bad_family = make_mock_brmsfit(y ~ x, data = d, family = brms::weibull()),
    bad_link = make_mock_brmsfit(
      y ~ x,
      data = d,
      family = stats::poisson("identity")
    ),
    data2 = make_mock_brmsfit(y ~ x, data = d, data2 = list(M = diag(10)))
  )

  for (nm in names(bad_fits)) {
    expect_error(
      inspect_defaults(bad_fits[[nm]], scen, "x", c(x = "u"), threshold = 3),
      class = "suppose_unsupported",
      info = paste("Expected rejection for:", nm)
    )
  }
})

test_that("the count and smooth examples open, plot and keep a review", {
  skip_if_not_installed("ggplot2")
  for (ex in c("negbinomial", "smooth")) {
    w <- suppose_model_example(ex)
    expect_s3_class(w, "suppose_model_world")
    expect_identical(w$provenance$engine, "brms")
    expect_equal(w$provenance$divergences, 0)
    expect_lt(w$provenance$max_rhat, 1.01)
    if (ex == "negbinomial") {
      expect_identical(world_outcome_type(w), "count")
      expect_gte(min(unlist(w$future)), 0)
    } else {
      expect_identical(world_outcome_type(w), "continuous")
      expect_true(any(grepl("Smooth term", w$structure)))
    }
    expect_s3_class(plot_model_world(w), "ggplot")
    rec <- record_model_implication(
      elicitation_record(claim("Check bundled model.", "A")),
      w,
      claim("Conditional implication.", "A"),
      position = "qualify",
      reason = "Synthetic teaching snapshot.",
      challenge = "Test at high predictor setting.",
      author = "A",
      reviewed = TRUE,
      scenario = 5L
    )
    expect_equal(rec$schema_version, 15L)
    path <- withr::local_tempfile(fileext = ".json")
    write_record(rec, path)
    expect_equal(read_record(path), rec)
  }
})

test_that("the workbench describes the count and smooth examples", {
  skip_if_no_app()
  count <- world_panels(suppose_model_example("negbinomial"))
  expect_match(count[["consequences"]], "One future integer count")
  expect_match(count[["plot_description"]], "non-negative integer counts")
  smooth <- world_panels(suppose_model_example("smooth"))
  expect_match(smooth[["consequences"]], "One future outcome")
  expect_match(smooth[["implications"]], "within the supplied fitting range")
})

test_that("the controls change with the model, not with the record", {
  skip_if_no_app()
  drawn <- character()
  local_mocked_bindings(
    world_scenario_control = function(ns, w, value = NULL) {
      drawn <<- c(drawn, w$title)
      shiny::tags$div()
    }
  )
  first <- suppose_model_example("linear")
  second <- suppose_model_example("smooth")
  current <- shiny::reactiveVal(elicitation_record(claim("Q", "A")))
  shiny::testServer(
    model_world_server,
    args = list(current = current, guard = function() NULL),
    {
      session$setInputs(model = first$id, mounted = 1, scenario = 70)
      invisible(output$scenario_control)
      expect_identical(unique(drawn), first$title)
      # Keeping a model or a review makes a new record. Redrawing the control
      # then would put the scenario back to where it started.
      drawn <<- character()
      current(record_model_world(current(), first))
      session$flushReact()
      expect_length(drawn, 0L)
      session$setInputs(model = second$id)
      expect_identical(drawn, second$title)
      # A window opened again needs its controls drawn again.
      session$setInputs(mounted = 2)
      expect_identical(drawn, rep(second$title, 2))
    }
  )
})

test_that("snapshots from schema 14 stay as they were saved", {
  linear <- suppose_model_example("linear")
  expect_false(world_uses_schema15(linear))
  rec14 <- record_model_world(elicitation_record(claim("Q", "A")), linear)
  expect_equal(rec14$schema_version, 14L)
  nb <- suppose_model_example("negbinomial")
  expect_true(world_uses_schema15(nb))
  rec15 <- record_model_world(elicitation_record(claim("Q", "A")), nb)
  expect_equal(rec15$schema_version, 15L)
  bad <- rec15
  bad$schema_version <- 14L
  expect_error(validate_record(bad), class = "suppose_schema")
})

test_that("expected outcomes are brms's own, and future ones add only the noise", {
  skip_if_not_installed("brms")
  n <- 1000
  slope <- withr::with_seed(4, stats::runif(n, 0.5, 1.5))
  fit <- brms_fit_with_draws(
    y ~ x,
    data.frame(x = 1:8, y = 1:8),
    cbind(b_Intercept = 2, b_x = slope, sigma = 0.5, Intercept = 2)
  )
  scenarios <- data.frame(x = c(0, 4, 8))
  w <- inspect_defaults(
    fit,
    scenarios,
    "x",
    c(x = "mm"),
    threshold = 1,
    draws = n
  )
  expected <- world_matrix(w, "expected")
  expect_equal(expected, outer(slope, scenarios$x) + 2)
  noise <- world_matrix(w, "future") - expected
  expect_equal(stats::sd(noise), 0.5, tolerance = 0.05)
  # One draw's outcomes share its curve and nothing else.
  expect_lt(abs(stats::cor(noise[, 1], noise[, 2])), 0.1)
})

test_that("a response computed inside the formula is refused", {
  skip_if_not_installed("brms")
  d <- data.frame(x = 1:10, y = exp(1:10 / 5))
  scenarios <- data.frame(x = 1:3)
  for (formula in list(log(y) ~ x, I(y / 2) ~ x)) {
    expect_error(
      inspect_defaults(
        make_mock_brmsfit(formula, d),
        scenarios,
        "x",
        c(x = "mm"),
        threshold = 1
      ),
      "computes its response",
      class = "suppose_unsupported"
    )
  }
})

test_that("diagnostics that cannot be read are unknown, not zero", {
  skip_if_not_installed("brms")
  fit <- brms_fit_with_draws(
    y ~ x,
    data.frame(x = 1:8, y = 1:8),
    cbind(b_Intercept = 2, b_x = rep(1, 60), sigma = 0.5, Intercept = 2)
  )
  w <- inspect_defaults(
    fit,
    data.frame(x = 1:3),
    "x",
    c(x = "mm"),
    threshold = 1
  )
  expect_null(w$provenance$divergences)
  expect_null(w$provenance$max_rhat)

  skip_if_no_app()
  shiny::testServer(
    model_world_server,
    args = list(
      current = shiny::reactiveVal(NULL),
      guard = function() NULL,
      model = w
    ),
    {
      session$setInputs(model = w$id, mounted = 1, scenario = 1)
      expect_match(output$intro$html, "diagnostics need attention")
      expect_match(output$provenance$html, "divergences not available")
    }
  )
})

test_that("a snapshot cannot hold outcomes of the wrong kind", {
  counts <- suppose_model_example("negbinomial")
  edit <- function(field, value) {
    x <- unclass(counts)
    x$id <- x$type <- NULL
    x[[field]][[1]][1] <- value
    seal(x, "suppose_model_world")
  }
  expect_no_error(validate_model_world(edit("future", 3)))
  expect_error(
    validate_model_world(edit("future", 2.5)),
    class = "suppose_record"
  )
  expect_error(
    validate_model_world(edit("expected", -1)),
    class = "suppose_record"
  )
})

test_that("outcomes within one unit of zero keep enough decimals to differ", {
  skip_if_not_installed("brms")
  skip_if_no_app()
  fit <- brms_fit_with_draws(
    y ~ x,
    data.frame(x = 1:8, y = 1:8 / 10),
    cbind(b_Intercept = -1, b_x = rep(0.02, 60), phi = 50, Intercept = 0),
    family = brms::Beta()
  )
  w <- inspect_defaults(
    fit,
    data.frame(x = 1:3),
    "x",
    c(x = "mm"),
    threshold = 0.5
  )
  shiny::testServer(
    model_world_server,
    args = list(
      current = shiny::reactiveVal(NULL),
      guard = function() NULL,
      model = w
    ),
    {
      session$setInputs(
        model = w$id,
        mounted = 1,
        scenario = 1,
        threshold = 0.5,
        realization = 1
      )
      expect_match(
        output$consequences$html,
        sprintf("%.3f units", stats::plogis(-0.98)),
        fixed = TRUE
      )
    }
  )
})

test_that("the examples on offer are the ones that ship", {
  shipped <- list.files(
    system.file("model-worlds", package = "suppose"),
    "[.]json$"
  )
  # suppose_projection_example() opens the pilot files.
  pilot <- c("pilot", "pilot-comparison", "pilot-submodel")
  expect_setequal(paste0(c(world_example_names(), pilot), ".json"), shipped)
  expect_named(world_examples(), world_example_names())
})

test_that("a fit keeps its fingerprint until the model itself changes", {
  skip_if_not_installed("brms")
  d <- data.frame(x = 1:8, site = gl(2, 4), y = 1:8 / 10)
  draws <- cbind(
    b_Intercept = rep(c(0, 1), 30),
    b_x = 0.02,
    sigma = 0.1,
    Intercept = 0
  )
  fingerprint <- function(fit) {
    inspect_defaults(
      fit,
      data.frame(x = 1:3),
      "x",
      c(x = "mm"),
      threshold = 0.5
    )$provenance$model_hash
  }
  fit <- brms_fit_with_draws(y ~ x, d, draws)
  first <- fingerprint(fit)

  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(fit, path)
  expect_identical(fingerprint(readRDS(path)), first)
  # brms::add_criterion() stores its result here.
  scored <- fit
  scored$criteria$loo <- list(estimates = 1)
  expect_identical(fingerprint(scored), first)

  moved <- draws
  moved[1, "b_x"] <- 0.03
  expect_false(fingerprint(brms_fit_with_draws(y ~ x, d, moved)) == first)
  edited <- d
  edited$y[1] <- 0.9
  expect_false(fingerprint(brms_fit_with_draws(y ~ x, edited, draws)) == first)
  other_prior <- brms_fit_with_draws(
    y ~ x,
    d,
    draws,
    prior = brms::set_prior("normal(0, 1)", class = "b")
  )
  expect_false(fingerprint(other_prior) == first)

  # Which level is the event depends on their order, and nothing else shows it.
  sold <- function(levels) {
    d$sold <- factor(rep(c("no", "yes"), 4), levels = levels)
    chance <- draws[, c("b_Intercept", "b_x", "Intercept")]
    brms_fit_with_draws(sold ~ x, d, chance, family = brms::bernoulli())
  }
  expect_false(
    fingerprint(sold(c("no", "yes"))) == fingerprint(sold(c("yes", "no")))
  )

  # Contrasts change what a coefficient means, and only the data show them.
  by_site <- function(site) {
    d$site <- site
    draws <- cbind(b_Intercept = rep(c(0, 1), 30), b_site1 = 1, sigma = 0.1)
    brms_model_hash(brms_fit_with_draws(
      y ~ site,
      d,
      cbind(draws, Intercept = 0)
    ))
  }
  whole <- half <- d$site
  stats::contrasts(whole) <- stats::contr.sum(2)
  stats::contrasts(half) <- stats::contr.sum(2) / 2
  expect_identical(by_site(whole), by_site(whole))
  expect_false(by_site(whole) == by_site(half))

  # These reach Stan as data, so the draws and the program can be the same.
  d$block <- rep(1:2, each = 4)
  hash_of <- function(formula, ...) {
    brms_model_hash(brms_fit_with_draws(formula, d, draws, ...))
  }
  pairs <- list(
    `size of an offset` = list(
      hash_of(brms::bf(y ~ 1, sigma ~ offset(x / 10))),
      hash_of(brms::bf(y ~ 1, sigma ~ offset(x / 5)))
    ),
    `where a series starts` = suppressWarnings(list(
      hash_of(brms::bf(y ~ x + block, autocor = ~ ar(x, p = 1))),
      hash_of(brms::bf(y ~ x + block, autocor = ~ ar(x, block, p = 1)))
    )),
    `knots of a smooth` = list(
      hash_of(y ~ s(x, k = 3), knots = list(x = c(1, 4, 8))),
      hash_of(y ~ s(x, k = 3), knots = list(x = c(1, 6, 8)))
    )
  )
  for (what in names(pairs)) {
    expect_false(pairs[[what]][[1]] == pairs[[what]][[2]], label = what)
  }
  expect_identical(
    hash_of(brms::bf(y ~ x, sigma ~ x)),
    local(hash_of(brms::bf(y ~ x, sigma ~ x)))
  )
})
