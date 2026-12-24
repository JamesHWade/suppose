test_that("events and proportions keep their scale in summaries and comparisons", {
  skip_if_not_installed("brms")
  skip_if_not_installed("ggplot2")

  d_bern <- data.frame(x = seq(-2, 2, length.out = 20), y = rep(c(0L, 1L), 10))
  scen <- data.frame(x = seq(-2, 2, by = 0.5))
  fit_bern <- make_mock_brmsfit(
    y ~ x,
    data = d_bern,
    family = brms::bernoulli("logit")
  )

  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      p <- stats::plogis(0.8 * newdata$x)
      outer(seq(0.9, 1.1, length.out = length(draw_ids)), p, function(a, b) {
        pmin(0.99, pmax(0.01, a * b))
      })
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      withr::with_seed(5, {
        p <- stats::plogis(0.8 * newdata$x)
        matrix(
          stats::rbinom(
            length(draw_ids) * nrow(newdata),
            1,
            rep(p, each = length(draw_ids))
          ),
          length(draw_ids),
          nrow(newdata)
        )
      })
    },
    code = {
      expect_error(
        inspect_defaults(fit_bern, scen, "x", c(x = "dose"), threshold = 1.5),
        class = "suppose_threshold"
      )
      w_bern <- inspect_defaults(
        fit_bern,
        scen,
        "x",
        c(x = "dose"),
        threshold = 0.5
      )
      expect_identical(world_outcome_type(w_bern), "binary")
      s <- world_summary(w_bern, 5L, threshold = 0.5)
      expect_identical(s$outcome_type, "binary")
      expect_null(s[["future"]])
      expect_true(
        is.numeric(s$future_event_rate) &&
          s$future_event_rate >= 0 &&
          s$future_event_rate <= 1
      )
      p <- plot_model_world(w_bern)
      expect_s3_class(p, "ggplot")
      geom_classes <- vapply(
        p$layers,
        function(l) class(l$geom)[1],
        character(1)
      )
      expect_equal(sum(geom_classes == "GeomRibbon"), 1L)
    }
  )

  # Binomial without trials() rejected
  fit_bad_binom <- make_mock_brmsfit(
    y ~ x,
    data = d_bern,
    family = stats::binomial("logit")
  )
  expect_error(
    inspect_defaults(fit_bad_binom, scen, "x", c(x = "dose"), threshold = 0.5),
    class = "suppose_unsupported"
  )

  # Binomial with trials(n): proportion vs count scaling & invalid trials checks
  d_bin <- data.frame(
    x = seq(0, 10, length.out = 12),
    n = rep(100L, 12),
    y = round(seq(10, 60, length.out = 12))
  )
  fit_bin <- make_mock_brmsfit(
    y | trials(n) ~ x,
    data = d_bin,
    family = stats::binomial("probit")
  )
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      p <- stats::pnorm(-1 + 0.15 * newdata$x)
      outer(rep(1, length(draw_ids)), newdata$n * p, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      withr::with_seed(9, {
        p <- stats::pnorm(-1 + 0.15 * newdata$x)
        mat <- matrix(NA_real_, length(draw_ids), nrow(newdata))
        for (j in seq_len(nrow(newdata))) {
          mat[, j] <- stats::rbinom(length(draw_ids), newdata$n[j], p[j])
        }
        mat
      })
    },
    code = {
      # Missing trials column
      expect_error(
        inspect_defaults(
          fit_bin,
          data.frame(x = 1:5),
          "x",
          c(x = "u"),
          threshold = 0.5
        ),
        class = "suppose_scenarios"
      )
      # Non-positive trials
      expect_error(
        inspect_defaults(
          fit_bin,
          data.frame(x = 1:5, n = 0),
          "x",
          c(x = "u", n = "k"),
          threshold = 0.5
        ),
        class = "suppose_scenarios"
      )
      # Out-of-range proportion threshold
      expect_error(
        inspect_defaults(
          fit_bin,
          data.frame(x = 1:5, n = 100L),
          "x",
          c(x = "u", n = "k"),
          threshold = 2,
          scale = "proportion"
        ),
        class = "suppose_threshold"
      )
      w_prop <- inspect_defaults(
        fit_bin,
        data.frame(x = 1:5, n = 100L),
        "x",
        c(x = "u", n = "k"),
        threshold = 0.3,
        scale = "proportion"
      )
      w_cnt <- inspect_defaults(
        fit_bin,
        data.frame(x = 1:5, n = 100L),
        "x",
        c(x = "u", n = "k"),
        threshold = 30,
        scale = "count"
      )
      expect_identical(world_outcome_type(w_prop), "proportion")
      expect_identical(w_prop$response_scale, "proportion")
      expect_identical(world_outcome_type(w_cnt), "count")
      expect_identical(w_cnt$response_scale, "count")
      expect_equal(
        world_matrix(w_prop, "expected") * 100,
        world_matrix(w_cnt, "expected"),
        tolerance = 1e-12
      )
      expect_equal(
        world_matrix(w_prop, "future") * 100,
        world_matrix(w_cnt, "future"),
        tolerance = 1e-12
      )
      expect_false(world_comparable(w_prop, w_cnt))
      w_prop_200 <- inspect_defaults(
        fit_bin,
        data.frame(x = 1:5, n = 200L),
        "x",
        c(x = "u", n = "k"),
        threshold = 0.3,
        scale = "proportion"
      )
      expect_false(world_comparable(w_prop, w_prop_200))
    }
  )
})

test_that("the conversion example opens, plots and keeps a review", {
  skip_if_not_installed("ggplot2")
  w <- suppose_model_example("conversion")
  expect_identical(w$family, "binomial")
  expect_identical(world_outcome_type(w), "proportion")
  expect_identical(w$response_scale, "proportion")
  expect_equal(w$provenance$divergences, 0)
  expect_lt(w$provenance$max_rhat, 1.01)
  expect_s3_class(plot_model_world(w), "ggplot")
  rec <- record_model_implication(
    elicitation_record(claim("Conversion check", "A")),
    w,
    claim("Conversion rises with discount.", "A"),
    position = "qualify",
    reason = "No overdispersion modeled.",
    challenge = "Run a randomized holdout.",
    author = "A",
    reviewed = TRUE,
    scenario = 11L,
    threshold = 0.25
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(rec, path)
  expect_equal(read_record(path), rec)

  skip_if_no_app()
  panels <- world_panels(w)
  expect_match(panels[["intro"]], "Binomial display scale: proportion")
  expect_match(panels[["consequences"]], "One future cohort proportion")
  current <- shiny::reactiveVal(NULL)
  shiny::testServer(
    model_world_server,
    args = list(current = current, guard = function() NULL, model = w),
    {
      session$setInputs(
        model = w$id,
        mounted = 1,
        scenario = 10,
        threshold = 0.25,
        realization = 2,
        comparison = "none",
        claim = "Expected conversion around 10% discount.",
        position = "qualify",
        reason = "Observational cohorts.",
        challenge = "Measure a new cohort.",
        author = "B"
      )
      session$setInputs(reviewed = TRUE)
      session$setInputs(retain = 1)
      expect_length(current()$model_implications, 1)
      expect_equal(current()$model_implications[[1]]$threshold, 0.25)
    }
  )
})

test_that("two-level outcomes are coded as brms codes them, and the event is named", {
  skip_if_not_installed("brms")
  outcomes <- list(
    number = rep(0:1, 5),
    logical = rep(c(FALSE, TRUE), 5),
    label = rep(c("no", "yes"), 5),
    level = factor(rep(c("pass", "fail"), 5), levels = c("pass", "fail"))
  )
  events <- list(NULL, "TRUE", "yes", "fail")
  for (i in seq_along(outcomes)) {
    d <- data.frame(x = 1:10)
    d$y <- outcomes[[i]]
    fit <- brms_fit_with_draws(
      y ~ x,
      d,
      cbind(b_Intercept = 0, b_x = rep(0.1, 60), Intercept = 0),
      family = brms::bernoulli()
    )
    w <- inspect_defaults(
      fit,
      data.frame(x = 1:3),
      "x",
      c(x = "mm"),
      threshold = 0.5
    )
    expect_equal(
      vapply(w$fitting_points, `[[`, numeric(1), "y"),
      as.numeric(brms::standata(fit)$Y)
    )
    named <- grep("The event \\(1\\) is", w$structure, value = TRUE)
    expect_identical(
      named,
      if (is.null(events[[i]])) {
        character()
      } else {
        paste0("The event (1) is y = ", events[[i]], ".")
      }
    )
  }
})

test_that("trials() may be an expression, and counts keep to their own cohort size", {
  skip_if_not_installed("brms")
  d <- data.frame(x = 1:6, pairs = rep(c(10L, 20L), 3), y = 1:6)
  fit <- brms_fit_with_draws(
    y | trials(2 * pairs) ~ x,
    d,
    cbind(b_Intercept = 0, b_x = rep(0, 60), Intercept = 0),
    family = stats::binomial()
  )
  look <- function(scale, threshold, pairs = 10L) {
    inspect_defaults(
      fit,
      data.frame(x = 1:3, pairs = pairs),
      "x",
      c(x = "mm", pairs = "n"),
      threshold = threshold,
      scale = scale
    )
  }
  rate <- look("proportion", 0.5)
  expect_equal(rate$trials, rep(20, 3))
  expect_equal(unique(unlist(rate$expected)), 0.5)
  expect_equal(
    vapply(rate$fitting_points, `[[`, numeric(1), "y"),
    d$y / (2 * d$pairs)
  )
  expect_error(
    look("proportion", 0.5, pairs = 1.2),
    "`trials(2 * pairs)` must give positive whole numbers in `scenarios`.",
    fixed = TRUE
  )
  # Half the fitted cohorts held 40, so their counts do not share this axis.
  count <- look("count", 5)
  expect_equal(unique(unlist(count$expected)), 10)
  expect_length(count$fitting_points, 0L)
})

test_that("a cohort size that also predicts the rate counts as a predictor", {
  skip_if_not_installed("brms")
  d <- data.frame(x = 1:6, n = rep(c(10L, 20L), 3), y = 1:6)
  points <- function(formula, draws) {
    fit <- brms_fit_with_draws(formula, d, draws, family = stats::binomial())
    w <- inspect_defaults(
      fit,
      data.frame(x = 1:3, n = 10L),
      "x",
      c(x = "mm", n = "visitors"),
      threshold = 0.5,
      scale = "proportion"
    )
    length(w$fitting_points)
  }
  draws <- cbind(b_Intercept = 0, b_x = rep(0, 60), b_n = 0.1, Intercept = 0)
  expect_identical(points(y | trials(n) ~ x, draws[, -3]), 6L)
  # Cohorts of 20 have another expected rate, so they do not belong beside these
  # predictions for cohorts of 10.
  expect_identical(points(y | trials(n) ~ x + n, draws), 0L)
})
