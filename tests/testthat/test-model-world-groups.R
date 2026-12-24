test_that("categorical predictors get discrete plots and controls", {
  skip_if_not_installed("brms")
  skip_if_not_installed("ggplot2")

  d_cat <- data.frame(
    method = factor(
      rep(c("Standard", "Modified"), each = 10),
      levels = c("Standard", "Modified")
    ),
    y = c(stats::rnorm(10, 50, 2), stats::rnorm(10, 60, 2))
  )
  fit_cat <- make_mock_brmsfit(
    y ~ method,
    data = d_cat,
    family = stats::gaussian()
  )
  scen_cat <- data.frame(method = c("Standard", "Modified", "Pilot"))

  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      mu <- c(Standard = 50, Modified = 60, Pilot = 65)[as.character(
        newdata$method
      )]
      outer(seq(-1, 1, length.out = length(draw_ids)), unname(mu), "+")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      mu <- c(Standard = 50, Modified = 60, Pilot = 65)[as.character(
        newdata$method
      )]
      outer(seq(-2, 2, length.out = length(draw_ids)), unname(mu), "+")
    },
    code = {
      expect_error(
        inspect_defaults(
          fit_cat,
          scen_cat,
          varying = "method",
          units = c(method = "protocol"),
          training_range = c(1, 2),
          threshold = 55
        ),
        class = "suppose_input"
      )
      w_cat <- inspect_defaults(
        fit_cat,
        scen_cat,
        varying = "method",
        units = c(method = "protocol"),
        threshold = 55
      )
      expect_identical(world_varying_type(w_cat), "categorical")
      expect_null(w_cat$training_range)
      expect_identical(w_cat$observed_levels, c("Standard", "Modified"))
      expect_false(world_scenario_outside(w_cat, 1L))
      expect_true(world_scenario_outside(w_cat, 3L))
      p <- plot_model_world(w_cat, scenario = 3L)
      expect_s3_class(p, "ggplot")
      geom_classes <- vapply(
        p$layers,
        function(l) class(l$geom)[1],
        character(1)
      )
      expect_false("GeomRibbon" %in% geom_classes)
      expect_true("GeomLinerange" %in% geom_classes)

      rec <- record_model_implication(
        elicitation_record(claim("Compare protocols", "A")),
        w_cat,
        claim("Pilot is an unseen level.", "A"),
        position = "challenge",
        reason = "Unobserved protocol level.",
        challenge = "Run Pilot protocol.",
        author = "A",
        reviewed = TRUE,
        scenario = 3L
      )
      path <- withr::local_tempfile(fileext = ".json")
      write_record(rec, path)
      expect_equal(read_record(path), rec)

      skip_if_no_app()
      html <- as.character(model_world_ui(
        "mw",
        stats::setNames(list(w_cat), w_cat$id)
      ))
      expect_match(html, "<select[^>]*id=\"mw-scenario\"")
      current <- shiny::reactiveVal(NULL)
      shiny::testServer(
        model_world_server,
        args = list(current = current, guard = function() NULL, model = w_cat),
        {
          session$setInputs(
            model = w_cat$id,
            mounted = 1,
            scenario = "Pilot",
            threshold = 55,
            realization = 2,
            comparison = "none",
            claim = "Pilot prediction is extrapolated.",
            position = "challenge",
            reason = "Pilot was not observed.",
            challenge = "Test Pilot directly.",
            author = "C"
          )
          session$setInputs(reviewed = TRUE)
          session$setInputs(retain = 1)
          expect_equal(current()$model_implications[[1]]$scenario, 3L)
          expect_match(
            as.character(output$scenario_control$html),
            "<select[^>]*id=\"[^\"]*scenario\""
          )
        }
      )
    }
  )
})

test_that("a model with groups needs a prediction level, which brms receives", {
  skip_if_not_installed("brms")
  d_grp <- data.frame(
    x = rep(1:5, 4),
    site = factor(rep(c("S1", "S2"), each = 10)),
    batch = factor(rep(c("B1", "B2"), times = 10)),
    y = rnorm(20, 50, 3)
  )
  fit_cross <- make_mock_brmsfit(
    y ~ x + (1 | site) + (1 | batch),
    data = d_grp,
    family = stats::gaussian()
  )
  scen_both <- data.frame(x = 1:5, site = "S1", batch = "B_new")

  # Missing group_scope rejected
  expect_error(
    inspect_defaults(
      fit_cross,
      scen_both,
      "x",
      c(x = "degC", site = "site", batch = "batch"),
      threshold = 50
    ),
    class = "suppose_group_scope"
  )
  # Incompatible level: observed_group with unseen label
  expect_error(
    inspect_defaults(
      fit_cross,
      scen_both,
      "x",
      c(x = "degC", site = "site", batch = "batch"),
      threshold = 50,
      group_scope = "observed_group"
    ),
    class = "suppose_group_scope"
  )
  # Incompatible level: new_group with observed label
  expect_error(
    inspect_defaults(
      fit_cross,
      scen_both,
      "x",
      c(x = "degC", site = "site", batch = "batch"),
      threshold = 50,
      group_scope = "new_group"
    ),
    class = "suppose_group_scope"
  )
  # Incomplete named group_scope rejected
  expect_error(
    inspect_defaults(
      fit_cross,
      scen_both,
      "x",
      c(x = "degC", site = "site", batch = "batch"),
      threshold = 50,
      group_scope = c(site = "observed_group")
    ),
    class = "suppose_group_scope"
  )

  # Named mixed scope: observed site + population_mean batch (omits batch column!)
  cap_mixed <- with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 45 + newdata$x, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 45 + newdata$x, "*") + 0.5
    },
    code = {
      w_mix <- inspect_defaults(
        fit_cross,
        data.frame(x = 1:5, site = "S1"),
        "x",
        c(x = "degC", site = "site"),
        threshold = 50,
        group_scope = c(site = "observed_group", batch = "population_mean")
      )
      expect_equal(
        w_mix$group_scope[c("site", "batch")],
        list(site = "observed_group", batch = "population_mean")
      )
      expect_null(w_mix$sample_new_levels)
      expect_true(any(grepl("Prediction level", w_mix$structure)))
    }
  )
  expect_equal(
    paste(deparse(cap_mixed$calls[[1]]$re_formula), collapse = " "),
    "~(1 | site)"
  )
  expect_false(cap_mixed$calls[[1]]$allow_new_levels)

  # Named mixed scope with new_group and sample_new_levels = "uncertainty"
  cap_new <- with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 45 + newdata$x, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 45 + newdata$x, "*") + 1
    },
    code = {
      w_unc <- inspect_defaults(
        fit_cross,
        scen_both,
        "x",
        c(x = "degC", site = "site", batch = "batch"),
        threshold = 50,
        group_scope = c(site = "observed_group", batch = "new_group"),
        sample_new_levels = "uncertainty"
      )
      expect_identical(w_unc$sample_new_levels, "uncertainty")
      w_gau <- inspect_defaults(
        fit_cross,
        scen_both,
        "x",
        c(x = "degC", site = "site", batch = "batch"),
        threshold = 50,
        group_scope = c(site = "observed_group", batch = "new_group"),
        sample_new_levels = "gaussian"
      )
      expect_identical(w_gau$sample_new_levels, "gaussian")
      expect_true(world_comparable(w_unc, w_gau))
    }
  )
  expect_true(cap_new$calls[[1]]$allow_new_levels)
  expect_identical(cap_new$calls[[1]]$sample_new_levels, "uncertainty")
  expect_identical(cap_new$calls[[2]]$sample_new_levels, "gaussian")

  # Population mean everywhere: re_formula = NA, group cols omitted
  cap_pop <- with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 45 + newdata$x, "*")
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      outer(rep(1, length(draw_ids)), 45 + newdata$x, "*") + 0.5
    },
    code = {
      w_pop <- inspect_defaults(
        fit_cross,
        data.frame(x = 1:5),
        "x",
        c(x = "degC"),
        threshold = 50,
        group_scope = "population_mean"
      )
      expect_equal(
        w_pop$group_scope[c("site", "batch")],
        list(site = "population_mean", batch = "population_mean")
      )
    }
  )
  expect_true(is.na(cap_pop$calls[[1]]$re_formula))
})

test_that("the grouped example states its prediction level and keeps a review", {
  skip_if_not_installed("ggplot2")
  w <- suppose_model_example("grouped")
  expect_equal(w$group_scope, list(site = "new_group"))
  expect_identical(w$sample_new_levels, "gaussian")
  expect_equal(w$provenance$divergences, 0)
  expect_lt(w$provenance$max_rhat, 1.01)
  expect_s3_class(plot_model_world(w), "ggplot")
  rec <- record_model_implication(
    elicitation_record(claim("New site check", "A")),
    w,
    claim("Unseen site uncertainty is wider than within-site SD.", "A"),
    position = "accept",
    reason = "Includes between-site variation.",
    challenge = "Measure a seventh site.",
    author = "A",
    reviewed = TRUE,
    scenario = 15L
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(rec, path)
  expect_equal(read_record(path), rec)
  expect_identical(
    world_inventory(rec$model_worlds[[1]])$group_scope,
    list(site = "new_group")
  )
  # Outcomes spread around their own site's mean by the within-site SD of 2.5.
  noise <- world_matrix(w, "future") - world_matrix(w, "expected")
  expect_equal(stats::sd(noise), 2.5, tolerance = 0.15)

  skip_if_no_app()
  intro <- world_panels(w)[["intro"]]
  expect_match(intro, "Prediction level: site = new_group", fixed = TRUE)
  expect_match(intro, "site = Unseen site (production site)", fixed = TRUE)
})

grouped_fit <- function(draws = 1000) {
  d <- data.frame(
    x = rep(1:5, 4),
    site = rep(paste0("s", 1:4), each = 5)
  )
  d$y <- d$x
  offsets <- c(3, -3, 1, -1)
  names(offsets) <- sprintf("r_site[s%d,Intercept]", 1:4)
  brms_fit_with_draws(
    y ~ x + (1 | site),
    d,
    cbind(
      b_Intercept = rep(0, draws),
      b_x = 1,
      sd_site__Intercept = 4,
      sigma = 1,
      t(offsets)[rep(1, draws), ],
      Intercept = 3
    )
  )
}

test_that("an experiment in a new group happens in one new group", {
  skip_if_not_installed("brms")
  fit <- grouped_fit()
  for (how in c("gaussian", "uncertainty")) {
    w <- inspect_defaults(
      fit,
      data.frame(x = 1:3, site = "new"),
      "x",
      c(x = "mm", site = "site"),
      threshold = 1,
      group_scope = "new_group",
      sample_new_levels = how,
      draws = 1000
    )
    expected <- world_matrix(w, "expected")
    noise <- world_matrix(w, "future") - expected
    # Groups differ by an SD of 4 (or the 4 fitted offsets); outcomes within a
    # group by 1. Two separately invented groups would leave a gap near 5.
    expect_equal(stats::sd(noise), 1, tolerance = 0.05)
    expect_equal(
      stats::sd(expected[, 1]),
      if (how == "gaussian") 4 else sqrt(mean(c(3, -3, 1, -1)^2)),
      tolerance = 0.1
    )
    expect_equal(expected[, 3] - expected[, 1], rep(2, 1000))
  }
})

test_that("each prediction level uses the group effects it names", {
  skip_if_not_installed("brms")
  fit <- grouped_fit()
  first <- function(scope, ...) {
    w <- inspect_defaults(
      fit,
      data.frame(x = 1:3, ...),
      "x",
      c(x = "mm", if (...length()) c(site = "site")),
      threshold = 1,
      group_scope = scope
    )
    unique(vapply(w$expected, `[[`, numeric(1), 1L))
  }
  expect_equal(first("observed_group", site = "s2"), -2)
  expect_equal(first("population_mean"), 1)
  # A label for a group the prediction ignores may be one the model never saw.
  expect_equal(first("population_mean", site = "elsewhere"), 1)
})

test_that("a column another term uses is still required", {
  skip_if_not_installed("brms")
  d <- data.frame(
    x = rep(1:5, 4),
    site = rep(c("a", "b"), 10),
    batch = rep(c("p", "q"), each = 10),
    z = rep(1:2, 10)
  )
  d$y <- d$x
  look <- function(formula, scenarios, units) {
    with_mock_brms_preds(
      epred_fn = function(model, scenarios, draw_ids) matrix(1, 60, 3),
      predict_fn = function(model, scenarios, draw_ids) matrix(1, 60, 3),
      code = inspect_defaults(
        make_mock_brmsfit(formula, d),
        scenarios,
        "x",
        units,
        threshold = 1,
        group_scope = "population_mean"
      )
    )
  }
  x_only <- data.frame(x = 1:3)
  # site has its own coefficient, so a prediction needs one.
  expect_error(
    look(y ~ x + site + (1 | site:batch), x_only, c(x = "mm")),
    "Missing: \"site\"",
    class = "suppose_scenarios"
  )
  # z only varies within the group effect that this level leaves out.
  expect_no_error(look(y ~ x + (1 + z | site), x_only, c(x = "mm")))
})

test_that("group terms keep their by variable, and mm() is refused", {
  skip_if_not_installed("brms")
  d <- data.frame(
    x = rep(1:5, 4),
    site = rep(paste0("s", 1:4), each = 5),
    arm = rep(c("a", "b"), each = 10),
    day = rep(c("d1", "d2"), 10)
  )
  d$y <- d$x
  captured <- with_mock_brms_preds(
    epred_fn = function(model, scenarios, draw_ids) matrix(1, 60, 3),
    predict_fn = function(model, scenarios, draw_ids) matrix(1, 60, 3),
    code = inspect_defaults(
      make_mock_brmsfit(y ~ x + (1 | gr(site, by = arm)) + (1 | day), d),
      data.frame(x = 1:3, site = "s1", arm = "a"),
      "x",
      c(x = "mm", site = "site", arm = "arm"),
      threshold = 1,
      group_scope = c(site = "observed_group", day = "population_mean")
    )
  )
  expect_identical(
    paste(deparse(captured$calls[[1]]$re_formula), collapse = " "),
    "~(1 | gr(site, by = arm))"
  )
  expect_error(
    inspect_defaults(
      make_mock_brmsfit(y ~ x + (1 | mm(site, day)), d),
      data.frame(x = 1:3),
      "x",
      c(x = "mm"),
      threshold = 1,
      group_scope = "population_mean"
    ),
    "Multi-membership",
    class = "suppose_unsupported"
  )
})

test_that("a trials() column survives when a group term using it is left out", {
  skip_if_not_installed("brms")
  d <- data.frame(
    x = rep(1:5, 4),
    n = rep(c(10L, 20L), 10),
    site = rep(paste0("s", 1:4), each = 5)
  )
  d$y <- d$x
  fit <- brms_fit_with_draws(
    y | trials(n) ~ x + (1 + n | site),
    d,
    cbind(b_Intercept = stats::qlogis(0.2), b_x = rep(0, 60), Intercept = 0),
    family = stats::binomial()
  )
  w <- inspect_defaults(
    fit,
    data.frame(x = 1:3, n = 50L),
    "x",
    c(x = "mm", n = "accounts"),
    threshold = 0.1,
    group_scope = "population_mean"
  )
  expect_equal(unique(unlist(w$expected)), 0.2)
  # Outcomes are proportions of the 50 trials supplied.
  expect_equal(unlist(w$future) * 50, round(unlist(w$future) * 50))
})
