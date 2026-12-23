interacting_coating_fixture <- function(n = 36L, seed = 202L) {
  withr::local_seed(seed)
  x <- suppose_example()
  temperature <- rep(c(140, 150, 160), length.out = n)
  duration <- rep(rep(c(40, 60, 80), each = 3), length.out = n)
  humidity <- round(stats::runif(n, 25, 65), 1)
  z_t <- (temperature - 150) / 10
  z_d <- (duration - 60) / 20
  y <- 55 +
    4 * z_t +
    5 * z_d +
    12 * z_t * z_d -
    8 * z_t^2 +
    stats::rnorm(n, 0, 1.0)
  rows <- data.frame(
    observation_id = paste0("ic", seq_len(n)),
    condition = as.character(temperature),
    outcome = y,
    batch = paste0("icb", seq_len(n)),
    specimen = paste0("ics", seq_len(n)),
    observed_at = "unknown"
  )
  o <- import_observations(
    rows,
    "synthetic:interacting-coating",
    "Invented independent preparations",
    "Synthetic analyst",
    "MPa",
    "update",
    "explored"
  )
  x <- record_observations(
    x,
    o,
    "Interacting and curved synthetic coating data"
  )
  data <- data.frame(
    observation_id = rows$observation_id,
    temperature = temperature,
    duration = duration,
    humidity = humidity
  )
  predictors <- regression_predictors(
    x,
    x$observations[[1]]$id,
    data,
    c(temperature = "degC", duration = "minutes", humidity = "pct"),
    "synthetic:interacting-covariates",
    "Synthetic analyst"
  )
  x <- record_predictors(x, predictors)
  list(record = x, design = predictors, rows = rows, data = data)
}

test_that("regression_ppc flags omitted curvature and pairwise interactions and clears when modeled", {
  f <- interacting_coating_fixture(36, seed = 202L)
  base <- regression_model(c("temperature", "duration"))
  ext <- regression_model(
    c("temperature", "duration"),
    derived = list(
      feature_interaction(
        "temperature",
        "duration",
        "Cure rate may couple temperature and duration"
      ),
      feature_quadratic(
        "temperature",
        "Over-curing may reduce strength at high temperature"
      )
    )
  )
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = base,
    extended = ext,
    location = 55,
    intercept_sd = 10,
    effect_sd = 15,
    derived_sd = 12,
    noise_sd = 2
  )
  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 400, seed = 19)
  find_check <- function(fit_entry, stat) {
    Filter(function(c) identical(c$statistic, stat), fit_entry$checks)[[1]]
  }
  base_inter <- find_check(
    fit$fits[[1]],
    "residual_interaction_temperature:duration"
  )
  base_curv <- find_check(fit$fits[[1]], "residual_curvature_temperature")
  ext_inter <- find_check(
    fit$fits[[2]],
    "residual_interaction_temperature:duration"
  )
  ext_curv <- find_check(fit$fits[[2]], "residual_curvature_temperature")

  expect_identical(base_inter$status, "review_mismatch")
  expect_identical(base_curv$status, "review_mismatch")
  expect_identical(ext_inter$status, "not_flagged")
  expect_identical(ext_curv$status, "not_flagged")
  expect_gt(fit$comparison$extended_minus_baseline, 40)
})

test_that("each pair of predictors keeps its own interaction check", {
  n <- 24
  f <- regression_fixture(n)
  # Joined with an underscore, a:b_c and a_b:c would have the same name.
  data <- withr::with_seed(5, {
    data.frame(
      observation_id = f$data$observation_id,
      a = stats::rnorm(n),
      b_c = stats::rnorm(n),
      a_b = stats::rnorm(n),
      c = stats::rnorm(n)
    )
  })
  x <- f$record
  x$predictors <- NULL
  design <- regression_predictors(
    x,
    x$observations[[1]]$id,
    data,
    c(a = "mm", b_c = "mm", a_b = "mm", c = "mm"),
    "synthetic:names",
    "Synthetic analyst"
  )
  x <- record_predictors(x, design)
  spec <- regression_prior(
    x,
    design$id,
    baseline = regression_model("a"),
    location = 54,
    intercept_sd = 10,
    effect_sd = 20,
    noise_sd = 3
  )
  fit <- fit_regression(x, spec, TRUE, TRUE, draws = 200)
  checks <- vapply(fit$fits[[1]]$checks, `[[`, character(1), "statistic")
  expect_length(grep("^residual_interaction_", checks), choose(4, 2))
})

test_that("plot_regression disagreement view handles 1D, 2D, and 3-5D held-constant captions", {
  skip_if_not_installed("ggplot2")
  f <- interacting_coating_fixture(36, seed = 202L)
  base <- regression_model(c("temperature", "duration", "humidity"))
  ext <- regression_model(
    c("temperature", "duration", "humidity"),
    derived = list(
      feature_interaction(
        "temperature",
        "duration",
        "Temperature-duration coupling"
      ),
      feature_quadratic("temperature", "Thermal optimum")
    )
  )
  spec <- regression_prior(
    f$record,
    f$design$id,
    baseline = base,
    extended = ext,
    location = 55,
    effect_sd = 15,
    noise_sd = 2
  )
  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200, seed = 5)

  # Default focal selects the interacting pair and captions held-constant humidity.
  p2d <- plot_regression(fit, view = "disagreement")
  expect_s3_class(p2d, "ggplot")
  expect_match(p2d$labels$x, "temperature")
  expect_match(p2d$labels$y, "duration")
  expect_match(
    p2d$labels$caption,
    "Held constant at reference values: humidity"
  )
  expect_match(p2d$labels$caption, "true\\s+mechanism")

  # Caller can select 1 focal predictor; remaining 2 predictors are captioned.
  p1d <- plot_regression(fit, view = "disagreement", focal = "temperature")
  expect_s3_class(p1d, "ggplot")
  expect_match(p1d$labels$x, "temperature")
  expect_match(p1d$labels$caption, "duration =")
  expect_match(p1d$labels$caption, "humidity =")

  # Invalid focal rejected cleanly.
  expect_error(
    plot_regression(fit, view = "disagreement", focal = "unknown"),
    class = "suppose_error"
  )
  expect_error(
    plot_regression(
      fit,
      view = "disagreement",
      focal = c("temperature", "duration", "humidity")
    ),
    class = "suppose_error"
  )

  # All views render to PNG cleanly for 3+ predictors.
  for (v in c(
    "prediction",
    "residuals",
    "checks",
    "comparison",
    "disagreement"
  )) {
    p <- plot_regression(fit, v)
    path <- withr::local_tempfile(fileext = ".png")
    ggplot2::ggsave(path, p, width = 8, height = 7, dpi = 70)
    expect_gt(file.info(path)$size, 1000)
  }
})

test_that("exploratory search history tracks per-evidence counts and warns on repeated LOO", {
  skip_if_not_installed("ggplot2")
  f <- interacting_coating_fixture(36, seed = 202L)
  spec1 <- regression_prior(
    f$record,
    f$design$id,
    baseline = regression_model("temperature"),
    location = 55,
    effect_sd = 15,
    noise_sd = 3
  )
  fit1 <- fit_regression(f$record, spec1, TRUE, TRUE, draws = 200, seed = 1)
  expect_false(fit1$search_history$repeated_search)
  expect_null(fit1$search_history$warning)
  rec1 <- record_regression(
    f$record,
    fit1,
    "neither",
    "Reviewer",
    "Temperature alone misses duration and curvature",
    TRUE
  )

  spec2 <- regression_prior(
    rec1,
    f$design$id,
    baseline = regression_model(c("temperature", "duration")),
    extended = regression_model(
      c("temperature", "duration"),
      derived = list(
        feature_interaction("temperature", "duration", "Coupling"),
        feature_quadratic("temperature", "Curvature")
      )
    ),
    location = 55,
    effect_sd = 15,
    noise_sd = 3
  )
  fit2 <- fit_regression(rec1, spec2, TRUE, TRUE, draws = 200, seed = 1)
  expect_true(fit2$search_history$repeated_search)
  expect_equal(fit2$search_history$reviews, 2L)
  expect_equal(fit2$search_history$models_fitted, 3L)
  expect_equal(fit2$search_history$comparisons, 1L)
  expect_match(fit2$search_history$warning, "selection bias")
  expect_match(fit2$search_history$warning, "discovered mechanism")

  p <- plot_regression(fit2, "comparison")
  expect_match(p$labels$caption, "selection bias")

  rec2 <- record_regression(
    rec1,
    fit2,
    "extended",
    "Reviewer",
    "Retained exploratory interaction + curvature comparison",
    TRUE
  )
  inv <- regression_inventory(rec2)
  expect_true(inv[[2]]$search_history$repeated_search)
  expect_equal(inv[[2]]$search_history$reviews, 2L)
  summary <- record_summary(rec2)
  expect_equal(
    summary$regression_search_history[[f$design$evidence_id]]$reviews,
    2L
  )
  details_html <- as.character(regression_result_details(fit2))
  expect_match(details_html, "selection bias")
})

test_that("interacting coating workflow runs end-to-end through draft_regression, testServer, plots, and JSON", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  f <- interacting_coating_fixture(36, seed = 202L)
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
        `r-location` = 55,
        `r-intercept_sd` = 10,
        `r-effect_sd` = 15,
        `r-noise_sd` = 3,
        `r-noise_shape` = 3
      )
      chat <- form_session(f$record, list(regression = controller$form_state()))
      request <- "Compare additive temperature + duration against adding a temperature-by-duration interaction and quadratic temperature curvature."
      id <- chat$session$begin(request)
      tool <- Filter(
        function(t) identical(t@name, "draft_regression"),
        chat$session$tools(id)
      )[[1]]
      # Invalid rationale fails early.
      expect_error(
        tool(
          request,
          "Missing rationale test",
          baseline = list(predictors = c("temperature", "duration")),
          extended = list(
            predictors = c("temperature", "duration"),
            derived = list(list(
              kind = "interaction",
              predictors = c("temperature", "duration"),
              rationale = ""
            ))
          )
        ),
        class = "suppose_error"
      )
      # Valid structured derived-feature draft stages cleanly.
      tool(
        request,
        "Test interaction and thermal curvature",
        baseline = list(predictors = c("temperature", "duration")),
        extended = list(
          predictors = c("temperature", "duration"),
          derived = list(
            list(
              kind = "interaction",
              predictors = c("temperature", "duration"),
              rationale = "Thermal curing kinetics may depend on duration"
            ),
            list(
              kind = "quadratic",
              predictors = "temperature",
              rationale = "Over-curing may reduce strength at high temperature"
            )
          )
        ),
        derived_sd = 10
      )
      expect_length(chat$published$drafts, 0)
      chat$session$finish(id, "Prepared interaction and curvature comparison.")
      d <- chat$published$drafts$regression
      expect_s3_class(d, "suppose_form_draft")
      draft(d)
      session$flushReact()
      expect_s3_class(controller$prior()$spec, "suppose_regression_spec")
      expect_equal(controller$prior()$spec$settings$derived_sd, 10)
      expect_length(controller$prior()$spec$models[[2]]$derived, 2L)

      # Fit and retain inside testServer.
      session$setInputs(
        `r-location` = 55L,
        `r-noise_shape` = 3L,
        `r-independent` = TRUE,
        `r-fit` = 1
      )
      res <- controller$result()
      expect_s3_class(res, "suppose_regression")
      expect_gt(res$comparison$extended_minus_baseline, 40)

      # Disagreement plot renders cleanly from fitted result.
      p <- plot_regression(res, "disagreement")
      expect_s3_class(p, "ggplot")

      session$setInputs(
        `r-choice` = "extended",
        `r-reason` = "Interaction and curvature remove residual mismatch in synthetic data",
        `r-retain` = 1
      )
      expect_length(current()$regressions, 1L)

      # Portable JSON round-trip preserves full derived-feature provenance.
      path <- withr::local_tempfile(fileext = ".json")
      write_record(current(), path)
      reopened <- read_record(path)
      expect_identical(json_data(reopened), json_data(current()))
      expect_length(
        reopened$regressions[[1]]$result$spec$models[[2]]$derived,
        2L
      )
    }
  )
})

test_that("manual derived-feature builder works in regression_server", {
  skip_if_no_app()
  f <- interacting_coating_fixture(36, seed = 202L)
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(f$record)
      controller <- regression_server("r", current, function() NULL)
    },
    {
      session$setInputs(
        `r-design_id` = f$design$id,
        `r-baseline` = c("temperature", "duration"),
        `r-added` = "",
        `r-location` = 55,
        `r-intercept_sd` = 10,
        `r-effect_sd` = 15,
        `r-noise_sd` = 3,
        `r-noise_shape` = 3,
        `r-derived_target` = "extended",
        `r-derived_kind` = "interaction",
        `r-derived_x` = "temperature",
        `r-derived_y` = "duration",
        `r-derived_rationale` = "Coupled cure mechanism",
        `r-add_derived` = 1
      )
      expect_match(controller$status(), "temperature:duration")
      session$setInputs(`r-preview` = 1)
      expect_s3_class(controller$prior()$spec, "suppose_regression_spec")
      expect_length(controller$prior()$spec$models[[2]]$derived, 1L)
      session$setInputs(`r-clear_derived` = 1)
      expect_null(controller$prior())
    }
  )
})

# A browser sends each filled control back to the server. testServer() does not,
# so these tests send what the drawer asked the browser to show.
replay_controls <- function(session, values) {
  controls <- regression_model_controls(values$baseline, values$extended)
  none_is_null <- function(x) if (length(x)) x
  session$setInputs(
    `r-baseline` = none_is_null(controls$baseline),
    `r-added` = none_is_null(controls$added),
    `r-left_out` = none_is_null(controls$left_out),
    `r-only_drops` = regression_only_drops(values$baseline, values$extended),
    `r-derived_sd` = values$derived_sd %||% NA_real_,
    `r-location` = values$location,
    `r-intercept_sd` = values$intercept_sd,
    `r-effect_sd` = values$effect_sd,
    `r-noise_sd` = values$noise_sd,
    `r-noise_shape` = values$noise_shape
  )
}

regression_drawer <- function(record) {
  function(input, output, session) {
    current <- shiny::reactiveVal(record)
    draft <- shiny::reactiveVal(NULL)
    controller <- regression_server(
      "r",
      current,
      function() NULL,
      draft = draft
    )
  }
}

draft_regression_values <- function(record, form_state, ...) {
  chat <- form_session(record, list(regression = form_state))
  request <- "Compare these two regression models."
  id <- chat$session$begin(request)
  tool <- Filter(
    function(t) identical(t@name, "draft_regression"),
    chat$session$tools(id)
  )[[1]]
  tool(request, "Compare functional forms", ...)
  chat$session$finish(id, "Prepared.")
  chat$published$drafts$regression
}

test_that("a drafted model that replaces a predictor survives the controls it fills", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  f <- interacting_coating_fixture(36)
  shiny::testServer(regression_drawer(f$record), {
    session$setInputs(`r-design_id` = f$design$id)
    draft(draft_regression_values(
      f$record,
      controller$form_state(),
      # Listed in another order than the baseline.
      baseline = list(predictors = c("temperature", "duration")),
      extended = list(
        predictors = c("humidity", "temperature"),
        derived = list(list(
          kind = "log",
          predictors = "duration",
          rationale = "Diminishing return with longer cure"
        ))
      ),
      location = 55
    ))
    session$flushReact()
    drafted <- controller$prior()$values
    replay_controls(session, drafted)
    expect_identical(
      controller$form_state()$version,
      regression_form_version(drafted)
    )
    session$setInputs(`r-independent` = TRUE, `r-fit` = 1)
    spec <- controller$result()$spec
    expect_identical(spec$comparison_type, "non_nested")
    expect_setequal(
      spec$models[[2]]$model_terms,
      c("temperature", "humidity", "log(duration)")
    )
  })
})

test_that("a model can use only derived features", {
  skip_if_no_app()
  f <- interacting_coating_fixture(36)
  shiny::testServer(regression_drawer(f$record), {
    session$setInputs(
      `r-design_id` = f$design$id,
      `r-baseline` = "duration",
      `r-derived_target` = "baseline",
      `r-derived_kind` = "log",
      `r-derived_x` = "duration",
      `r-derived_rationale` = "Diminishing return",
      `r-add_derived` = 1
    )
    # A browser reports an emptied select as NULL; no default may refill it.
    session$setInputs(`r-baseline` = NULL)
    session$setInputs(`r-preview` = 1)
    spec <- controller$prior()$spec
    expect_identical(spec$models[[1]]$model_terms, "log(duration)")
    expect_length(spec$models, 1L)
  })
})

test_that("a person can leave a baseline predictor out of the extended model", {
  skip_if_no_app()
  f <- interacting_coating_fixture(36)
  shiny::testServer(regression_drawer(f$record), {
    session$setInputs(
      `r-design_id` = f$design$id,
      `r-baseline` = c("temperature", "duration"),
      `r-left_out` = "duration",
      `r-derived_target` = "extended",
      `r-derived_kind` = "log",
      `r-derived_x` = "duration",
      `r-derived_rationale` = "Diminishing return",
      `r-add_derived` = 1,
      `r-preview` = 1
    )
    expect_identical(
      controller$prior()$spec$models[[2]]$model_terms,
      c("temperature", "log(duration)")
    )
    expect_match(
      as.character(output$`r-model_summary`$html),
      "temperature + log(duration)",
      fixed = TRUE
    )
  })
})

test_that("any two models can be described by the drawer's controls", {
  pairs <- list(
    list(c("a", "b"), c("a", "b", "c")),
    list(c("a", "b"), c("a", "c")),
    list(c("a", "b"), "c"),
    list(character(), "a"),
    list("a", character())
  )
  for (p in pairs) {
    controls <- regression_model_controls(
      list(predictors = p[[1]]),
      list(predictors = p[[2]])
    )
    rebuilt <- union(
      setdiff(controls$baseline, controls$left_out),
      controls$added
    )
    expect_setequal(rebuilt, p[[2]])
  }
})

test_that("continuing a regression keeps a chosen log reference and recomputes a default one", {
  f <- interacting_coating_fixture(36)
  reference <- function(ref) {
    spec <- regression_prior(
      f$record,
      f$design$id,
      regression_model(derived = feature_log("duration", "Saturation", ref))
    )
    fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200)
    x <- record_regression(f$record, fit, "baseline", "Reviewer", "Keep", TRUE)
    regression_form_defaults(x)$baseline$derived[[1]]$ref
  }
  expect_equal(reference(50), 50)
  expect_null(reference(NULL))
})

test_that("a described derived feature is refused with the reason", {
  describe <- function(...) as_derived_feature(list(..., rationale = "Why"))
  expect_error(
    describe(kind = "interaction", predictors = "a"),
    "takes 2 predictor names, not 1",
    class = "suppose_feature"
  )
  expect_error(
    describe(kind = "sqrt", predictors = "a", ref = 3),
    "Only `feature_log()` takes a reference value",
    fixed = TRUE,
    class = "suppose_feature"
  )
  expect_error(
    describe(kind = "cubic", predictors = "a"),
    "Unsupported derived feature kind",
    class = "suppose_feature"
  )
})

test_that("a model specification sent over MCP keeps its nested lists", {
  skip_if_not_installed("ellmer")
  f <- interacting_coating_fixture(36)
  chat <- form_session(f$record, list())
  id <- chat$session$begin("Compare models.")
  tool <- Filter(
    function(t) identical(t@name, "draft_regression"),
    chat$session$tools(id)
  )[[1]]
  sent <- jsonlite::fromJSON(
    '{"baseline": {"predictors": ["temperature"], "derived": []},
      "extended": {"predictors": ["temperature", "duration"], "derived": [
        {"kind": "interaction", "predictors": ["temperature", "duration"],
         "rationale": "Coupled cure"}]},
      "derived_sd": 4}',
    simplifyVector = FALSE
  )
  received <- host_tool_arguments(tool, sent)
  expect_identical(received$baseline$predictors, "temperature")
  expect_identical(
    received$extended$derived[[1]]$predictors,
    c("temperature", "duration")
  )
  expect_identical(
    as_regression_model_from_form(received$extended)$model_terms,
    c("temperature", "duration", "temperature:duration")
  )
})

test_that("a residual pattern weaker than noise is not reported as an omitted effect", {
  n <- 40L
  z <- rep(c(-1, 0, 1, 0), length.out = n)
  design <- cbind(1, z)
  # Noise with every trace of curvature in z removed.
  noise <- withr::with_seed(1, stats::rnorm(n))
  y <- 5 + z + stats::lm.fit(cbind(1, z, z^2), noise)$residuals
  prior <- list(mean = c(0, 0), v_diagonal = c(9, 9), shape = 3, rate = 2)
  checks <- function(y) {
    fit <- regression_posterior(design, y, prior)
    found <- regression_ppc(
      list(y = y, predictors = list(z = z)),
      design,
      fit,
      1000,
      1
    )
    stats::setNames(found, vapply(found, `[[`, character(1), "statistic"))
  }
  weaker <- checks(y)$residual_curvature_z
  expect_gt(weaker$tail_area, 0.975)
  expect_identical(weaker$status, "not_flagged")
  expect_identical(
    checks(y + 3 * z^2)$residual_curvature_z$status,
    "review_mismatch"
  )
})

test_that("plot captions and subtitles wrap to the page", {
  skip_if_not_installed("ggplot2")
  f <- interacting_coating_fixture(36)
  spec <- regression_prior(
    f$record,
    f$design$id,
    regression_model(c("temperature", "duration", "humidity")),
    regression_model(
      c("temperature", "duration", "humidity"),
      feature_interaction("temperature", "duration", "Coupled cure")
    ),
    location = 55
  )
  fit <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200)
  labels <- plot_regression(fit, "disagreement")$labels
  longest <- function(text) max(nchar(strsplit(text, "\n")[[1]]))
  expect_lte(longest(labels$caption), 100)
  expect_lte(longest(labels$subtitle), 80)
})

test_that("a focal predictor chosen for an earlier fit does not break the next plot", {
  skip_if_no_app()
  skip_if_not_installed("ggplot2")
  f <- interacting_coating_fixture(36)
  shiny::testServer(regression_drawer(f$record), {
    session$setInputs(
      `r-design_id` = f$design$id,
      `r-disagreement_focal` = "humidity",
      `r-baseline` = "temperature",
      `r-added` = "duration",
      `r-location` = 55,
      `r-preview` = 1,
      `r-independent` = TRUE,
      `r-fit` = 1
    )
    expect_s3_class(controller$result(), "suppose_regression")
    expect_no_error(output$`r-disagreement_plot`)
  })
})

test_that("a comparison that only drops a derived feature survives the drawer", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  f <- interacting_coating_fixture(36)
  shiny::testServer(regression_drawer(f$record), {
    session$setInputs(`r-design_id` = f$design$id)
    draft(draft_regression_values(
      f$record,
      controller$form_state(),
      baseline = list(
        predictors = "temperature",
        derived = list(list(
          kind = "quadratic",
          predictors = "temperature",
          rationale = "Thermal peak"
        ))
      ),
      extended = list(predictors = "temperature"),
      location = 55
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
    expect_identical(fitted[[2]]$model_terms, "temperature")
  })
})

test_that("a person chooses whether to compare with a plainer model", {
  skip_if_no_app()
  f <- interacting_coating_fixture(36)
  shiny::testServer(regression_drawer(f$record), {
    extended <- function() controller$form_state()$values$extended
    session$setInputs(
      `r-design_id` = f$design$id,
      `r-baseline` = "temperature"
    )
    expect_null(output$`r-drop_control`)
    session$setInputs(
      `r-derived_target` = "baseline",
      `r-derived_kind` = "quadratic",
      `r-derived_x` = "temperature",
      `r-derived_rationale` = "Thermal peak",
      `r-add_derived` = 1
    )
    expect_match(as.character(output$`r-drop_control`$html), "only_drops")
    expect_null(extended())
    session$setInputs(`r-only_drops` = TRUE)
    expect_identical(extended()$predictors, "temperature")
    expect_length(extended()$derived, 0L)
    # With nothing left to drop, the choice no longer means anything.
    session$setInputs(`r-clear_derived` = 1)
    expect_null(extended())
  })
})

test_that("a plot holds a predictor where its features can be computed", {
  skip_if_not_installed("ggplot2")
  f <- interacting_coating_fixture(36)
  spec <- regression_prior(
    f$record,
    f$design$id,
    regression_model(c("temperature", "duration")),
    regression_model(
      c("temperature", "duration"),
      feature_log("duration", "Diminishing return")
    ),
    location = 55,
    centers = c(duration = 0)
  )
  fit <- fit_regression(f$record, spec, independent = TRUE, reviewed = TRUE)
  plot <- plot_regression(fit, "disagreement", focal = "temperature")
  # The stated value must be the one used: the middle of 40 to 80 minutes.
  expect_match(plot$labels$caption, "duration = 60 minutes", fixed = TRUE)
})
