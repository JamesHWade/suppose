test_that("regression form drafts survive native history without fitting", {
  skip_if_not_installed("ellmer")
  f <- regression_fixture(12)
  chat <- form_session(f$record)
  request <- "Prepare a temperature regression with duration added."
  id <- chat$session$begin(request)
  chat$session$tools(id)[[7]](
    request,
    "Inspect predictor effects",
    baseline = list(predictors = "temperature"),
    extended = list(predictors = c("temperature", "duration")),
    location = 54
  )
  expect_length(chat$published$drafts, 0)
  chat$session$finish(id, "Prepared the form.")
  draft <- chat$published$drafts$regression
  encoded <- encode_inquiry_history(
    f$record,
    NULL,
    chat$session$messages,
    forms = list(regression = draft)
  )
  restored <- decode_inquiry_history(encoded)
  expect_identical(restored$forms$regression$id, draft$id)
  expect_identical(
    restored$forms$regression$values$baseline$predictors,
    "temperature"
  )
  expect_identical(
    restored$forms$regression$values$extended$predictors,
    c("temperature", "duration")
  )
  expect_length(restored$record$regressions, 0)
})

test_that("regression drafting clearly requests missing predictor measurements", {
  skip_if_not_installed("ellmer")
  chat <- form_session(suppose_example())
  id <- chat$session$begin("Prepare a regression.")
  expect_snapshot(
    error = TRUE,
    chat$session$tools(id)[[7]]("Prepare a regression.", "Review a model")
  )
  expect_length(chat$published$drafts, 0)
})

test_that("reopening uses the latest reviewed model settings rather than generic priors", {
  f <- regression_fixture(12)
  spec <- regression_test_prior(f)
  result <- fit_regression(f$record, spec, TRUE, TRUE, draws = 200)
  x <- record_regression(
    f$record,
    result,
    "extended",
    "Reviewer",
    "Keep this model for comparison",
    TRUE
  )
  restored <- decode_inquiry_history(encode_inquiry_history(
    x,
    NULL,
    list()
  ))$record
  defaults <- regression_form_defaults(restored)
  expect_identical(defaults$baseline$predictors, "temperature")
  expect_identical(defaults$extended$predictors, c("temperature", "duration"))
  expect_equal(defaults$effect_sd, 20)
  expect_equal(defaults$noise_sd, 3)
  expect_equal(defaults$location, 54)
})

test_that("a reviewed model of any shape is restored whole", {
  f <- regression_fixture(24)
  both <- regression_model(c("temperature", "duration"))
  curved <- regression_model(
    "temperature",
    derived = feature_log("duration", "Diminishing returns with time")
  )
  for (model in list(both, curved)) {
    spec <- regression_prior(
      f$record,
      f$design$id,
      baseline = model,
      location = 54,
      intercept_sd = 10,
      effect_sd = 20,
      noise_sd = 3
    )
    x <- record_regression(
      f$record,
      fit_regression(f$record, spec, TRUE, TRUE, draws = 200),
      "baseline",
      "Reviewer",
      "Keep this model",
      TRUE
    )
    defaults <- regression_form_defaults(x)
    expect_null(defaults$extended)
    again <- regression_form_preview(x, defaults)
    expect_identical(again$models, spec$models)
    expect_identical(again$priors, spec$priors)
  }
})

test_that("a draft saved before derived features keeps its models and settings", {
  f <- regression_fixture(12)
  models <- function(spec) lapply(spec$models, `[[`, "model_terms")
  reopen <- function(predictors) {
    draft <- seal(
      list(
        form = "regression",
        base_id = proposal_basis_id(f$record),
        values = list(
          design_id = f$design$id,
          predictors = predictors,
          location = 57,
          intercept_sd = 8,
          effect_sd = 6,
          noise_sd = 4,
          noise_shape = 5
        )
      ),
      "suppose_form_draft"
    )
    encoded <- encode_inquiry_history(
      f$record,
      NULL,
      list(),
      forms = list(regression = draft)
    )
    spec <- NULL
    shiny::testServer(
      function(input, output, session) {
        controller <- regression_server(
          "r",
          shiny::reactiveVal(f$record),
          function() NULL
        )
      },
      {
        controller$restore(decode_inquiry_history(encoded)$forms$regression)
        session$flushReact()
        spec <<- controller$prior()$spec
        # The browser reports back the controls it was sent. Nothing changed, so
        # the draft can be fitted.
        replay_controls(session, controller$prior()$values)
        session$setInputs(
          `r-independent` = TRUE,
          `r-ppc_draws` = 200,
          `r-fit` = 1
        )
        expect_match(controller$status(), "Fits and checks are ready")
      }
    )
    spec
  }

  both <- reopen(c("temperature", "duration"))
  expect_identical(
    models(both),
    list("temperature", c("temperature", "duration"))
  )
  expect_equal(
    both$settings[c("location", "intercept_sd", "effect_sd", "noise_shape")],
    list(location = 57, intercept_sd = 8, effect_sd = 6, noise_shape = 5)
  )
  expect_identical(models(reopen("duration")), list("duration"))
})
