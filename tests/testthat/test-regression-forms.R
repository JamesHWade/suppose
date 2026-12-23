test_that("regression form drafts survive native history without fitting", {
  skip_if_not_installed("ellmer")
  f <- regression_fixture(12)
  chat <- form_session(f$record)
  request <- "Prepare a temperature regression with duration added."
  id <- chat$session$begin(request)
  chat$session$tools(id)[[7]](
    request,
    "Inspect predictor effects",
    predictors = c("temperature", "duration"),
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
    restored$forms$regression$values$predictors,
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
  expect_identical(defaults$predictors, c("temperature", "duration"))
  expect_equal(defaults$effect_sd, 20)
  expect_equal(defaults$noise_sd, 3)
  expect_equal(defaults$location, 54)
})

test_that("a reviewed model the form cannot show is not restored as another one", {
  f <- regression_fixture(24)
  review <- function(record, baseline, extended = NULL) {
    spec <- regression_prior(
      record,
      f$design$id,
      baseline = baseline,
      extended = extended,
      location = 54,
      intercept_sd = 10,
      effect_sd = 20,
      noise_sd = 3
    )
    record_regression(
      record,
      fit_regression(record, spec, TRUE, TRUE, draws = 200),
      "baseline",
      "Reviewer",
      "Keep this model",
      TRUE
    )
  }
  both <- regression_model(c("temperature", "duration"))
  curved <- regression_model(
    "temperature",
    derived = feature_log("duration", "Diminishing returns with time")
  )
  start <- regression_form_defaults(f$record)
  notice <- function(record) {
    shown <- NULL
    shiny::testServer(
      function(input, output, session) {
        regression_server("r", shiny::reactiveVal(record), function() NULL)
      },
      shown <<- output[["r-model_selection"]]$html
    )
    as.character(shown)
  }
  for (model in list(both, curved)) {
    x <- review(f$record, model)
    expect_identical(regression_form_defaults(x), start)
    expect_match(notice(x), "cannot show")
  }

  # One it can show, reviewed later, is restored as before.
  x <- review(x, regression_model("duration"), both)
  expect_identical(
    regression_form_defaults(x)$predictors,
    c("duration", "temperature")
  )
  expect_equal(regression_form_defaults(x)$location, 54)
  expect_no_match(notice(x), "cannot show")
})
