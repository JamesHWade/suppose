# The form holds one baseline predictor and at most one to add. A model written
# in R can say more than that, and showing part of it would be another model.
regression_form_holds <- function(spec) {
  models <- regression_spec_models(spec)
  predictors <- lapply(models, `[[`, "predictors")
  !any(lengths(lapply(models, `[[`, "derived"))) &&
    identical(lengths(predictors), seq_along(models)) &&
    all(predictors[[1]] %in% unlist(utils::tail(predictors, 1)))
}

regression_form_previous <- function(record, design_id) {
  previous <- Filter(
    function(e) identical(e$result$spec$design_id, design_id),
    record$regressions
  )
  if (length(previous)) utils::tail(previous, 1)[[1]]$result$spec
}

regression_form_defaults <- function(record) {
  if (!length(record$predictors)) {
    abort_suppose(
      "Attach predictor measurements in Fit and compare models before preparing a regression.",
      "incomplete"
    )
  }
  d <- utils::tail(record$predictors, 1)[[1]]
  spec <- regression_form_previous(record, d$id)
  if (!is.null(spec) && regression_form_holds(spec)) {
    return(c(
      list(
        design_id = d$id,
        predictors = unique(unlist(
          lapply(regression_spec_models(spec), `[[`, "predictors"),
          use.names = FALSE
        ))
      ),
      spec$settings[c(
        "location",
        "intercept_sd",
        "effect_sd",
        "noise_sd",
        "noise_shape"
      )]
    ))
  }
  p <- utils::tail(record$revisions, 1)[[1]]$candidate
  list(
    design_id = d$id,
    predictors = names(d$units)[1],
    location = if (is.null(p)) 0 else mean(p$means),
    intercept_sd = if (is.null(p)) 10 else max(1, sqrt(mean(p$mean_sd^2))),
    effect_sd = if (is.null(p)) 5 else max(1, sqrt(mean(p$mean_sd^2))),
    noise_sd = if (is.null(p)) 5 else max(1, sqrt(mean(p$batch_sd^2))),
    noise_shape = 3
  )
}

# The form holds a baseline predictor and optionally one to add, in that order.
regression_form_preview <- function(record, values) {
  predictors <- values$predictors
  check_strings(predictors, "predictors")
  if (!length(predictors) || length(predictors) > 2L) {
    abort_suppose(
      "Choose one baseline predictor and at most one to add for comparison."
    )
  }
  do.call(
    regression_prior,
    c(
      list(
        x = record,
        baseline = regression_model(predictors[1]),
        extended = if (length(predictors) == 2L) regression_model(predictors)
      ),
      values[setdiff(names(values), "predictors")]
    )
  )
}

regression_form_tool <- function(id, guard, state, receipt) {
  ellmer::tool(
    function(
      source_quote,
      reason,
      design_id = NULL,
      predictors = NULL,
      location = NULL,
      intercept_sd = NULL,
      effect_sd = NULL,
      noise_sd = NULL,
      noise_shape = NULL
    ) {
      guard(id)
      values <- Filter(
        Negate(is.null),
        list(
          design_id = design_id,
          predictors = predictors,
          location = location,
          intercept_sd = intercept_sd,
          effect_sd = effect_sd,
          noise_sd = noise_sd,
          noise_shape = noise_shape
        )
      )
      result <- stage_workbench_form(
        state,
        "regression",
        values,
        source_quote,
        reason
      )
      receipt(
        "draft_regression",
        list(values = values, source_quote = source_quote, reason = reason),
        result
      )
    },
    "Fill the Bayesian regression form and prepare prior predictions. Use the retained predictor dataset; choose one baseline predictor or two names in baseline/added order. Omitted settings preserve existing controls or use labeled starting values based on an existing prior, never realized outcomes. This is a new normal/inverse-gamma model with unknown common noise, not a conversion of the earlier fixed-noise model. The user reviews priors and confirms independence before fitting, then reviews predictive checks and exact LOO comparison before retaining. This tool neither fits nor retains anything. Do not infer independence or claim computation has occurred.",
    arguments = list(
      source_quote = ellmer::type_string("Exact user request."),
      reason = ellmer::type_string(
        "Scientific reason to examine this regression."
      ),
      design_id = ellmer::type_string(required = FALSE),
      predictors = ellmer::type_array(ellmer::type_string(), required = FALSE),
      location = ellmer::type_number(
        "Prior outcome mean at predictor reference values.",
        required = FALSE
      ),
      intercept_sd = ellmer::type_number(
        "Positive marginal prior SD for the reference mean.",
        required = FALSE
      ),
      effect_sd = ellmer::type_number(
        "Positive marginal coefficient SD per meaningful change, not per raw unit. All effect means are zero. Inspect the returned prior_changes: if they largely exclude the user's plausible useful change, flag the conflict and revise the suggested scale rather than claiming the data will fix it.",
        required = FALSE
      ),
      noise_sd = ellmer::type_number(
        "Positive square root of prior expected measurement variance.",
        required = FALSE
      ),
      noise_shape = ellmer::type_number(
        "Inverse-gamma shape greater than 2; default 3.",
        required = FALSE
      )
    ),
    name = "draft_regression",
    annotations = inquiry_draft_annotations()
  )
}
