derived_feature_to_form <- function(feature) {
  c(
    list(
      kind = feature$kind,
      predictors = unname(as.character(feature$predictors)),
      rationale = feature$rationale
    ),
    # A frozen default reference is computed again from the data, not carried
    # over as if someone had chosen it.
    if (!is.null(feature$ref) && !isTRUE(feature$ref_defaulted)) {
      list(ref = feature$ref)
    }
  )
}

regression_model_to_form <- function(model) {
  if (is.null(model)) {
    return(NULL)
  }
  list(
    predictors = unname(as.character(model$predictors %||% character())),
    derived = lapply(model$derived %||% list(), derived_feature_to_form),
    outcome_transform = outcome_transform_to_form(
      model$outcome_transform %||% "none"
    )
  )
}

# Drafts saved with a conversation before features could be derived name one
# ordered set of predictors: the baseline's, then the one to add.
regression_form_from_saved <- function(values) {
  if (
    !"predictors" %in% names(values) ||
      any(c("baseline", "extended") %in% names(values))
  ) {
    return(values)
  }
  predictors <- as.character(unlist(values$predictors))
  model <- function(names) list(predictors = names, derived = list())
  values$predictors <- NULL
  values["baseline"] <- list(model(utils::head(predictors, 1)))
  values["extended"] <- list(
    if (length(predictors) > 1L) model(predictors)
  )
  values
}

regression_form_defaults <- function(record) {
  if (!length(record$predictors)) {
    abort_suppose(
      "Attach predictor measurements in Fit and compare models before preparing a regression.",
      "incomplete"
    )
  }
  d <- utils::tail(record$predictors, 1)[[1]]
  previous <- Filter(
    function(e) identical(e$result$spec$design_id, d$id),
    record$regressions
  )
  if (length(previous)) {
    spec <- utils::tail(previous, 1)[[1]]$result$spec
    models <- regression_spec_models(spec)
    base_model <- models[[1]]
    ext_model <- if (length(models) >= 2L) models[[2]] else NULL
    return(list(
      design_id = d$id,
      baseline = regression_model_to_form(base_model),
      extended = regression_model_to_form(ext_model),
      location = spec$settings$location,
      intercept_sd = spec$settings$intercept_sd,
      effect_sd = spec$settings$effect_sd,
      derived_sd = if (isTRUE(spec$settings$derived_sd_suggested)) {
        NULL
      } else {
        spec$settings$derived_sd
      },
      noise_sd = spec$settings$noise_sd,
      noise_shape = spec$settings$noise_shape
    ))
  }
  p <- utils::tail(record$revisions, 1)[[1]]$candidate
  list(
    design_id = d$id,
    baseline = list(
      predictors = names(d$units)[1],
      derived = list(),
      outcome_transform = list(kind = "none")
    ),
    extended = NULL,
    location = if (is.null(p)) 0 else mean(p$means),
    intercept_sd = if (is.null(p)) 10 else max(1, sqrt(mean(p$mean_sd^2))),
    effect_sd = if (is.null(p)) 5 else max(1, sqrt(mean(p$mean_sd^2))),
    derived_sd = NULL,
    noise_sd = if (is.null(p)) 5 else max(1, sqrt(mean(p$batch_sd^2))),
    noise_shape = 3
  )
}

# Identifies what a form says. The order in which a draft or a control lists
# predictors and features does not change the model, so it does not count.
regression_form_version <- function(values) {
  unordered <- function(model) {
    if (is.null(model)) {
      return(NULL)
    }
    # A draft saved before outcomes could be transformed says nothing about it.
    # Bounds left out mean the default bounds.
    outcome <- model$outcome_transform %||% list(kind = "none")
    if (identical(outcome$kind, "box_cox_learned") && is.null(outcome$bounds)) {
      outcome <- outcome_transform_to_form(outcome$kind)
    }
    list(
      predictors = sort(as.character(model$predictors)),
      derived = sort(vapply(model$derived, object_id, character(1))),
      outcome_transform = outcome
    )
  }
  values["baseline"] <- list(unordered(values$baseline))
  values["extended"] <- list(unordered(values$extended))
  object_id(values)
}

regression_form_preview <- function(record, values) {
  baseline <- as_regression_model_from_form(values$baseline)
  extended <- if (is.null(values$extended)) {
    NULL
  } else {
    as_regression_model_from_form(values$extended)
  }
  regression_prior(
    x = record,
    design_id = values$design_id,
    baseline = baseline,
    extended = extended,
    location = values$location,
    intercept_sd = values$intercept_sd,
    effect_sd = values$effect_sd,
    derived_sd = values$derived_sd,
    noise_sd = values$noise_sd,
    noise_shape = values$noise_shape
  )
}

regression_derived_arg_type <- function() {
  ellmer::type_array(
    ellmer::type_object(
      "A reviewed deterministic derived feature computed from recorded predictors.",
      kind = ellmer::type_enum(
        c("interaction", "log", "quadratic", "arrhenius", "sqrt", "reciprocal"),
        "Derived feature family."
      ),
      predictors = ellmer::type_array(
        ellmer::type_string(),
        "One raw predictor name (or two distinct names for interaction)."
      ),
      rationale = ellmer::type_string(
        "Required scientific rationale for considering this derived feature."
      ),
      ref = ellmer::type_number(
        "Optional strictly positive reference value for log(x / ref).",
        required = FALSE
      )
    ),
    required = FALSE
  )
}

regression_outcome_transform_arg_type <- function() {
  ellmer::type_object(
    .description = "Optional outcome transform (requires strictly positive y > 0). Priors apply on the modeled scale.",
    kind = ellmer::type_enum(
      c("none", "log", "sqrt", "box_cox", "box_cox_learned"),
      "Outcome transform family."
    ),
    lambda = ellmer::type_number(
      "Required finite Box-Cox power when kind is 'box_cox'.",
      required = FALSE
    ),
    bounds = ellmer::type_array(
      ellmer::type_number(),
      "Optional length-2 search bounds for 'box_cox_learned' (default [-2, 2]).",
      required = FALSE
    ),
    .required = FALSE
  )
}

regression_model_arg_type <- function(description) {
  ellmer::type_object(
    .description = description,
    predictors = ellmer::type_array(
      ellmer::type_string(),
      "Raw measured predictor names included as linear main effects.",
      required = FALSE
    ),
    derived = regression_derived_arg_type(),
    outcome_transform = regression_outcome_transform_arg_type(),
    .required = FALSE
  )
}

regression_form_tool <- function(id, guard, state, receipt) {
  ellmer::tool(
    function(
      source_quote,
      reason,
      design_id = NULL,
      baseline = NULL,
      extended = NULL,
      clear_extended = FALSE,
      location = NULL,
      intercept_sd = NULL,
      effect_sd = NULL,
      derived_sd = NULL,
      noise_sd = NULL,
      noise_shape = NULL
    ) {
      guard(id)
      values <- Filter(
        Negate(is.null),
        list(
          design_id = design_id,
          baseline = if (!is.null(baseline)) {
            regression_model_to_form(as_regression_model_from_form(baseline))
          },
          extended = if (!is.null(extended)) {
            regression_model_to_form(as_regression_model_from_form(extended))
          },
          location = location,
          intercept_sd = intercept_sd,
          effect_sd = effect_sd,
          derived_sd = derived_sd,
          noise_sd = noise_sd,
          noise_shape = noise_shape
        )
      )
      if (isTRUE(clear_extended)) {
        values["extended"] <- list(NULL)
      }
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
    paste(
      "Fill the Bayesian regression form and prepare prior predictions.",
      "Use the retained predictor dataset (1-5 numeric predictors) and supply symmetric baseline and optional extended model specifications with linear predictors and optional reviewed derived features (interaction, log, quadratic, arrhenius, sqrt, reciprocal), up to 8 non-intercept terms per model.",
      "Every derived feature requires a scientific rationale. Interactions require both linear main effects; quadratics require the linear main effect; Arrhenius requires explicit temperature units (K, degC, degF) and converts to Kelvin.",
      "Omitted settings preserve existing controls or use labeled starting values based on an existing prior, never realized outcomes.",
      "This is a new normal/inverse-gamma model with unknown common noise, not a conversion of the earlier fixed-noise model.",
      "The user reviews priors and confirms independence before fitting, then reviews predictive checks and exact LOO comparison before retaining.",
      "This tool neither fits nor retains anything. Do not infer independence, claim computation has occurred, or equate an improved LOO score with a discovered mechanism."
    ),
    arguments = list(
      source_quote = ellmer::type_string("Exact user request."),
      reason = ellmer::type_string(
        "Scientific reason to examine this regression."
      ),
      design_id = ellmer::type_string(required = FALSE),
      baseline = regression_model_arg_type(
        "Baseline model specification with linear predictors and optional derived features."
      ),
      extended = regression_model_arg_type(
        "Optional second model specification (nested extension or non-nested functional alternative) compared on identical observations."
      ),
      clear_extended = ellmer::type_boolean(
        "Set TRUE to remove the extended comparison model and fit only baseline.",
        required = FALSE
      ),
      location = ellmer::type_number(
        "Prior outcome mean at predictor reference values.",
        required = FALSE
      ),
      intercept_sd = ellmer::type_number(
        "Positive marginal prior SD for the reference mean.",
        required = FALSE
      ),
      effect_sd = ellmer::type_number(
        "Positive marginal coefficient SD per meaningful predictor change, not per raw unit. Inspect returned prior_changes before proceeding.",
        required = FALSE
      ),
      derived_sd = ellmer::type_number(
        "Optional positive marginal prior SD for derived features; omitted defaults conservatively to effect_sd / 2 as a starting suggestion.",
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
