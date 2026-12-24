# Typed derived features and symmetric model specifications for conjugate
# normal/inverse-gamma regression. Creating a derived feature is a modeling
# choice, never a new observation or discovered mechanism (GLOSSARY.md).

check_predictor_name <- function(x, arg, call = rlang::caller_env()) {
  if (
    !is.character(x) ||
      length(x) != 1L ||
      is.na(x) ||
      !grepl("^[A-Za-z][A-Za-z0-9_]*$", x) ||
      identical(x, "intercept")
  ) {
    abort_suppose(
      "{.arg {arg}} must be a valid predictor name (letters, digits, and underscores, excluding {.val intercept}).",
      arg = arg,
      call = call
    )
  }
  invisible(x)
}

new_derived_feature <- function(
  kind,
  predictors,
  term,
  formula,
  rationale,
  domain,
  ref = NULL
) {
  structure(
    list(
      type = "suppose_derived_feature",
      kind = kind,
      predictors = unname(as.character(predictors)),
      term = term,
      formula = formula,
      rationale = rationale,
      domain = domain,
      ref = ref
    ),
    class = c("suppose_derived_feature", "list")
  )
}

#' Construct reviewed derived features for Bayesian regression
#'
#' Derived features are deterministic transformations or interactions computed
#' from recorded numeric predictors within a model, preserving original
#' measured columns, units, domain restrictions, and scientific rationale.
#' Creating a derived feature is a modeling choice, not a new observation or a
#' discovered mechanism.
#'
#' @param x Name of a recorded numeric predictor.
#' @param y Name of a second, distinct recorded numeric predictor (for
#'   [feature_interaction()]).
#' @param rationale Required scientific reason for considering this derived
#'   feature.
#' @param ref Optional positive numeric reference value for [feature_log()].
#'   When `NULL`, defaults to the predictor-only geometric midrange
#'   `exp(mean(range(log(x))))` computed without inspecting outcomes and frozen
#'   in `spec$transforms`.
#' @return An object of class `suppose_derived_feature` for use in
#'   [regression_model()].
#' @name derived_features
NULL

#' @rdname derived_features
#' @export
feature_interaction <- function(x, y, rationale) {
  check_predictor_name(x, "x")
  check_predictor_name(y, "y")
  if (identical(x, y)) {
    abort_suppose(
      "An interaction requires two distinct predictors; use {.fn feature_quadratic} for curvature in {.val {x}}.",
      "feature"
    )
  }
  check_text(rationale, "rationale")
  new_derived_feature(
    kind = "interaction",
    predictors = c(x, y),
    term = paste0(x, ":", y),
    formula = sprintf("z(%s) * z(%s)", x, y),
    rationale = rationale,
    domain = sprintf("Requires linear main effects %s and %s.", x, y)
  )
}

#' @rdname derived_features
#' @export
feature_log <- function(x, rationale, ref = NULL) {
  check_predictor_name(x, "x")
  check_text(rationale, "rationale")
  if (!is.null(ref)) {
    check_number(ref, "ref", 0)
    if (ref <= 0) {
      abort_suppose(
        "{.arg ref} must be strictly positive for {.fn feature_log}.",
        "domain"
      )
    }
  }
  new_derived_feature(
    kind = "log",
    predictors = x,
    term = paste0("log(", x, ")"),
    formula = if (is.null(ref)) {
      sprintf("log(%s / ref)", x)
    } else {
      sprintf("log(%s / %s)", x, format(ref, digits = 6, trim = TRUE))
    },
    rationale = rationale,
    domain = sprintf("%s > 0", x),
    ref = ref
  )
}

#' @rdname derived_features
#' @export
feature_quadratic <- function(x, rationale) {
  check_predictor_name(x, "x")
  check_text(rationale, "rationale")
  new_derived_feature(
    kind = "quadratic",
    predictors = x,
    term = paste0(x, "^2"),
    formula = sprintf("z(%s)^2", x),
    rationale = rationale,
    domain = sprintf("Requires linear main effect %s.", x)
  )
}

#' @rdname derived_features
#' @export
feature_arrhenius <- function(x, rationale) {
  check_predictor_name(x, "x")
  check_text(rationale, "rationale")
  new_derived_feature(
    kind = "arrhenius",
    predictors = x,
    term = paste0("arrhenius(", x, ")"),
    formula = sprintf("1 / T_K(%s)", x),
    rationale = rationale,
    domain = sprintf(
      "Explicit temperature units (K, degC, or degF) with T_K(%s) > 0",
      x
    )
  )
}

#' @rdname derived_features
#' @export
feature_sqrt <- function(x, rationale) {
  check_predictor_name(x, "x")
  check_text(rationale, "rationale")
  new_derived_feature(
    kind = "sqrt",
    predictors = x,
    term = paste0("sqrt(", x, ")"),
    formula = sprintf("sqrt(%s)", x),
    rationale = rationale,
    domain = sprintf("%s >= 0", x)
  )
}

#' @rdname derived_features
#' @export
feature_reciprocal <- function(x, rationale) {
  check_predictor_name(x, "x")
  check_text(rationale, "rationale")
  new_derived_feature(
    kind = "reciprocal",
    predictors = x,
    term = paste0("1/", x),
    formula = sprintf("1 / %s", x),
    rationale = rationale,
    domain = sprintf("%s > 0", x)
  )
}

#' @export
print.suppose_derived_feature <- function(x, ...) {
  cli::cli_text(
    "Derived feature {.field {x$term}} ({x$formula}): {x$rationale}"
  )
  cli::cli_bullets(c(
    "i" = "Source predictor{?s}: {.val {x$predictors}}",
    "i" = "Domain: {x$domain}"
  ))
  invisible(x)
}

derived_feature_key <- function(feature) {
  preds <- if (identical(feature$kind, "interaction")) {
    sort(feature$predictors)
  } else {
    feature$predictors
  }
  paste(c(feature$kind, preds), collapse = "|")
}

check_derived_feature <- function(x, call = rlang::caller_env()) {
  valid_kinds <- c(
    "interaction",
    "log",
    "quadratic",
    "arrhenius",
    "sqrt",
    "reciprocal"
  )
  if (
    !is.list(x) ||
      !identical(x$type, "suppose_derived_feature") ||
      !is.character(x$kind) ||
      length(x$kind) != 1L ||
      !x$kind %in% valid_kinds
  ) {
    abort_suppose(
      "Each derived feature must be created with {.fn feature_interaction}, {.fn feature_log}, {.fn feature_quadratic}, {.fn feature_arrhenius}, {.fn feature_sqrt}, or {.fn feature_reciprocal}.",
      "feature",
      call = call
    )
  }
  check_text(x$rationale, "rationale")
  expected_len <- if (identical(x$kind, "interaction")) 2L else 1L
  if (
    !is.character(x$predictors) ||
      length(x$predictors) != expected_len ||
      anyNA(x$predictors)
  ) {
    abort_suppose(
      "Malformed derived feature predictors.",
      "feature",
      call = call
    )
  }
  for (nm in x$predictors) {
    check_predictor_name(nm, "predictors", call = call)
  }
  if (
    identical(x$kind, "interaction") &&
      identical(x$predictors[1], x$predictors[2])
  ) {
    abort_suppose(
      "An interaction requires two distinct predictors.",
      "feature",
      call = call
    )
  }
  if (!is.null(x$ref)) {
    if (!identical(x$kind, "log")) {
      abort_suppose(
        "Only {.fn feature_log} supports {.arg ref}.",
        "feature",
        call = call
      )
    }
    check_number(x$ref, "ref", 0)
    if (x$ref <= 0) {
      abort_suppose(
        "{.arg ref} must be strictly positive.",
        "domain",
        call = call
      )
    }
  }
  invisible(x)
}

#' Specify a candidate regression model with predictors and derived features
#'
#' Separates raw measured linear predictors from reviewed deterministic
#' **Derived features** (`feature_interaction()`, `feature_log()`,
#' `feature_quadratic()`, `feature_arrhenius()`, `feature_sqrt()`,
#' `feature_reciprocal()`). Enforces main-effect hierarchy for interactions and
#' quadratics, at most 5 source predictors, and at most 8 non-intercept design
#' terms.
#'
#' @param predictors Character vector of raw measured predictor names included
#'   as linear main effects. May be empty if at least one derived feature is
#'   supplied (for example, replacing `time` with `feature_log("time", ...)`).
#' @param derived Optional list of `suppose_derived_feature` objects (or a
#'   single `suppose_derived_feature`).
#' @param outcome_transform Optional outcome transformation: `"none"` (default),
#'   `"log"`, `"sqrt"`, `"box_cox_learned"`, or an [outcome_transform()] object
#'   (including fixed Box-Cox `lambda`).
#' @return An object of class `suppose_regression_model` for use as `baseline`
#'   or `extended` in [regression_prior()].
#' @export
regression_model <- function(
  predictors = character(),
  derived = list(),
  outcome_transform = "none"
) {
  if (is.null(predictors)) {
    predictors <- character()
  }
  if (!is.character(predictors) || anyNA(predictors)) {
    abort_suppose(
      "{.arg predictors} must be a character vector of predictor names."
    )
  }
  if (anyDuplicated(predictors)) {
    abort_suppose(
      "List each linear predictor at most once in {.arg predictors}."
    )
  }
  for (nm in predictors) {
    check_predictor_name(nm, "predictors")
  }
  if (inherits(derived, "suppose_derived_feature")) {
    derived <- list(derived)
  }
  if (is.null(derived)) {
    derived <- list()
  }
  if (!is.list(derived)) {
    abort_suppose(
      "{.arg derived} must be a list of derived features from {.fn feature_*} constructors.",
      "feature"
    )
  }
  for (feat in derived) {
    check_derived_feature(feat)
  }
  n_terms <- length(predictors) + length(derived)
  if (n_terms < 1L) {
    abort_suppose(
      "Include at least one linear predictor or derived feature in {.fn regression_model}."
    )
  }
  if (n_terms > 8L) {
    abort_suppose(
      "A regression model supports at most 8 non-intercept terms (requested {n_terms}).",
      "design"
    )
  }
  keys <- vapply(derived, derived_feature_key, character(1))
  if (anyDuplicated(keys)) {
    abort_suppose(
      "Duplicate derived features are not allowed in the same model.",
      "feature"
    )
  }
  for (feat in derived) {
    if (identical(feat$kind, "interaction")) {
      missing_main <- setdiff(feat$predictors, predictors)
      if (length(missing_main)) {
        abort_suppose(
          "Interaction {.val {feat$term}} requires both main effects in {.arg predictors}; missing {.val {missing_main}}.",
          "hierarchy"
        )
      }
    }
    if (identical(feat$kind, "quadratic")) {
      if (!feat$predictors[1] %in% predictors) {
        abort_suppose(
          "Quadratic feature {.val {feat$term}} requires its linear main effect {.val {feat$predictors[1]}} in {.arg predictors}.",
          "hierarchy"
        )
      }
    }
  }
  derived_predictors <- unlist(
    lapply(derived, `[[`, "predictors"),
    use.names = FALSE
  )
  source_predictors <- unique(c(predictors, derived_predictors))
  if (length(source_predictors) > 5L) {
    abort_suppose(
      "A regression model supports at most 5 measured source predictors (found {length(source_predictors)}).",
      "design"
    )
  }
  ot <- as_outcome_transform(outcome_transform)
  derived_terms <- vapply(derived, `[[`, character(1), "term")
  model_terms <- c(predictors, derived_terms)
  structure(
    list(
      type = "suppose_regression_model",
      predictors = unname(predictors),
      derived = unname(derived),
      source_predictors = unname(source_predictors),
      model_terms = unname(model_terms),
      outcome_transform = ot
    ),
    class = c("suppose_regression_model", "list")
  )
}

#' @export
print.suppose_regression_model <- function(x, ...) {
  cli::cli_h3("Regression model specification")
  cli::cli_bullets(c(
    "*" = "Source predictors: {.val {x$source_predictors}}",
    "*" = "Model terms: {.val {x$model_terms}}",
    if (outcome_transform_is_active(x$outcome_transform)) {
      c("*" = "Outcome transform: {.field {x$outcome_transform$label}}")
    }
  ))
  for (feat in x$derived) {
    cli::cli_bullets(c(
      "i" = "{.field {feat$term}} ({feat$formula}): {feat$rationale}"
    ))
  }
  invisible(x)
}

check_regression_model <- function(x, arg, call = rlang::caller_env()) {
  if (!is.list(x) || !identical(x$type, "suppose_regression_model")) {
    abort_suppose(
      "{.arg {arg}} must be built with {.fn regression_model}.",
      arg = arg,
      call = call
    )
  }
  regression_model(
    predictors = x$predictors %||% character(),
    derived = x$derived %||% list(),
    outcome_transform = x$outcome_transform %||% "none"
  )
}

# Strict temperature unit allowlist for Arrhenius 1 / T_K.
arrhenius_kelvin_conversion <- function(
  unit,
  predictor,
  call = rlang::caller_env()
) {
  clean <- trimws(as.character(unit %||% ""))
  if (clean %in% c("K", "degK", "kelvin", "Kelvin")) {
    return(list(
      input_unit = unit,
      kelvin_shift = 0,
      kelvin_scale = 1,
      kelvin_offset = 0,
      temperature_converted = FALSE,
      assumption = sprintf(
        "Arrhenius feature for %s computes 1 / T_K directly from Kelvin (%s); requires T_K > 0.",
        predictor,
        unit
      )
    ))
  }
  if (clean %in% c("C", "degC", "\u00b0C", "celsius", "Celsius")) {
    return(list(
      input_unit = unit,
      kelvin_shift = 0,
      kelvin_scale = 1,
      kelvin_offset = 273.15,
      temperature_converted = TRUE,
      assumption = sprintf(
        "Arrhenius feature for %s converts %s to Kelvin (T_K = x + 273.15) before computing 1 / T_K; raw Celsius is never inverted.",
        predictor,
        unit
      )
    ))
  }
  if (clean %in% c("F", "degF", "\u00b0F", "fahrenheit", "Fahrenheit")) {
    return(list(
      input_unit = unit,
      kelvin_shift = -32,
      kelvin_scale = 5 / 9,
      kelvin_offset = 273.15,
      temperature_converted = TRUE,
      assumption = sprintf(
        "Arrhenius feature for %s converts %s to Kelvin (T_K = (x - 32) * 5/9 + 273.15) before computing 1 / T_K; raw Fahrenheit is never inverted.",
        predictor,
        unit
      )
    ))
  }
  abort_suppose(
    c(
      "Arrhenius feature for {.val {predictor}} requires an explicit temperature unit (found {.val {unit}}).",
      "i" = "Supported units are Kelvin ({.val K}, {.val degK}, {.val kelvin}), Celsius ({.val C}, {.val degC}, {.val \u00b0C}, {.val celsius}), and Fahrenheit ({.val F}, {.val degF}, {.val \u00b0F}, {.val fahrenheit})."
    ),
    "units",
    call = call
  )
}

freeze_predictor_transforms <- function(
  d,
  source_predictors,
  centers = NULL,
  scales = NULL,
  call = rlang::caller_env()
) {
  for (name in c("centers", "scales")) {
    v <- if (name == "centers") centers else scales
    if (
      !is.null(v) &&
        (!is.numeric(v) ||
          !length(v) ||
          !all(is.finite(v)) ||
          is.null(names(v)) ||
          anyDuplicated(names(v)) ||
          !all(names(v) %in% source_predictors))
    ) {
      abort_suppose(
        "Name finite {.arg {name}} values using only selected source predictors ({.val {source_predictors}}).",
        arg = name,
        call = call
      )
    }
  }
  if (!is.null(scales) && any(scales <= 0)) {
    abort_suppose("Predictor scales must be positive.", call = call)
  }
  lapply(source_predictors, function(name) {
    limits <- unname(range(d$predictors[[name]]))
    center <- if (!is.null(centers) && name %in% names(centers)) {
      unname(centers[[name]])
    } else {
      mean(limits)
    }
    scale <- if (!is.null(scales) && name %in% names(scales)) {
      unname(scales[[name]])
    } else {
      diff(limits) / 2
    }
    if (!is.finite(center) || !is.finite(scale) || scale <= 0) {
      abort_suppose(
        "Predictor {.val {name}} has an invalid centering or scaling constant.",
        "computation",
        call = call
      )
    }
    list(
      name = name,
      units = d$design$units[[name]],
      center = center,
      scale = scale,
      observed_range = limits
    )
  })
}

# Before derived features, `transforms` was the list of predictor transforms.
source_predictor_transforms <- function(transforms) {
  transforms$predictors %||% transforms
}

predictor_transform_for <- function(transforms, name) {
  found <- Filter(
    function(t) identical(t$name, name),
    source_predictor_transforms(transforms)
  )
  if (length(found) != 1L) {
    abort_suppose(
      "Missing frozen transform for predictor {.val {name}}.",
      "record"
    )
  }
  found[[1]]
}

freeze_derived_feature <- function(
  feature,
  d,
  predictor_transforms,
  call = rlang::caller_env()
) {
  kind <- feature$kind
  preds <- feature$predictors
  if (identical(kind, "interaction")) {
    t1 <- predictor_transform_for(predictor_transforms, preds[1])
    t2 <- predictor_transform_for(predictor_transforms, preds[2])
    return(list(
      type = "suppose_derived_feature",
      kind = "interaction",
      predictors = preds,
      term = feature$term,
      formula = feature$formula,
      rationale = feature$rationale,
      domain = feature$domain,
      units = paste0(t1$units, " * ", t2$units, " (standardized)"),
      source_units = stats::setNames(list(t1$units, t2$units), preds),
      center = 0,
      scale = 1
    ))
  }
  if (identical(kind, "quadratic")) {
    t1 <- predictor_transform_for(predictor_transforms, preds[1])
    return(list(
      type = "suppose_derived_feature",
      kind = "quadratic",
      predictors = preds,
      term = feature$term,
      formula = feature$formula,
      rationale = feature$rationale,
      domain = feature$domain,
      units = paste0("(", t1$units, ")^2 (standardized)"),
      source_units = stats::setNames(list(t1$units), preds),
      center = 0,
      scale = 1
    ))
  }
  x_name <- preds[1]
  x_vals <- d$predictors[[x_name]]
  u <- d$design$units[[x_name]]
  if (identical(kind, "log")) {
    if (any(x_vals <= 0)) {
      abort_suppose(
        "Derived feature {.val {feature$term}} requires strictly positive values of {.val {x_name}} ({.code x > 0}).",
        "domain",
        call = call
      )
    }
    log_x <- log(x_vals)
    ref <- if (is.null(feature$ref)) {
      exp(mean(range(log_x)))
    } else {
      unname(feature$ref)
    }
    scale <- diff(range(log_x)) / 2
    if (!is.finite(ref) || ref <= 0 || !is.finite(scale) || scale <= 0) {
      abort_suppose(
        "Log transform for {.val {x_name}} exceeds the supported numerical range.",
        "computation",
        call = call
      )
    }
    return(list(
      type = "suppose_derived_feature",
      kind = "log",
      predictors = preds,
      term = feature$term,
      formula = sprintf(
        "log(%s / %s)",
        x_name,
        format(ref, digits = 6, trim = TRUE)
      ),
      rationale = feature$rationale,
      domain = feature$domain,
      units = "log-ratio (standardized)",
      source_units = stats::setNames(list(u), preds),
      ref = ref,
      ref_defaulted = is.null(feature$ref),
      center = 0,
      scale = scale
    ))
  }
  if (identical(kind, "arrhenius")) {
    conv <- arrhenius_kelvin_conversion(u, x_name, call = call)
    t_k <- (x_vals + conv$kelvin_shift) * conv$kelvin_scale + conv$kelvin_offset
    if (any(!is.finite(t_k) | t_k <= 0)) {
      abort_suppose(
        "Arrhenius feature {.val {feature$term}} requires strictly positive Kelvin temperatures ({.code T_K > 0}).",
        "domain",
        call = call
      )
    }
    inv_k <- 1 / t_k
    limits <- range(inv_k)
    center <- mean(limits)
    scale <- diff(limits) / 2
    if (!is.finite(center) || !is.finite(scale) || scale <= 0) {
      abort_suppose(
        "Arrhenius transform for {.val {x_name}} exceeds the supported numerical range.",
        "computation",
        call = call
      )
    }
    return(list(
      type = "suppose_derived_feature",
      kind = "arrhenius",
      predictors = preds,
      term = feature$term,
      formula = feature$formula,
      rationale = feature$rationale,
      domain = feature$domain,
      units = "1/K (standardized)",
      source_units = stats::setNames(list(u), preds),
      input_unit = conv$input_unit,
      kelvin_shift = conv$kelvin_shift,
      kelvin_scale = conv$kelvin_scale,
      kelvin_offset = conv$kelvin_offset,
      temperature_converted = conv$temperature_converted,
      assumption = conv$assumption,
      center = center,
      scale = scale
    ))
  }
  if (identical(kind, "sqrt")) {
    if (any(x_vals < 0)) {
      abort_suppose(
        "Derived feature {.val {feature$term}} requires nonnegative values of {.val {x_name}} ({.code x >= 0}).",
        "domain",
        call = call
      )
    }
    s_vals <- sqrt(x_vals)
    limits <- range(s_vals)
    center <- mean(limits)
    scale <- diff(limits) / 2
    if (!is.finite(center) || !is.finite(scale) || scale <= 0) {
      abort_suppose(
        "Square-root transform for {.val {x_name}} exceeds the supported numerical range.",
        "computation",
        call = call
      )
    }
    return(list(
      type = "suppose_derived_feature",
      kind = "sqrt",
      predictors = preds,
      term = feature$term,
      formula = feature$formula,
      rationale = feature$rationale,
      domain = feature$domain,
      units = paste0("sqrt(", u, ") (standardized)"),
      source_units = stats::setNames(list(u), preds),
      center = center,
      scale = scale
    ))
  }
  if (identical(kind, "reciprocal")) {
    if (any(x_vals <= 0)) {
      abort_suppose(
        "Derived feature {.val {feature$term}} requires strictly positive values of {.val {x_name}} ({.code x > 0}).",
        "domain",
        call = call
      )
    }
    inv_vals <- 1 / x_vals
    limits <- range(inv_vals)
    center <- mean(limits)
    scale <- diff(limits) / 2
    if (!is.finite(center) || !is.finite(scale) || scale <= 0) {
      abort_suppose(
        "Reciprocal transform for {.val {x_name}} exceeds the supported numerical range.",
        "computation",
        call = call
      )
    }
    return(list(
      type = "suppose_derived_feature",
      kind = "reciprocal",
      predictors = preds,
      term = feature$term,
      formula = feature$formula,
      rationale = feature$rationale,
      domain = feature$domain,
      units = paste0("1/(", u, ") (standardized)"),
      source_units = stats::setNames(list(u), preds),
      center = center,
      scale = scale
    ))
  }
  abort_suppose(
    "Unsupported derived feature kind {.val {kind}}.",
    "feature",
    call = call
  )
}

evaluate_derived_feature <- function(
  frozen,
  predictors,
  predictor_transforms,
  call = rlang::caller_env()
) {
  kind <- frozen$kind
  preds <- frozen$predictors
  if (identical(kind, "interaction")) {
    t1 <- predictor_transform_for(predictor_transforms, preds[1])
    t2 <- predictor_transform_for(predictor_transforms, preds[2])
    z1 <- (predictors[[preds[1]]] - t1$center) / t1$scale
    z2 <- (predictors[[preds[2]]] - t2$center) / t2$scale
    out <- z1 * z2
  } else if (identical(kind, "quadratic")) {
    t1 <- predictor_transform_for(predictor_transforms, preds[1])
    z1 <- (predictors[[preds[1]]] - t1$center) / t1$scale
    out <- z1^2
  } else {
    x_name <- preds[1]
    x_vals <- predictors[[x_name]]
    if (identical(kind, "log")) {
      if (any(!is.finite(x_vals) | x_vals <= 0)) {
        abort_suppose(
          "Derived feature {.val {frozen$term}} requires strictly positive values of {.val {x_name}} ({.code x > 0}).",
          "domain",
          call = call
        )
      }
      out <- (log(x_vals / frozen$ref) - frozen$center) / frozen$scale
    } else if (identical(kind, "arrhenius")) {
      t_k <- (x_vals + frozen$kelvin_shift) *
        frozen$kelvin_scale +
        frozen$kelvin_offset
      if (any(!is.finite(t_k) | t_k <= 0)) {
        abort_suppose(
          "Arrhenius feature {.val {frozen$term}} requires strictly positive Kelvin temperatures ({.code T_K > 0}).",
          "domain",
          call = call
        )
      }
      out <- (1 / t_k - frozen$center) / frozen$scale
    } else if (identical(kind, "sqrt")) {
      if (any(!is.finite(x_vals) | x_vals < 0)) {
        abort_suppose(
          "Derived feature {.val {frozen$term}} requires nonnegative values of {.val {x_name}} ({.code x >= 0}).",
          "domain",
          call = call
        )
      }
      out <- (sqrt(x_vals) - frozen$center) / frozen$scale
    } else if (identical(kind, "reciprocal")) {
      if (any(!is.finite(x_vals) | x_vals <= 0)) {
        abort_suppose(
          "Derived feature {.val {frozen$term}} requires strictly positive values of {.val {x_name}} ({.code x > 0}).",
          "domain",
          call = call
        )
      }
      out <- (1 / x_vals - frozen$center) / frozen$scale
    } else {
      abort_suppose(
        "Unsupported derived feature kind {.val {kind}}.",
        "feature",
        call = call
      )
    }
  }
  if (!all(is.finite(out))) {
    abort_suppose(
      "Derived feature {.val {frozen$term}} exceeds the numerical range.",
      "computation",
      call = call
    )
  }
  out
}

# Records saved before derived features have no `models`. Each of their priors
# names its own terms, all linear, which is enough to rebuild the models.
regression_spec_models <- function(spec) {
  if (!is.null(spec$models)) {
    return(spec$models)
  }
  lapply(spec$priors, function(prior) {
    model <- regression_model(as.character(unlist(prior$terms[-1])))
    model$label <- prior$label
    model
  })
}

regression_spec_source_predictors <- function(spec) {
  spec$source_predictors %||% as.character(unlist(spec$predictors))
}

regression_spec_model <- function(spec, model_label) {
  found <- Filter(
    function(m) identical(m$label, model_label),
    regression_spec_models(spec)
  )
  if (length(found) != 1L) {
    abort_suppose("Select a model present in this regression specification.")
  }
  found[[1]]
}

regression_fit_source_predictors <- function(fit) {
  fit$source_predictors %||% fit$terms[-1]
}

regression_design_matrix <- function(
  predictors,
  spec,
  model_label,
  call = rlang::caller_env()
) {
  if (is.data.frame(predictors)) {
    predictors <- as.list(predictors)
  }
  model <- regression_spec_model(spec, model_label)
  n <- length(predictors[[model$source_predictors[1]]])
  linear_cols <- lapply(model$predictors, function(name) {
    tr <- predictor_transform_for(spec$transforms, name)
    (predictors[[name]] - tr$center) / tr$scale
  })
  derived_cols <- lapply(model$derived, function(feat) {
    evaluate_derived_feature(feat, predictors, spec$transforms, call = call)
  })
  cols <- c(linear_cols, derived_cols)
  result <- if (length(cols)) {
    cbind(rep(1, n), do.call(cbind, cols))
  } else {
    matrix(1, nrow = n, ncol = 1L)
  }
  colnames(result) <- c("intercept", model$model_terms)
  if (!all(is.finite(result))) {
    abort_suppose(
      "Predictor transformation exceeds the numerical range.",
      "computation",
      call = call
    )
  }
  result
}

frozen_feature_signature <- function(feat) {
  fields <- intersect(
    names(feat),
    c(
      "ref",
      "center",
      "scale",
      "input_unit",
      "kelvin_shift",
      "kelvin_scale",
      "kelvin_offset"
    )
  )
  object_id(c(list(key = derived_feature_key(feat)), feat[fields]))
}

regression_comparison_type <- function(frozen_models) {
  if (length(frozen_models) < 2L) {
    return("single")
  }
  base <- frozen_models[[1]]
  ext <- frozen_models[[2]]
  # Keyed by meaning, so the same interaction written either way round matches.
  term_sigs <- function(m) {
    # paste0() alone turns no predictors into one unnamed signature.
    lin <- stats::setNames(
      paste0("linear:", m$predictors, recycle0 = TRUE),
      m$predictors
    )
    der <- if (length(m$derived)) {
      stats::setNames(
        vapply(m$derived, frozen_feature_signature, character(1)),
        vapply(m$derived, derived_feature_key, character(1))
      )
    } else {
      character()
    }
    c(lin, der)
  }
  base_sigs <- term_sigs(base)
  ext_sigs <- term_sigs(ext)
  same_ot <- identical(
    outcome_transform_signature(base$outcome_transform),
    outcome_transform_signature(ext$outcome_transform)
  )
  if (
    same_ot &&
      setequal(names(base_sigs), names(ext_sigs)) &&
      identical(
        unname(base_sigs[sort(names(base_sigs))]),
        unname(ext_sigs[sort(names(ext_sigs))])
      )
  ) {
    abort_suppose(
      "The extended model must differ from the baseline model.",
      "design"
    )
  }
  if (!same_ot) {
    return("non_nested")
  }
  base_in_ext <- all(names(base_sigs) %in% names(ext_sigs)) &&
    all(vapply(
      names(base_sigs),
      function(nm) identical(base_sigs[[nm]], ext_sigs[[nm]]),
      logical(1)
    ))
  if (base_in_ext) "nested" else "non_nested"
}

# Build a derived feature from its plain description: a kind, its predictors, a
# rationale and, for a log ratio, an optional reference value.
as_derived_feature <- function(x, call = rlang::caller_env()) {
  if (is.list(x) && identical(x$type, "suppose_derived_feature")) {
    return(check_derived_feature(x, call = call))
  }
  if (!is.list(x) || !is.character(x$kind) || length(x$kind) != 1L) {
    abort_suppose(
      "Each derived feature entry must specify {.arg kind}, {.arg predictors}, and {.arg rationale}.",
      "feature",
      call = call
    )
  }
  construct <- switch(
    x$kind,
    interaction = feature_interaction,
    log = feature_log,
    quadratic = feature_quadratic,
    arrhenius = feature_arrhenius,
    sqrt = feature_sqrt,
    reciprocal = feature_reciprocal,
    abort_suppose(
      "Unsupported derived feature kind {.val {x$kind}}.",
      "feature",
      call = call
    )
  )
  predictors <- as.character(unlist(x$predictors, use.names = FALSE))
  needed <- if (identical(x$kind, "interaction")) 2L else 1L
  if (length(predictors) != needed) {
    abort_suppose(
      "Derived feature kind {.val {x$kind}} takes {needed} predictor name{?s}, not {length(predictors)}.",
      "feature",
      call = call
    )
  }
  if (!is.null(x$ref) && !identical(x$kind, "log")) {
    abort_suppose(
      "Only {.fn feature_log} takes a reference value; remove {.arg ref} from the {.val {x$kind}} feature.",
      "feature",
      call = call
    )
  }
  do.call(
    construct,
    c(
      as.list(predictors),
      list(rationale = x$rationale),
      if (!is.null(x$ref)) list(ref = x$ref)
    )
  )
}

# Build a regression_model() from its form or saved description.
as_regression_model_from_form <- function(spec) {
  if (
    inherits(spec, "suppose_regression_model") ||
      (is.list(spec) && identical(spec$type, "suppose_regression_model"))
  ) {
    return(check_regression_model(spec, "model"))
  }
  if (is.character(spec)) {
    return(regression_model(predictors = spec))
  }
  if (!is.list(spec)) {
    abort_suppose("Malformed model specification in form values.")
  }
  preds <- as.character(unlist(
    spec$predictors %||% character(),
    use.names = FALSE
  ))
  raw_derived <- spec$derived %||% list()
  if (inherits(raw_derived, "suppose_derived_feature")) {
    raw_derived <- list(raw_derived)
  }
  derived <- lapply(raw_derived, as_derived_feature)
  regression_model(
    predictors = preds,
    derived = derived,
    outcome_transform = spec$outcome_transform %||% "none"
  )
}
