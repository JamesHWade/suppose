#' Preview priors for a bounded Bayesian regression workflow
#'
#' Fits use independent normal observations and an unknown common variance.
#' The proper prior is `variance ~ inverse-gamma(shape, rate)` and
#' `beta | variance ~ normal(mean, variance * V)`. Its rate is
#' `(noise_shape - 1) * noise_sd^2`, so `noise_sd` is the square root of the
#' expected variance, not the mean noise SD. Marginal coefficient SDs are
#' `intercept_sd`, `effect_sd` for linear predictors, and `derived_sd` for
#' reviewed **Derived features**. Coefficients share the uncertain variance:
#' conditional independence does not imply marginal independence.
#'
#' This is a new model specification, not an automatic conversion of earlier
#' elicited priors or retained extensions. Defaults are suggestions for review.
#' Pass symmetric [regression_model()] specifications for `baseline` and
#' optionally `extended` to support single-model fits, nested derived
#' extensions (with identical priors on shared parameters), and non-nested
#' transform alternatives (with explicit disclosure of changed parameter
#' meanings).
#'
#' @param x A record.
#' @param design_id Retained predictor dataset ID.
#' @param baseline A [regression_model()] specifying the baseline model.
#' @param extended Optional [regression_model()] specifying a second model to
#'   compare on identical observations.
#' @param location Prior mean of the outcome at the predictor reference values.
#' @param intercept_sd,effect_sd Positive marginal prior coefficient SDs, in
#'   outcome units and outcome units per meaningful predictor change.
#' @param derived_sd Optional positive marginal prior coefficient SD for
#'   derived features (in outcome units per meaningful change). Defaults
#'   conservatively to `effect_sd / 2`, clearly labeled as a starting
#'   suggestion.
#' @param noise_sd Positive prior root expected measurement variance.
#' @param noise_shape Inverse-gamma shape, greater than 2; default 3.
#' @param centers,scales Optional named numeric vectors for any subset of the
#'   selected source predictors. Defaults use predictor midranges and
#'   half-ranges only, without looking at outcomes. These are recorded
#'   reference values, not learned effects.
#' @param outcome_transform Optional [outcome_transform()] (or `"none"`,
#'   `"log"`, `"sqrt"`, `"box_cox_learned"`). When supplied, applies to models
#'   that did not already declare their own outcome transform. Priors
#'   (`location`, `intercept_sd`, `effect_sd`, `derived_sd`, `noise_sd`) are
#'   validated on the **modeled (transformed) scale**.
#' @return A sealed `suppose_regression_spec` with frozen predictor-only
#'   transforms, prior predictive intervals, and marginal or conditional prior
#'   changes for review before [fit_regression()].
#' @export
regression_prior <- function(
  x,
  design_id,
  baseline,
  extended = NULL,
  location = 0,
  intercept_sd = 10,
  effect_sd = 5,
  derived_sd = NULL,
  noise_sd = 5,
  noise_shape = 3,
  centers = NULL,
  scales = NULL,
  outcome_transform = NULL
) {
  validate_record(x)
  d <- regression_dataset(x, design_id)
  baseline <- check_regression_model(baseline, "baseline")
  if (!is.null(extended)) {
    extended <- check_regression_model(extended, "extended")
  }
  shared_ot <- if (is.null(outcome_transform)) {
    NULL
  } else {
    as_outcome_transform(outcome_transform)
  }
  resolve_model_ot <- function(m, label) {
    model_ot <- as_outcome_transform(m$outcome_transform)
    if (is.null(shared_ot)) {
      return(model_ot)
    }
    if (!outcome_transform_is_active(model_ot)) {
      return(shared_ot)
    }
    if (
      !identical(
        outcome_transform_signature(model_ot),
        outcome_transform_signature(shared_ot)
      )
    ) {
      abort_suppose(
        "Model {.val {label}} already specifies outcome transform {.val {model_ot$label}}, which conflicts with {.arg outcome_transform} ({.val {shared_ot$label}}).",
        "transform"
      )
    }
    model_ot
  }
  baseline$outcome_transform <- resolve_model_ot(baseline, "baseline")
  if (!is.null(extended)) {
    extended$outcome_transform <- resolve_model_ot(extended, "extended")
  }
  raw_models <- list(baseline = baseline)
  if (!is.null(extended)) {
    raw_models$extended <- extended
  }
  for (m in raw_models) {
    check_positive_outcomes(d$y, m$outcome_transform)
  }
  source_predictors <- unique(unlist(
    lapply(raw_models, `[[`, "source_predictors"),
    use.names = FALSE
  ))
  missing_predictors <- setdiff(source_predictors, names(d$predictors))
  if (length(missing_predictors)) {
    abort_suppose(
      "Selected predictor{?s} not found in this dataset: {.val {missing_predictors}}.",
      "reference"
    )
  }
  if (length(source_predictors) > 5L) {
    abort_suppose(
      "Regression supports at most 5 measured source predictors across models (found {length(source_predictors)}).",
      "design"
    )
  }
  check_number(location, "location")
  for (name in c("intercept_sd", "effect_sd", "noise_sd")) {
    check_number(get(name), name, 0)
    if (get(name) == 0) {
      abort_suppose("Prior scales must be positive.")
    }
  }
  derived_sd_suggested <- is.null(derived_sd)
  if (derived_sd_suggested) {
    derived_sd <- effect_sd / 2
  } else {
    check_number(derived_sd, "derived_sd", 0)
    if (derived_sd == 0) {
      abort_suppose("Prior scales must be positive.")
    }
  }
  check_number(noise_shape, "noise_shape", 2)
  if (noise_shape == 2) {
    abort_suppose("Use a variance prior shape greater than 2.")
  }
  n_obs <- length(d$y)
  for (label in names(raw_models)) {
    m <- raw_models[[label]]
    p <- 1L + length(m$model_terms)
    min_n <- max(6L, p + 3L)
    if (n_obs < min_n) {
      abort_suppose(
        "Model {.val {label}} has {p} parameters (including intercept) and requires at least {min_n} complete observations (found {n_obs}).",
        "design"
      )
    }
  }
  predictor_transforms <- freeze_predictor_transforms(
    d,
    source_predictors,
    centers = centers,
    scales = scales
  )
  frozen_models <- lapply(names(raw_models), function(label) {
    m <- raw_models[[label]]
    frozen_derived <- lapply(m$derived, function(feat) {
      freeze_derived_feature(feat, d, predictor_transforms)
    })
    structure(
      list(
        type = "suppose_regression_model",
        label = label,
        predictors = unname(m$predictors),
        derived = frozen_derived,
        source_predictors = unname(m$source_predictors),
        model_terms = unname(m$model_terms),
        outcome_transform = m$outcome_transform
      ),
      class = c("suppose_regression_model", "list")
    )
  })
  comparison_type <- regression_comparison_type(frozen_models)
  all_derived <- unlist(
    lapply(frozen_models, `[[`, "derived"),
    recursive = FALSE
  )
  derived_transforms <- if (length(all_derived)) {
    sigs <- vapply(all_derived, frozen_feature_signature, character(1))
    unname(all_derived[!duplicated(sigs)])
  } else {
    list()
  }
  transforms <- list(
    predictors = predictor_transforms,
    derived = derived_transforms
  )
  priors <- lapply(frozen_models, function(m) {
    sds <- c(
      intercept_sd,
      rep(effect_sd, length(m$predictors)),
      rep(derived_sd, length(m$derived))
    )
    term_kinds <- c(
      "intercept",
      rep("predictor", length(m$predictors)),
      vapply(m$derived, `[[`, character(1), "kind")
    )
    list(
      mean = c(location, rep(0, length(m$model_terms))),
      v_diagonal = (sds / noise_sd)^2,
      shape = noise_shape,
      rate = (noise_shape - 1) * noise_sd^2,
      terms = c("intercept", m$model_terms),
      model_terms = m$model_terms,
      source_predictors = m$source_predictors,
      term_kinds = term_kinds,
      label = m$label
    )
  })
  for (prior in priors) {
    if (
      !all(is.finite(c(prior$v_diagonal, prior$rate))) ||
        any(prior$v_diagonal <= 0) ||
        prior$rate <= 0
    ) {
      abort_suppose(
        "Prior scales exceed the supported numerical range.",
        "computation"
      )
    }
  }
  has_derived <- length(derived_transforms) > 0L
  ot_assumptions <- unlist(
    lapply(frozen_models, function(m) {
      ot <- m$outcome_transform
      if (!outcome_transform_is_active(ot)) {
        return(NULL)
      }
      c(
        sprintf(
          "Outcome transform on %s: %s (requires strictly positive outcomes y > 0). All prior parameters (location, intercept_sd, effect_sd, derived_sd, noise_sd) are specified and validated on the modeled (transformed) scale.",
          m$label,
          ot$label
        ),
        if (isTRUE(ot$learned)) {
          sprintf(
            "Data-learned Box-Cox on %s: lambda is estimated from training outcomes via bounded profile log-likelihood over [%s, %s] during fit_regression() and re-estimated strictly inside every LOO fold using only y[-i]. Learned lambda is outcome-dependent, not fixed a priori. Posterior and predictive intervals are conditional on the estimated lambda and leave out its uncertainty. The prior is set before the modeled scale is known.",
            m$label,
            format(ot$bounds[1], digits = 4, trim = TRUE),
            format(ot$bounds[2], digits = 4, trim = TRUE)
          )
        } else {
          sprintf(
            "Fixed Box-Cox transform on %s: lambda = %s is fixed a priori; original-scale LOO adds the exact Jacobian (lambda - 1) * log(y_i) and leaves out modeled values that no positive outcome can reach.",
            m$label,
            format(ot$lambda, digits = 4, trim = TRUE)
          )
        }
      )
    }),
    use.names = FALSE
  )
  assumptions <- c(
    if (has_derived) {
      "Independent normal observations with one unknown common measurement variance; no clusters, time dependence, or measurement error in predictors."
    } else {
      "Independent normal observations with one unknown common measurement variance; no clusters, time dependence, interactions or measurement error in predictors."
    },
    "Normal coefficient priors conditional on the same inverse-gamma variance; coefficients are marginally dependent through that variance.",
    "A new prior specification: earlier fixed-noise models and additive-extension judgments are not automatically carried into this regression.",
    "Predictor transformations and derived-feature constants are fixed from predictor values or supplied settings, never from outcomes.",
    if (identical(comparison_type, "nested")) {
      "Nested comparison: shared parameter priors and frozen transforms remain identical between baseline and extended models."
    } else if (identical(comparison_type, "non_nested")) {
      "Non-nested model comparison: baseline and extended models do not share all terms or transforms, so parameter meanings (including the intercept and shared slopes) can differ across models."
    },
    if (has_derived) {
      "Derived features are deterministic modeling choices computed from recorded predictors, not new observations or discovered mechanisms."
    },
    if (has_derived && derived_sd_suggested) {
      sprintf(
        "Derived-feature prior SD defaulted conservatively to %.4g (half of effect_sd) as a starting suggestion; review conditional prior changes before fitting.",
        derived_sd
      )
    },
    unlist(
      lapply(derived_transforms, function(f) f$assumption),
      use.names = FALSE
    ),
    ot_assumptions,
    "These defaults are starting suggestions, not attributed beliefs. Prior and posterior predictions are model consequences, not empirical validation."
  )
  spec <- list(
    record_id = x$record_id,
    basis_id = proposal_basis_id(x),
    design_id = design_id,
    evidence_id = d$evidence$id,
    claim_id = d$evidence$claim_id,
    revision = d$evidence$revision,
    units = d$evidence$data$target_units,
    predictor_units = d$design$units,
    observation_ids = d$ids,
    source_predictors = source_predictors,
    models = frozen_models,
    comparison_type = comparison_type,
    transforms = transforms,
    settings = list(
      location = location,
      intercept_sd = intercept_sd,
      effect_sd = effect_sd,
      derived_sd = derived_sd,
      derived_sd_suggested = derived_sd_suggested,
      noise_sd = noise_sd,
      noise_shape = noise_shape
    ),
    priors = priors,
    assumptions = unname(assumptions),
    created_at = now_utc()
  )
  prior_domain_warnings <- list()
  spec$prior_predictions <- lapply(seq_along(priors), function(k) {
    prior <- priors[[k]]
    model <- frozen_models[[k]]
    design <- regression_design_matrix(d$predictors, spec, prior$label)
    z_rows <- regression_predict_rows(
      prior$mean,
      diag(prior$v_diagonal),
      prior$shape,
      prior$rate,
      design,
      d$ids
    )
    ot <- model$outcome_transform
    if (outcome_transform_is_active(ot) && !isTRUE(ot$learned)) {
      bt <- regression_backtransform_rows(
        z_rows,
        ot$lambda,
        draws = 2000L,
        seed = 1L
      )
      if (!is.null(bt$domain_warning)) {
        prior_domain_warnings[[prior$label]] <<- bt$domain_warning
      }
      return(bt$rows)
    }
    if (outcome_transform_is_active(ot) && isTRUE(ot$learned)) {
      return(lapply(z_rows, function(r) {
        r$modeled_scale_only <- TRUE
        r
      }))
    }
    z_rows
  })
  spec$prior_domain_warnings <- prior_domain_warnings
  spec$prior_changes <- regression_prior_changes(spec, d$predictors)
  seal(spec, "suppose_regression_spec")
}

# Where to hold a predictor while another one changes: its center, unless a
# feature cannot be computed there. A linear predictor may be centered at zero
# while its log needs positive values. Measured values passed every feature's
# domain check, and domains have no gaps, so their middle always works.
regression_reference_value <- function(spec, derived, name, measured) {
  center <- predictor_transform_for(spec$transforms, name)$center
  own <- Filter(
    function(f) {
      f$kind %in%
        c("log", "arrhenius", "sqrt", "reciprocal") &&
        identical(f$predictors[1], name)
    },
    derived
  )
  usable <- tryCatch(
    {
      for (feature in own) {
        evaluate_derived_feature(
          feature,
          stats::setNames(list(center), name),
          spec$transforms
        )
      }
      TRUE
    },
    suppose_error = function(e) FALSE
  )
  if (usable) center else mean(range(measured))
}

regression_reference_row <- function(spec, model, predictors) {
  names <- model$source_predictors
  stats::setNames(
    lapply(names, function(name) {
      regression_reference_value(
        spec,
        model$derived,
        name,
        predictors[[name]]
      )
    }),
    names
  )
}

# Nested models share their priors, so the last model shows them all. Models that
# are not nested each imply their own changes, and each needs review.
regression_prior_changes <- function(spec, predictors) {
  shown <- if (identical(spec$comparison_type, "non_nested")) {
    seq_along(spec$models)
  } else {
    length(spec$models)
  }
  unlist(
    lapply(shown, function(k) {
      regression_model_prior_changes(
        spec,
        spec$models[[k]],
        spec$priors[[k]],
        predictors
      )
    }),
    recursive = FALSE
  )
}

regression_model_prior_changes <- function(spec, model, prior, predictors) {
  ot <- model$outcome_transform %||% outcome_transform("none")
  change_units <- if (outcome_transform_is_active(ot)) {
    sprintf("modeled scale (%s of %s)", ot$label, spec$units)
  } else {
    spec$units
  }
  ref_row <- regression_reference_row(spec, model, predictors)
  evaluate_change <- function(
    name,
    from,
    to,
    overrides = list(),
    conditioning = NULL,
    interpretation = NULL
  ) {
    tr <- predictor_transform_for(spec$transforms, name)
    row_from <- ref_row
    row_to <- ref_row
    for (nm in names(overrides)) {
      row_from[[nm]] <- overrides[[nm]]
      row_to[[nm]] <- overrides[[nm]]
    }
    row_from[[name]] <- from
    row_to[[name]] <- to
    pair <- stats::setNames(
      lapply(model$source_predictors, function(nm) {
        c(row_from[[nm]], row_to[[nm]])
      }),
      model$source_predictors
    )
    design <- regression_design_matrix(pair, spec, model$label)
    contrast <- drop(design[2, ] - design[1, ])
    location <- sum(contrast * prior$mean)
    scale <- sqrt(max(
      0,
      sum(contrast^2 * prior$v_diagonal) * prior$rate / prior$shape
    ))
    interval <- location +
      stats::qt(c(0.05, 0.95), df = 2 * prior$shape) * scale
    list(
      model = model$label,
      predictor = name,
      from = from,
      to = to,
      predictor_units = tr$units,
      conditioning = conditioning,
      mean = location,
      lower = interval[1],
      upper = interval[2],
      units = change_units,
      probability = 0.9,
      interpretation = interpretation %||%
        "Prior change in the population mean, holding other predictors fixed. Excludes new-measurement noise; not a causal effect or a guarantee of joint predictor support."
    )
  }
  changes <- list()
  for (name in model$source_predictors) {
    limits <- unname(range(predictors[[name]]))
    midpoint <- mean(limits)
    has_quad <- any(vapply(
      model$derived,
      function(f) {
        identical(f$kind, "quadratic") && identical(f$predictors[1], name)
      },
      logical(1)
    ))
    partners <- unique(unlist(lapply(
      Filter(
        function(f) identical(f$kind, "interaction") && name %in% f$predictors,
        model$derived
      ),
      function(f) setdiff(f$predictors, name)
    )))
    if (!has_quad && !length(partners)) {
      changes[[length(changes) + 1L]] <- evaluate_change(
        name,
        limits[1],
        limits[2]
      )
      next
    }
    if (has_quad) {
      changes[[length(changes) + 1L]] <- evaluate_change(
        name,
        limits[1],
        midpoint,
        conditioning = "lower half of observed range (curvature active)",
        interpretation = "Conditional prior change across the lower half of the predictor range with quadratic curvature included. Excludes new-measurement noise."
      )
      changes[[length(changes) + 1L]] <- evaluate_change(
        name,
        midpoint,
        limits[2],
        conditioning = "upper half of observed range (curvature active)",
        interpretation = "Conditional prior change across the upper half of the predictor range with quadratic curvature included. Excludes new-measurement noise."
      )
    }
    for (partner in partners) {
      p_tr <- predictor_transform_for(spec$transforms, partner)
      p_limits <- unname(range(predictors[[partner]]))
      changes[[length(changes) + 1L]] <- evaluate_change(
        name,
        limits[1],
        limits[2],
        overrides = stats::setNames(list(p_limits[1]), partner),
        conditioning = sprintf(
          "%s = %s %s (low)",
          partner,
          format(p_limits[1], digits = 4, trim = TRUE),
          p_tr$units
        ),
        interpretation = "Conditional prior slope across the predictor range when the interacting partner is at its low observed value. Excludes new-measurement noise."
      )
      changes[[length(changes) + 1L]] <- evaluate_change(
        name,
        limits[1],
        limits[2],
        overrides = stats::setNames(list(p_limits[2]), partner),
        conditioning = sprintf(
          "%s = %s %s (high)",
          partner,
          format(p_limits[2], digits = 4, trim = TRUE),
          p_tr$units
        ),
        interpretation = "Conditional prior slope across the predictor range when the interacting partner is at its high observed value. Excludes new-measurement noise."
      )
    }
  }
  changes
}

regression_posterior <- function(design, y, prior) {
  precision <- diag(1 / prior$v_diagonal)
  v <- chol2inv(chol(precision + crossprod(design)))
  v[v == 0] <- 0
  m <- drop(v %*% (precision %*% prior$mean + crossprod(design, y)))
  residual <- y - drop(design %*% m)
  delta <- m - prior$mean
  rate <- prior$rate + (sum(residual^2) + sum(delta^2 / prior$v_diagonal)) / 2
  shape <- prior$shape + length(y) / 2
  if (!all(is.finite(c(v, m, rate, shape))) || rate <= 0) {
    abort_suppose(
      "Regression exceeds the numerical range; no fit was retained.",
      "computation"
    )
  }
  list(mean = m, v = v, shape = shape, rate = rate)
}

regression_predict_rows <- function(mean, v, shape, rate, design, ids) {
  mu <- drop(design %*% mean)
  variance_factor <- rowSums((design %*% v) * design)
  if (any(variance_factor < -1e-8)) {
    abort_suppose("Invalid predictive variance.", "computation")
  }
  mean_scale <- sqrt(pmax(0, variance_factor) * rate / shape)
  outcome_scale <- sqrt((1 + pmax(0, variance_factor)) * rate / shape)
  quantile <- stats::qt(0.95, 2 * shape)
  if (!all(is.finite(c(mu, mean_scale, outcome_scale, quantile)))) {
    abort_suppose(
      "Predictive calculation exceeds the numerical range.",
      "computation"
    )
  }
  lapply(seq_along(mu), function(i) {
    row <- list(
      observation_id = ids[i],
      mean = mu[i],
      df = 2 * shape,
      mean_scale = mean_scale[i],
      outcome_scale = outcome_scale[i],
      mean_lower = mu[i] - quantile * mean_scale[i],
      mean_upper = mu[i] + quantile * mean_scale[i],
      outcome_lower = mu[i] - quantile * outcome_scale[i],
      outcome_upper = mu[i] + quantile * outcome_scale[i]
    )
    if (!all(is.finite(unlist(row[-1], use.names = FALSE)))) {
      abort_suppose(
        "Predictive intervals exceed the numerical range.",
        "computation"
      )
    }
    row
  })
}

#' Fit and check a reviewed regression specification
#'
#' Posterior parameters and leave-one-out predictions use exact conjugate
#' calculations. Posterior predictive checks draw the shared variance and joint
#' coefficient vector, then replicate all outcomes together. No MCMC is used.
#' Leave-one-out fits hold priors and predictor transformations fixed in every
#' fold.
#'
#' @param x A record.
#' @param spec A result from [regression_prior()].
#' @param independent Explicit assertion of independent measurement units.
#'   Repeated batch/specimen pairs are rejected even with this assertion.
#' @param reviewed Explicit confirmation of reviewing the new prior assumptions.
#' @param draws Number of joint posterior predictive replicates (200 to 5000).
#' @param seed Reproducible predictive-check seed; does not alter the caller RNG.
#' @return A sealed `suppose_regression` with exact fits, predictive checks,
#'   and optional paired leave-one-out comparison. No result is retained
#'   automatically.
#' @export
fit_regression <- function(
  x,
  spec,
  independent = FALSE,
  reviewed = FALSE,
  draws = 1000,
  seed = 1
) {
  validate_record(x)
  check_seal(spec, "suppose_regression_spec")
  if (!identical(spec$basis_id, proposal_basis_id(x))) {
    abort_suppose(
      "The record changed. Preview regression priors again.",
      "stale"
    )
  }
  if (!isTRUE(independent) || !isTRUE(reviewed)) {
    abort_suppose(
      "Review the prior assumptions and confirm independent measurement units before fitting.",
      "review"
    )
  }
  check_count(draws, "draws", 200, 5000)
  check_count(seed, "seed", 0, .Machine$integer.max)
  d <- regression_dataset(x, spec$design_id)
  specimen <- vapply(
    d$evidence$data$rows,
    function(r) object_id(list(r$batch, r$specimen)),
    character(1)
  )
  if (anyDuplicated(specimen)) {
    abort_suppose(
      "Repeated specimens require a dependence model.",
      "independence"
    )
  }
  fits <- lapply(seq_along(spec$priors), function(k) {
    prior <- spec$priors[[k]]
    model <- spec$models[[k]]
    design <- regression_design_matrix(d$predictors, spec, prior$label)
    p <- ncol(design)
    min_n <- max(6L, p + 3L)
    if (length(d$y) < min_n) {
      abort_suppose(
        "Model {.val {prior$label}} has {p} parameters and requires at least {min_n} complete observations (found {length(d$y)}).",
        "design"
      )
    }
    if (qr(design)$rank < p) {
      abort_suppose(
        "Selected terms for {.val {prior$label}} are collinear; review the model before fitting.",
        "design"
      )
    }
    ot <- model$outcome_transform %||% outcome_transform("none")
    has_ot <- outcome_transform_is_active(ot)
    check_positive_outcomes(d$y, ot)
    fitted_lambda <- if (!has_ot) {
      NULL
    } else if (isTRUE(ot$learned)) {
      estimate_box_cox_lambda(design, d$y, bounds = ot$bounds)
    } else {
      ot$lambda
    }
    y_modeled <- if (has_ot) box_cox_forward(d$y, fitted_lambda) else d$y
    post <- regression_posterior(design, y_modeled, prior)
    z_predictions <- regression_predict_rows(
      post$mean,
      post$v,
      post$shape,
      post$rate,
      design,
      d$ids
    )
    domain_warning <- NULL
    max_domain_violation_rate <- 0
    if (has_ot) {
      bt <- regression_backtransform_rows(
        z_predictions,
        fitted_lambda,
        draws = max(2000L, draws),
        seed = seed
      )
      predictions <- bt$rows
      domain_warning <- bt$domain_warning
      max_domain_violation_rate <- bt$max_domain_violation_rate
    } else {
      predictions <- z_predictions
    }
    prior_scale_warning <- if (has_ot && isTRUE(ot$learned)) {
      learned_scale_warning(
        y_modeled,
        regression_predict_rows(
          prior$mean,
          diag(prior$v_diagonal),
          prior$shape,
          prior$rate,
          design,
          d$ids
        ),
        prior,
        fitted_lambda
      )
    }
    fold_lambdas <- numeric()
    loo <- lapply(seq_along(d$y), function(i) {
      fold_design <- design[-i, , drop = FALSE]
      if (qr(fold_design)$rank < p) {
        abort_suppose(
          "Leaving out observation {.val {d$ids[i]}} makes the {.val {prior$label}} design matrix rank-deficient; review leverage or simplify the model before fitting.",
          "design"
        )
      }
      if (has_ot && isTRUE(ot$learned)) {
        lam_i <- estimate_box_cox_lambda(
          fold_design,
          d$y[-i],
          bounds = ot$bounds
        )
        fold_lambdas[i] <<- lam_i
        z_train <- box_cox_forward(d$y[-i], lam_i)
        z_test <- box_cox_forward(d$y[i], lam_i)
      } else if (has_ot) {
        lam_i <- fitted_lambda
        z_train <- y_modeled[-i]
        z_test <- y_modeled[i]
      } else {
        lam_i <- NULL
        z_train <- d$y[-i]
        z_test <- d$y[i]
      }
      fold <- regression_posterior(fold_design, z_train, prior)
      pred <- regression_predict_rows(
        fold$mean,
        fold$v,
        fold$shape,
        fold$rate,
        design[i, , drop = FALSE],
        d$ids[i]
      )[[1]]
      lpd_modeled <- stats::dt(
        (z_test - pred$mean) / pred$outcome_scale,
        df = pred$df,
        log = TRUE
      ) -
        log(pred$outcome_scale)
      if (has_ot) {
        jac <- box_cox_jacobian(d$y[i], lam_i)
        log_reachable <- box_cox_log_reachable(
          pred$mean,
          pred$outcome_scale,
          pred$df,
          lam_i
        )
        pred$log_score_modeled <- lpd_modeled
        pred$jacobian <- jac
        pred$log_reachable <- log_reachable
        pred$log_score <- lpd_modeled + jac - log_reachable
        if (isTRUE(ot$learned)) {
          pred$fold_lambda <- lam_i
        }
      } else {
        pred$log_score <- lpd_modeled
      }
      pred
    })
    scores <- vapply(loo, `[[`, numeric(1), "log_score")
    if (!all(is.finite(scores))) {
      abort_suppose(
        "Leave-one-out prediction failed; no comparison was retained.",
        "computation"
      )
    }
    q <- stats::qt(0.95, 2 * post$shape)
    coefficients <- lapply(seq_along(prior$terms), function(i) {
      scale <- sqrt(post$v[i, i] * post$rate / post$shape)
      list(
        term = prior$terms[i],
        kind = prior$term_kinds[i],
        mean = post$mean[i],
        lower = post$mean[i] - q * scale,
        upper = post$mean[i] + q * scale
      )
    })
    fitted_ot <- if (!has_ot) {
      ot
    } else if (isTRUE(ot$learned)) {
      structure(
        list(
          type = "suppose_outcome_transform",
          kind = "box_cox_learned",
          lambda = fitted_lambda,
          bounds = ot$bounds,
          learned = TRUE,
          label = sprintf(
            "learned Box-Cox (lambda_hat = %.4g, fold range [%.4g, %.4g])",
            fitted_lambda,
            min(fold_lambdas),
            max(fold_lambdas)
          ),
          fold_lambdas = unname(fold_lambdas),
          fold_lambda_range = unname(range(fold_lambdas)),
          fold_lambda_sd = stats::sd(fold_lambdas)
        ),
        class = c("suppose_outcome_transform", "list")
      )
    } else {
      ot
    }
    ppc_d <- list(y = y_modeled, predictors = d$predictors)
    list(
      label = prior$label,
      source_predictors = model$source_predictors,
      model_terms = model$model_terms,
      derived = model$derived,
      outcome_transform = fitted_ot,
      domain_warning = domain_warning,
      prior_scale_warning = prior_scale_warning,
      max_domain_violation_rate = max_domain_violation_rate,
      terms = prior$terms,
      posterior = list(
        mean = post$mean,
        v = lapply(seq_len(nrow(post$v)), function(i) unname(post$v[i, ])),
        shape = post$shape,
        rate = post$rate
      ),
      coefficients = coefficients,
      noise = list(
        lower = sqrt(1 / stats::qgamma(0.95, post$shape, rate = post$rate)),
        median = sqrt(1 / stats::qgamma(0.5, post$shape, rate = post$rate)),
        upper = sqrt(1 / stats::qgamma(0.05, post$shape, rate = post$rate))
      ),
      predictions = predictions,
      loo = loo,
      elpd = sum(scores),
      checks = regression_ppc(
        ppc_d,
        design,
        post,
        draws,
        seed,
        modeled_scale = has_ot
      ),
      computation = if (!has_ot) {
        "Exact normal/inverse-gamma conditioning and exact leave-one-out refits. No sampler convergence diagnostics apply."
      } else if (isTRUE(ot$learned)) {
        "Exact normal/inverse-gamma conditioning on the learned Box-Cox scale with Jacobian-adjusted original-scale LOO; lambda_-i is re-estimated strictly inside every LOO fold from training outcomes only."
      } else {
        "Exact normal/inverse-gamma conditioning on the fixed Box-Cox transformed scale with Jacobian-adjusted original-scale LOO. No sampler convergence diagnostics apply."
      }
    )
  })
  comparison <- NULL
  if (length(fits) == 2L) {
    difference <- vapply(fits[[2]]$loo, `[[`, numeric(1), "log_score") -
      vapply(fits[[1]]$loo, `[[`, numeric(1), "log_score")
    comparison <- list(
      comparison_type = spec$comparison_type,
      extended_minus_baseline = sum(difference),
      paired_se = sqrt(length(difference) * stats::var(difference)),
      pointwise = as.list(stats::setNames(difference, d$ids)),
      interpretation = "Positive values favor the extended model for leave-one-out prediction of exchangeable observations. The paired standard error is approximate, especially with small samples or influential points. An improved LOO score is not a discovered mechanism, a posterior model probability, an independent prospective test, or protection against repeated model-search selection bias."
    )
  }
  search_history <- regression_evidence_search_history(
    x,
    spec$evidence_id,
    adding_models = length(fits),
    adding_comparison = !is.null(comparison)
  )
  seal(
    list(
      spec = spec,
      fits = fits,
      comparison = comparison,
      search_history = search_history,
      observed = as.list(stats::setNames(d$y, d$ids)),
      predictor_values = d$predictors,
      independent = TRUE,
      reviewed = TRUE,
      draws = draws,
      seed = seed,
      method = "normal-inverse-gamma-regression-v2",
      created_at = now_utc()
    ),
    "suppose_regression"
  )
}

regression_ppc_contrast <- function(target, basis) {
  fit <- stats::lm.fit(basis, target)
  res <- fit$residuals
  if (!all(is.finite(res)) || stats::sd(res) <= 1e-10) {
    return(NULL)
  }
  res
}

regression_ppc <- function(
  d,
  design,
  post,
  draws,
  seed,
  modeled_scale = FALSE
) {
  withr::with_seed(seed, {
    n <- length(d$y)
    p <- ncol(design)
    noise <- sqrt(1 / stats::rgamma(draws, post$shape, rate = post$rate))
    beta <- sweep(
      matrix(stats::rnorm(draws * p), draws, p) %*% chol(post$v),
      1,
      noise,
      `*`
    )
    beta <- sweep(beta, 2, post$mean, `+`)
    mu <- beta %*% t(design)
    replicated <- mu + matrix(stats::rnorm(draws * n), draws, n) * noise
    observed_residual <- matrix(d$y, draws, n, byrow = TRUE) - mu
    replicated_residual <- replicated - mu
    statistics <- list(
      mean = list(
        observed = rep(mean(d$y), draws),
        replicated = rowMeans(replicated)
      ),
      spread = list(
        observed = rep(stats::sd(d$y), draws),
        replicated = apply(replicated, 1, stats::sd)
      ),
      largest_residual = list(
        observed = apply(abs(observed_residual / noise), 1, max),
        replicated = apply(abs(replicated_residual / noise), 1, max)
      )
    )
    pred_names <- names(d$predictors)
    z_preds <- stats::setNames(
      lapply(pred_names, function(name) {
        vals <- d$predictors[[name]]
        s <- stats::sd(vals)
        if (!is.finite(s) || s <= 0) NULL else (vals - mean(vals)) / s
      }),
      pred_names
    )
    for (name in pred_names) {
      values <- d$predictors[[name]]
      statistics[[paste0("residual_pattern_", name)]] <- list(
        upper_only = TRUE,
        observed = apply(observed_residual, 1, function(r) {
          abs(stats::cor(r, values))
        }),
        replicated = apply(replicated_residual, 1, function(r) {
          abs(stats::cor(r, values))
        })
      )
    }
    # Omitted curvature checks: residual correlation with orthogonalized z^2.
    for (name in pred_names) {
      z <- z_preds[[name]]
      if (is.null(z)) {
        next
      }
      quad <- regression_ppc_contrast(z^2, cbind(1, z))
      if (is.null(quad)) {
        next
      }
      statistics[[paste0("residual_curvature_", name)]] <- list(
        upper_only = TRUE,
        observed = apply(observed_residual, 1, function(r) {
          abs(stats::cor(r, quad))
        }),
        replicated = apply(replicated_residual, 1, function(r) {
          abs(stats::cor(r, quad))
        })
      )
    }
    # Omitted pairwise interaction checks: residual correlation with orthogonalized z1 * z2.
    if (length(pred_names) >= 2L) {
      for (i in seq_len(length(pred_names) - 1L)) {
        for (j in seq.int(i + 1L, length(pred_names))) {
          a <- pred_names[i]
          b <- pred_names[j]
          za <- z_preds[[a]]
          zb <- z_preds[[b]]
          if (is.null(za) || is.null(zb)) {
            next
          }
          inter <- regression_ppc_contrast(za * zb, cbind(1, za, zb))
          if (is.null(inter)) {
            next
          }
          # Predictor names can contain "_" but never ":".
          statistics[[paste0("residual_interaction_", a, ":", b)]] <- list(
            upper_only = TRUE,
            observed = apply(observed_residual, 1, function(r) {
              abs(stats::cor(r, inter))
            }),
            replicated = apply(replicated_residual, 1, function(r) {
              abs(stats::cor(r, inter))
            })
          )
        }
      }
    }
    lapply(names(statistics), function(name) {
      s <- statistics[[name]]
      if (!all(is.finite(c(s$observed, s$replicated)))) {
        abort_suppose(
          "A predictive check could not be computed.",
          "computation"
        )
      }
      probability <- mean(s$replicated >= s$observed)
      # A residual pattern matters when it is stronger than the model
      # reproduces. One that is weaker does not suggest an omitted effect.
      bounds <- if (isTRUE(s$upper_only)) 0.025 else c(0.025, 0.975)
      mc_interval <- unname(
        stats::binom.test(
          sum(s$replicated >= s$observed),
          draws
        )$conf.int
      )
      uncertain <- any(vapply(
        bounds,
        function(bound) {
          mc_interval[1] <= bound && mc_interval[2] >= bound
        },
        logical(1)
      ))
      list(
        statistic = name,
        observed = stats::median(s$observed),
        replicated = s$replicated,
        tail_area = probability,
        mcse = sqrt(probability * (1 - probability) / draws),
        mc_interval = mc_interval,
        resolution = 1 / draws,
        status = if (uncertain) {
          "simulation_uncertain"
        } else if (
          probability < 0.025 ||
            (!isTRUE(s$upper_only) && probability > 0.975)
        ) {
          "review_mismatch"
        } else {
          "not_flagged"
        },
        interpretation = if (isTRUE(modeled_scale)) {
          "Posterior predictive discrepancy check evaluated on the modeled (Box-Cox transformed) outcome scale, reusing fitted data. Tail areas are not model probabilities; no flag does not establish adequate fit."
        } else {
          "Posterior predictive discrepancy check, reusing fitted data. Tail areas are not model probabilities; no flag does not establish adequate fit. Monte Carlo error applies to these simulated checks, not the exact fit."
        }
      )
    })
  })
}

#' Retain a reviewed regression result and model choice
#' @param x A record.
#' @param result Result from [fit_regression()].
#' @param choice `baseline`, `extended` (if fitted), or `neither`.
#' @param author Person reviewing the results.
#' @param reason Scientific reason for the choice and remaining limitations.
#' @param reviewed Explicit confirmation that diagnostics and comparison were reviewed.
#' @param form_draft Optional original chat form draft.
#' @return A record with an append-only reviewed regression result. Earlier
#'   models, fits and prospective tests are not replaced or relabeled.
#' @export
record_regression <- function(
  x,
  result,
  choice,
  author,
  reason,
  reviewed = FALSE,
  form_draft = NULL
) {
  validate_record(x)
  check_seal(result, "suppose_regression")
  if (!isTRUE(reviewed)) {
    abort_suppose(
      "Review predictive checks and model comparisons before retaining a choice.",
      "review"
    )
  }
  if (!identical(result$spec$basis_id, proposal_basis_id(x))) {
    abort_suppose(
      "The record changed. Refit against the current record before retaining.",
      "stale"
    )
  }
  check_text(author, "author")
  check_text(reason, "reason")
  check_text(choice, "choice")
  if (
    !choice %in% c("neither", vapply(result$fits, `[[`, character(1), "label"))
  ) {
    abort_suppose("Choose one of the fitted models or neither.")
  }
  if (!is.null(form_draft)) {
    check_seal(form_draft, "suppose_form_draft")
    if (
      !identical(form_draft$form, "regression") ||
        !identical(form_draft$base_id, result$spec$basis_id)
    ) {
      abort_suppose(
        "This form draft belongs to a different regression basis.",
        "reference"
      )
    }
  }
  entry <- seal(
    list(
      result = result,
      choice = choice,
      author = author,
      reason = reason,
      form_draft = form_draft,
      created_at = now_utc()
    ),
    "suppose_regression_entry"
  )
  x$regressions <- c(x$regressions, list(entry))
  x$schema_version <- max(x$schema_version, 10L)
  validate_record(x)
  x
}

regression_evidence_search_history <- function(
  x,
  evidence_id,
  adding_models = 0L,
  adding_comparison = FALSE
) {
  prior_entries <- Filter(
    function(e) identical(e$result$spec$evidence_id, evidence_id),
    x$regressions %||% list()
  )
  prior_reviews <- length(prior_entries)
  prior_comparisons <- sum(vapply(
    prior_entries,
    function(e) !is.null(e$result$comparison),
    logical(1)
  ))
  prior_models <- sum(vapply(
    prior_entries,
    function(e) length(e$result$fits),
    integer(1)
  ))
  reviews <- prior_reviews + if (adding_models > 0L) 1L else 0L
  comparisons <- prior_comparisons + if (isTRUE(adding_comparison)) 1L else 0L
  models_fitted <- prior_models + as.integer(adding_models)
  repeated_search <- reviews >= 2L || comparisons >= 2L || models_fitted >= 3L
  warning_text <- if (repeated_search) {
    sprintf(
      "Exploratory search warning: %d regression review(s) (%d fitted models, %d LOO comparisons) have accumulated on this dataset. Repeated LOO comparisons on the same observations introduce selection bias; an improved LOO score is neither a discovered mechanism nor independent validation.",
      reviews,
      models_fitted,
      comparisons
    )
  } else {
    NULL
  }
  list(
    evidence_id = evidence_id,
    prior_reviews = prior_reviews,
    reviews = reviews,
    comparisons = comparisons,
    models_fitted = models_fitted,
    repeated_search = repeated_search,
    warning = warning_text
  )
}

regression_search_history <- function(x) {
  evidence_ids <- unique(vapply(
    x$regressions %||% list(),
    function(e) e$result$spec$evidence_id,
    character(1)
  ))
  stats::setNames(
    lapply(evidence_ids, function(id) {
      regression_evidence_search_history(x, id)
    }),
    evidence_ids
  )
}

regression_inventory <- function(x) {
  history_by_evidence <- regression_search_history(x)
  lapply(x$regressions, function(e) {
    ev_id <- e$result$spec$evidence_id
    list(
      id = e$id,
      evidence_id = ev_id,
      search_history = history_by_evidence[[ev_id]],
      choice = e$choice,
      reason = e$reason,
      author = e$author,
      independent_units_confirmed = e$result$independent,
      revision = e$result$spec$revision,
      source_predictors = regression_spec_source_predictors(e$result$spec),
      comparison_type = e$result$spec$comparison_type,
      assumptions = e$result$spec$assumptions,
      settings = e$result$spec$settings,
      transforms = e$result$spec$transforms,
      comparison = e$result$comparison,
      fits = lapply(e$result$fits, function(f) {
        list(
          label = f$label,
          source_predictors = regression_fit_source_predictors(f),
          model_terms = f$model_terms %||% f$terms[-1],
          derived = f$derived %||% list(),
          outcome_transform = regression_fit_outcome_transform(f),
          domain_warning = f$domain_warning,
          prior_scale_warning = f$prior_scale_warning,
          terms = f$terms,
          coefficients = f$coefficients,
          noise = f$noise,
          elpd = f$elpd,
          computation = f$computation,
          checks = lapply(f$checks, function(c) {
            c[setdiff(names(c), "replicated")]
          })
        )
      })
    )
  })
}

#' Predict new cases with a fitted regression
#'
#' Accepts original measured `source_predictors` in original units and applies
#' the fitted frozen transformations without recalibration. Domain restrictions
#' for any derived features (for example `x > 0` for log or reciprocal, `x >= 0`
#' for sqrt, or `T_K > 0` for Arrhenius) are validated early. Intervals are
#' marginal central 90% intervals for uncertain means and single future
#' outcomes; they are not simultaneous intervals or a frozen prospective test.
#'
#' @param x A result from [fit_regression()].
#' @param data Data frame containing exactly the selected model's original
#'   measured `source_predictors` in their original units; one to 500 cases.
#' @param model Fitted model label; defaults to the last fitted model.
#' @param draws Number of draws used to back-transform intervals when an outcome
#'   transform is active (200 to 10000; default 2000).
#' @param seed Reproducible seed for outcome-transform back-transformation draws;
#'   does not alter the caller RNG.
#' @return A list with fit/model references, source predictors, model terms,
#'   units, predictive rows, per-predictor flags for values outside the
#'   observed predictor ranges, and (for outcome-transformed models)
#'   `outcome_transform`, `max_domain_violation_rate`, and `domain_warning`.
#'   No outcomes are observed or assessments recorded by this function.
#' @export
predict_regression <- function(
  x,
  data,
  model = utils::tail(x$fits, 1)[[1]]$label,
  draws = 2000L,
  seed = 1L
) {
  check_seal(x, "suppose_regression")
  check_text(model, "model")
  check_count(draws, "draws", 200, 10000)
  check_count(seed, "seed", 0, .Machine$integer.max)
  fits <- Filter(function(f) identical(f$label, model), x$fits)
  if (length(fits) != 1L) {
    abort_suppose("Select a fitted model label.")
  }
  f <- fits[[1]]
  ot <- regression_fit_outcome_transform(f)
  has_ot <- outcome_transform_is_active(ot)
  fields <- regression_fit_source_predictors(f)
  if (
    !is.data.frame(data) ||
      nrow(data) < 1L ||
      nrow(data) > 500L ||
      anyDuplicated(names(data)) ||
      !setequal(names(data), fields)
  ) {
    abort_suppose(
      "Supply one to 500 cases with exactly the selected model's source predictor columns ({.val {fields}})."
    )
  }
  for (field in fields) {
    if (!is.numeric(data[[field]]) || !all(is.finite(data[[field]]))) {
      abort_suppose(
        "New predictor values must be finite numbers in the original units."
      )
    }
  }
  design <- regression_design_matrix(data, x$spec, model)
  p <- f$posterior
  z_rows <- regression_predict_rows(
    p$mean,
    do.call(rbind, p$v),
    p$shape,
    p$rate,
    design,
    paste0("case", seq_len(nrow(data)))
  )
  domain_warning <- NULL
  max_domain_violation_rate <- 0
  if (has_ot) {
    bt <- regression_backtransform_rows(
      z_rows,
      ot$lambda,
      draws = draws,
      seed = seed
    )
    rows <- bt$rows
    domain_warning <- bt$domain_warning
    max_domain_violation_rate <- bt$max_domain_violation_rate
  } else {
    rows <- z_rows
  }
  for (i in seq_along(rows)) {
    outside_flags <- vapply(
      fields,
      function(field) {
        limits <- range(x$predictor_values[[field]])
        data[[field]][i] < limits[1] || data[[field]][i] > limits[2]
      },
      logical(1)
    )
    rows[[i]]$outside_observed_range <- any(outside_flags)
    rows[[i]]$outside_predictors <- unname(fields[outside_flags])
    rows[[i]]$predictors <- as.list(data[i, fields, drop = FALSE])
  }
  list(
    fit_id = x$id,
    model = model,
    source_predictors = fields,
    model_terms = f$model_terms %||% f$terms[-1],
    outcome_transform = ot,
    max_domain_violation_rate = max_domain_violation_rate,
    domain_warning = domain_warning,
    units = x$spec$units,
    rows = rows,
    interpretation = if (has_ot) {
      sprintf(
        "Marginal model predictions back-transformed to original units (%s) via draws under %s. Outside-range flags do not certify interpolation support, causal meaning or prospective validation.",
        x$spec$units,
        ot$label
      )
    } else {
      "Marginal model predictions under the recorded assumptions. Outside-range flags do not certify interpolation support, causal meaning or prospective validation."
    }
  )
}
