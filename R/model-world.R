world_outcome_type <- function(x) {
  x$outcome_type %||% 'continuous'
}

world_varying_type <- function(x) {
  x$varying_type %||% 'numeric'
}

world_is_multicategory <- function(x) {
  world_outcome_type(x) %in% c('ordinal', 'categorical')
}

world_uses_schema15 <- function(x) {
  fields <- c(
    'outcome_type',
    'response_scale',
    'trials',
    'varying_type',
    'observed_levels',
    'group_scope',
    'sample_new_levels',
    'autocor_scope',
    'truncation_bounds',
    'censoring_disclosed',
    'categories',
    'threshold_category',
    'target_category'
  )
  any(fields %in% names(x))
}

# The earliest record schema that can hold this snapshot.
world_schema <- function(x) {
  if (!is.null(x$reference_model_id)) {
    18L
  } else if (world_uses_schema15(x)) {
    15L
  } else {
    14L
  }
}

#' Inspect the world implied by a fitted brms model
#'
#' Compute a portable, data-only snapshot of a univariate `brms` model at explicit
#' scenarios. Each retained draw holds expected outcomes and one simulated outcome
#' per scenario, from the same posterior draw. Scientific meaning, units and
#' applicability are supplied by the author. This does not establish causal
#' effects or empirical model adequacy.
#'
#' The model's formula is read with [brms::brmsterms()]. Supported families are
#' `gaussian` and `student` (identity or log link), `lognormal` (identity),
#' `Gamma` (log or identity), `Beta` (logit), `poisson` and `negbinomial` (log),
#' `bernoulli` and `binomial` (logit, probit or cloglog), `cumulative` (logit,
#' probit, cloglog or cauchit) and `categorical` (logit). Formulas may use
#' numeric and categorical predictors, arithmetic, `s()` smooths, formulas for
#' distributional parameters such as `sigma ~ x`, nonlinear formulas
#' (`nl = TRUE`), group-level terms, `trials()`, `cens()`, `trunc()`, and
#' temporal autocorrelation with `ar()`, `ma()`, `arma()` or `cosy()`.
#'
#' These need another prediction contract and are refused with a reason:
#' multivariate models, custom families and Stan code, responses computed inside
#' the formula such as `log(y)`, other response additions such as `weights()`,
#' special terms such as `mo()`, `gp()` and `mm()`, spatial autocorrelation,
#' prior-only fits, and fits not made by MCMC sampling.
#'
#' Predictions are conditional on the supplied inputs; they do not model their
#' distribution. The fit remains in the caller's R session and is not serialized
#' into a record.
#'
#' @section Prediction levels:
#' A model with group-level terms describes several kinds of future outcome, so
#' `group_scope` has no default. `"observed_group"` predicts for a fitted group.
#' `"new_group"` predicts for a group the model has not seen: each simulated
#' experiment happens in one such group, and its expected outcomes include that
#' group's effect. `"population_mean"` leaves group effects out.
#'
#' @section Correlated paths:
#' With `autocor_scope = "sequential_path"`, each simulated experiment is one
#' path through ordered times of a single series. `brms` returns such outcomes as
#' if they were independent when an `ar()`, `ma()` or `arma()` term does not use
#' `cov = TRUE`, so Suppose carries each outcome's residual forward itself. That
#' needs a Gaussian or Student-t model with an identity link. For any other
#' family, refit with `cov = TRUE`, and the path comes from `brms`. Paths
#' within `trunc()` bounds are not supported. `"marginal_no_autocor"` leaves the
#' autocorrelation out.
#'
#' @param model A fitted `brmsfit`.
#' @param scenarios A data frame of 2 to 101 predictor settings, with numbers or
#'   category labels. Include every predictor the prediction uses, and any
#'   variable in `trials()`.
#' @param varying Name of the predictor shown on the horizontal axis: increasing
#'   numbers, or distinct categories. Other predictors must be constant across
#'   these scenarios, except the time variable of a sequential path.
#' @param units Named character vector giving units for every predictor.
#' @param outcome_units Units of the response, or a description of its categories.
#' @param title Short name for the model.
#' @param scope Population, operating regime and interpretation of predictions.
#' @param source Provenance of the fitting data; explicitly label synthetic data.
#' @param assumptions Author-supplied scientific assumptions, as text.
#' @param training_range Observed range of a numeric `varying` in the fitting
#'   data. Defaults to the actual range. If supplied, it must match that range.
#'   Being inside a marginal fitting range does not establish applicability. For
#'   a categorical `varying`, the fitted levels are recorded instead.
#' @param threshold Meaningful response threshold in outcome units, or a
#'   probability from 0 to 1 for `bernoulli` models and proportions. Leave `NULL`
#'   for `cumulative` and `categorical` models.
#' @param lower_bound Optional scientifically impossible lower boundary.
#' @param draws Number of posterior draws to retain, from 50 to 1000.
#' @param seed Integer prediction seed.
#' @param scale For `binomial` models, show the `"proportion"` of trials or the
#'   `"count"` of events. Fitted counts are shown only when every fitted cohort
#'   matches a scenario's number of trials.
#' @param group_scope Prediction level for a model with group-level terms:
#'   `"new_group"`, `"observed_group"` or `"population_mean"`. Give one value, or
#'   a character vector named by grouping factor.
#' @param sample_new_levels How a new group's effects are drawn: `"gaussian"`
#'   from the fitted group distribution, or `"uncertainty"` from the fitted
#'   groups' own draws.
#' @param autocor_scope For a model with temporal autocorrelation,
#'   `"sequential_path"` or `"marginal_no_autocor"`. See Correlated paths.
#' @param threshold_category For `cumulative` models, the category `k` in
#'   \eqn{P(Y \ge k)}.
#' @param target_category For `categorical` models, the category `c` in
#'   \eqn{P(Y = c)}.
#' @return A sealed `suppose_model_world` containing scenarios, predictions,
#'   structure and run provenance. Open with `suppose_app(model = world)`.
#' @export
inspect_model <- function(
  model,
  scenarios,
  varying,
  units,
  outcome_units,
  title,
  scope,
  source,
  assumptions,
  training_range = NULL,
  threshold = NULL,
  lower_bound = NULL,
  draws = 400L,
  seed = 47L,
  scale = c('proportion', 'count'),
  group_scope = NULL,
  sample_new_levels = c('gaussian', 'uncertainty'),
  autocor_scope = NULL,
  threshold_category = NULL,
  target_category = NULL
) {
  rlang::check_installed('brms')
  info <- brms_introspect_model(model)
  for (arg in c(
    'varying',
    'outcome_units',
    'title',
    'scope',
    'source',
    'assumptions'
  )) {
    check_text(get(arg), arg)
  }
  check_count(draws, 'draws', 50, 1000)
  check_count(seed, 'seed', 0, .Machine$integer.max)
  if (!is.null(lower_bound)) {
    check_number(lower_bound, 'lower_bound')
  }
  if (
    !is.data.frame(scenarios) ||
      nrow(scenarios) < 2L ||
      nrow(scenarios) > 101L ||
      !ncol(scenarios) ||
      anyDuplicated(names(scenarios))
  ) {
    abort_suppose(
      'scenarios must contain 2 to 101 complete predictor rows with unique column names.'
    )
  }
  for (col in names(scenarios)) {
    v <- scenarios[[col]]
    valid_num <- is.numeric(v) && all(is.finite(v))
    valid_cat <- (is.character(v) || is.factor(v)) &&
      !anyNA(v) &&
      all(nzchar(trimws(as.character(v))))
    if (!valid_num && !valid_cat) {
      abort_suppose(
        'Scenario column {.val {col}} must contain finite numbers or nonempty category labels without missing values.'
      )
    }
  }
  check_strings(units, 'units')
  if (
    !setequal(names(units), names(scenarios)) || anyDuplicated(names(units))
  ) {
    abort_suppose('Supply named units for every scenario predictor.')
  }
  if (!varying %in% names(scenarios)) {
    abort_suppose(
      '{.arg varying} ({.val {varying}}) must be a column in {.arg scenarios}.'
    )
  }
  if (!is.data.frame(model$data) || !info$response %in% names(model$data)) {
    abort_suppose(
      'The model must retain its fitting data including response {.val {info$response}}.'
    )
  }

  cens_info <- brms_parse_cens(info$adforms, model$data)
  trunc_info <- brms_parse_trunc(info$adforms)
  trials_info <- brms_parse_trials(info$adforms, model$data, scenarios)
  group_info <- brms_resolve_group_scope(
    info,
    group_scope,
    sample_new_levels,
    model$data,
    scenarios
  )
  autocor_info <- brms_resolve_autocor_scope(info, autocor_scope, scenarios)

  # Terms left out of the prediction, and columns that only say how the outcome
  # was recorded, need no scenario values unless another term uses them too.
  used_vars <- c(
    info$fixed_vars,
    group_info$used_vars,
    autocor_info$used_vars
  )
  needed_vars <- c(used_vars, trials_info$vars)
  omitted_vars <- setdiff(
    c(group_info$unused_vars, autocor_info$unused_vars),
    needed_vars
  )
  required_predictors <- setdiff(
    info$all_vars,
    c(info$response, setdiff(cens_info$vars, needed_vars), omitted_vars)
  )
  missing_scen <- setdiff(required_predictors, names(scenarios))
  extra_scen <- setdiff(
    names(scenarios),
    union(required_predictors, omitted_vars)
  )
  if (length(missing_scen) || length(extra_scen)) {
    abort_suppose(
      c(
        '{.arg scenarios} must match the predictors required by the model formula.',
        if (length(missing_scen)) c('x' = 'Missing: {.val {missing_scen}}.'),
        if (length(extra_scen)) c('x' = 'Unexpected: {.val {extra_scen}}.')
      ),
      'scenarios'
    )
  }

  # Validate fitting data completeness for response and required predictors.
  outcome <- model$data[[info$response]]
  binary <- if (identical(info$family_key, 'bernoulli')) {
    brms_binary_outcome(outcome)
  }
  data_cols <- unique(c(info$response, required_predictors))
  if (!all(data_cols %in% names(model$data))) {
    abort_suppose(
      'The model must retain fitting data columns for the response and all formula predictors.'
    )
  }
  for (col in data_cols) {
    v <- if (col == info$response && !is.null(binary)) {
      binary$values
    } else {
      model$data[[col]]
    }
    ok_num <- is.numeric(v) && all(is.finite(v))
    ok_cat <- (is.character(v) || is.factor(v)) && !anyNA(v)
    if (!ok_num && !ok_cat) {
      abort_suppose(
        'The model fitting data column {.val {col}} must hold numbers, category labels or factor levels, with no missing or non-finite values.'
      )
    }
  }

  # Validate varying predictor (numeric or categorical) and non-varying constants.
  varying_vals <- scenarios[[varying]]
  varying_is_cat <- is.character(varying_vals) || is.factor(varying_vals)
  if (varying_is_cat) {
    if (!is.null(training_range)) {
      abort_suppose(
        '{.arg training_range} applies only to numeric {.arg varying} predictors; categorical predictors record {.field observed_levels}.'
      )
    }
    scen_levels <- as.character(varying_vals)
    if (anyDuplicated(scen_levels)) {
      abort_suppose(
        'Categorical {.arg varying} predictor {.val {varying}} must contain unique discrete levels across {.arg scenarios}.'
      )
    }
    raw_fit_v <- model$data[[varying]]
    observed_levels <- if (is.factor(raw_fit_v)) {
      levels(droplevels(raw_fit_v))
    } else {
      unique(as.character(raw_fit_v))
    }
    training_range_out <- NULL
  } else {
    if (!is.numeric(model$data[[varying]])) {
      abort_suppose(
        'Scenario predictor {.val {varying}} is numeric, but the fitting data column is categorical.'
      )
    }
    if (is.unsorted(varying_vals, strictly = TRUE)) {
      abort_suppose('The varying predictor must be strictly increasing.')
    }
    observed_range <- unname(range(model$data[[varying]]))
    training_range <- training_range %||% observed_range
    if (
      !is.numeric(training_range) ||
        length(training_range) != 2L ||
        !all(is.finite(training_range)) ||
        training_range[1] >= training_range[2]
    ) {
      abort_suppose('training_range must contain two increasing finite values.')
    }
    if (
      !isTRUE(all.equal(
        unname(training_range),
        observed_range,
        tolerance = 1e-12
      ))
    ) {
      abort_suppose(
        'training_range must match the observed range of the varying predictor in the retained fitting data.'
      )
    }
    training_range_out <- unname(training_range)
    observed_levels <- NULL
  }

  other_cols <- setdiff(names(scenarios), varying)
  if (isTRUE(autocor_info$incl_autocor)) {
    other_cols <- setdiff(other_cols, info$autocor$time_vars)
  }
  if (
    any(vapply(
      scenarios[other_cols],
      function(v) length(unique(v)) != 1L,
      logical(1)
    ))
  ) {
    abort_suppose('Only one predictor may vary in this walkthrough.')
  }

  fam <- info$family
  if (identical(fam$family, 'binomial')) {
    scale <- rlang::arg_match(scale, c('proportion', 'count'))
    outcome_type <- scale
    response_scale <- scale
  } else {
    outcome_type <- info$family_spec$outcome_type
    response_scale <- NULL
  }
  is_multi <- outcome_type %in% c('ordinal', 'categorical')
  if (is_multi) {
    if (!is.null(threshold)) {
      abort_suppose(
        "Multi-category {.val {fam$family}} models use {.arg {if (outcome_type == 'ordinal') 'threshold_category' else 'target_category'}} rather than a numeric {.arg threshold}."
      )
    }
    if (identical(outcome_type, 'ordinal')) {
      check_text(threshold_category, 'threshold_category')
      if (!is.null(target_category)) {
        abort_suppose(
          '{.val cumulative} ordinal models use {.arg threshold_category}, not {.arg target_category}.'
        )
      }
    } else {
      check_text(target_category, 'target_category')
      if (!is.null(threshold_category)) {
        abort_suppose(
          '{.val categorical} models use {.arg target_category}, not {.arg threshold_category}.'
        )
      }
    }
  } else {
    if (!is.null(threshold_category) || !is.null(target_category)) {
      abort_suppose(
        '{.arg threshold_category} and {.arg target_category} apply only to {.val cumulative} and {.val categorical} models.'
      )
    }
    if (is.null(threshold)) {
      abort_suppose('Supply a finite numeric {.arg threshold}.')
    }
    check_number(threshold, 'threshold')
    if (
      outcome_type %in%
        c('binary', 'proportion') &&
        (threshold < 0 || threshold > 1)
    ) {
      abort_suppose(
        'For {.val {outcome_type}} outcomes, {.arg threshold} must lie between 0 and 1 (supplied {threshold}).',
        'threshold'
      )
    }
  }

  total <- brms::ndraws(model)
  if (total < draws) {
    abort_suppose('The model has fewer retained draws than requested.')
  }

  lagged_path <- isTRUE(autocor_info$incl_autocor) && info$autocor$lagged
  # brms checks every column it is given, so pass only those a prediction uses. A
  # lagged path is simulated here, and its series may be one the model never saw.
  unused_vars <- c(
    omitted_vars,
    if (lagged_path) {
      setdiff(autocor_info$used_vars, c(info$fixed_vars, group_info$used_vars))
    }
  )
  newdata <- scenarios[setdiff(names(scenarios), unused_vars)]
  pred_args <- list()
  if (group_info$has_groups) {
    pred_args$re_formula <- group_info$re_formula
    pred_args$allow_new_levels <- group_info$allow_new_levels
    if (isTRUE(group_info$allow_new_levels)) {
      pred_args$sample_new_levels <- group_info$sample_new_levels
    }
  }
  if (autocor_info$present) {
    pred_args$incl_autocor <- autocor_info$incl_autocor
  }

  result <- tryCatch(
    withr::with_seed(seed, {
      ids <- sort(sample.int(total, draws))
      c(
        list(ids = ids),
        brms_predict_scenarios(
          model,
          newdata,
          ids,
          pred_args,
          lagged_path = lagged_path
        )
      )
    }),
    error = function(e) {
      abort_suppose(
        'Prediction failed; no snapshot was retained.',
        'prediction',
        parent = e
      )
    }
  )

  # Validate and normalize predicted arrays.
  categories <- NULL
  if (is_multi) {
    ep <- result$expected
    fu <- result$future
    if (
      !is.array(ep) ||
        length(dim(ep)) != 3L ||
        !identical(dim(ep)[1:2], c(as.integer(draws), nrow(scenarios))) ||
        dim(ep)[3] < 2L ||
        !all(is.finite(ep))
    ) {
      abort_suppose(
        'Multi-category models require a finite 3D [draws, scenarios, K] posterior_epred array.',
        'prediction'
      )
    }
    k_cats <- dim(ep)[3]
    categories <- dimnames(ep)[[3]]
    if (is.null(categories) || length(categories) != k_cats) {
      resp_vals <- model$data[[info$response]]
      categories <- if (is.factor(resp_vals)) {
        levels(resp_vals)
      } else {
        as.character(sort(unique(resp_vals)))
      }
    }
    if (length(categories) != k_cats || anyDuplicated(categories)) {
      abort_suppose(
        'Could not align 3D category probability labels with model response categories.',
        'prediction'
      )
    }
    if (any(ep < -1e-6 | ep > 1 + 1e-6)) {
      abort_suppose(
        'Multi-category posterior_epred probabilities must lie in [0, 1].',
        'prediction'
      )
    }
    sums <- apply(ep, c(1, 2), sum)
    if (any(abs(sums - 1) > 1e-4)) {
      abort_suppose(
        'Multi-category posterior_epred probabilities must sum to 1 for every draw and scenario.',
        'prediction'
      )
    }
    if (
      !is.matrix(fu) ||
        !identical(dim(fu), c(as.integer(draws), nrow(scenarios))) ||
        anyNA(fu)
    ) {
      abort_suppose(
        'Multi-category models require a complete [draws, scenarios] discrete posterior_predict matrix.',
        'prediction'
      )
    }
    if (is.numeric(fu)) {
      if (any(fu < 1 | fu > k_cats | fu != floor(fu))) {
        abort_suppose(
          'Simulated multi-category class indices fall outside 1..K.',
          'prediction'
        )
      }
      future_out <- lapply(seq_len(draws), function(i) {
        unname(categories[as.integer(fu[i, ])])
      })
    } else {
      fu_ch <- matrix(as.character(fu), nrow = draws, ncol = nrow(scenarios))
      if (!all(fu_ch %in% categories)) {
        abort_suppose(
          'Simulated multi-category class labels do not match model categories.',
          'prediction'
        )
      }
      future_out <- lapply(seq_len(draws), function(i) unname(fu_ch[i, ]))
    }
    if (identical(outcome_type, 'ordinal')) {
      if (!threshold_category %in% categories) {
        abort_suppose(
          '{.arg threshold_category} ({.val {threshold_category}}) must be one of the ordered model categories: {.val {categories}}.',
          'category'
        )
      }
    } else {
      if (!target_category %in% categories) {
        abort_suppose(
          '{.arg target_category} ({.val {target_category}}) must be one of the model categories: {.val {categories}}.',
          'category'
        )
      }
    }
    expected_out <- lapply(seq_len(draws), function(i) {
      lapply(seq_len(nrow(scenarios)), function(j) {
        unname(as.numeric(ep[i, j, ]))
      })
    })
  } else {
    for (name in c('expected', 'future')) {
      a <- result[[name]]
      if (
        !is.matrix(a) ||
          !identical(dim(a), c(as.integer(draws), nrow(scenarios))) ||
          !all(is.finite(a))
      ) {
        abort_suppose(
          'The adapter requires finite draws by scenarios prediction matrices (brms may not support finite expectations for this truncated/family combination).',
          'prediction'
        )
      }
    }
    ep_mat <- result$expected
    fu_mat <- result$future
    if (trunc_info$present) {
      if (
        (!is.null(trunc_info$lb) &&
          (any(ep_mat < trunc_info$lb - 1e-6) ||
            any(fu_mat < trunc_info$lb - 1e-6))) ||
          (!is.null(trunc_info$ub) &&
            (any(ep_mat > trunc_info$ub + 1e-6) ||
              any(fu_mat > trunc_info$ub + 1e-6)))
      ) {
        abort_suppose(
          'Truncated predictions fell outside the declared truncation bounds.',
          'prediction'
        )
      }
    }
    if (
      identical(fam$family, 'binomial') &&
        identical(response_scale, 'proportion')
    ) {
      ep_mat <- sweep(ep_mat, 2, trials_info$values, '/')
      fu_mat <- sweep(fu_mat, 2, trials_info$values, '/')
    }
    expected_out <- lapply(seq_len(draws), function(i) unname(ep_mat[i, ]))
    future_out <- lapply(seq_len(draws), function(i) unname(fu_mat[i, ]))
  }

  # Structural commitments.
  truncated_at_zero <- !is.null(trunc_info$lb) && trunc_info$lb >= 0
  has_dpar_dispersion <- length(info$aux_dpars) > 0L
  structure_text <- c(
    paste('Response formula:', info$formula_text),
    paste('Likelihood:', fam$family, '; link:', fam$link),
    if (length(info$smooths)) {
      paste('Smooth term(s):', paste(info$smooths, collapse = '; '))
    },
    if (info$is_nl && length(info$nl_formulas)) {
      paste(
        'Nonlinear parameter formula(s) (nl = TRUE):',
        paste(info$nl_formulas, collapse = '; ')
      )
    },
    if (has_dpar_dispersion) {
      paste(
        'Distributional subformula(s) (varying dispersion/shape across scenarios):',
        paste(info$dpar_formulas, collapse = '; ')
      )
    },
    'Predictions condition on the supplied inputs; predictor frequencies are not modeled.',
    if (isTRUE(autocor_info$incl_autocor)) {
      paste0(
        sprintf(
          'Temporal autocorrelation (%s, sequential_path): each simulated experiment is one correlated sequential trajectory through the ordered scenarios, not independent rows.',
          paste(info$autocor$kinds, collapse = ', ')
        ),
        if (info$autocor$lagged) {
          ' A path starts with no earlier residual, and lags count rows, so space the scenarios as the fitted series was spaced.'
        },
        if (info$family_key %in% c('gaussian', 'student')) {
          ' Expected outcomes average over such paths.'
        } else {
          " Expected outcomes follow each path's own residuals."
        }
      )
    } else {
      'Each simulated experiment uses one shared parameter draw and conditionally independent outcomes at the supplied rows.'
    },
    if (autocor_info$present && !isTRUE(autocor_info$incl_autocor)) {
      sprintf(
        'Temporal autocorrelation (%s) is omitted from these scenario predictions (marginal_no_autocor).',
        paste(info$autocor$kinds, collapse = ', ')
      )
    }
  )
  if (fam$family == 'gaussian') {
    structure_text <- c(
      structure_text,
      paste(
        if (truncated_at_zero) {
          'The Gaussian likelihood is truncated, so it does not permit negative outcomes.'
        } else {
          'The Gaussian likelihood permits negative outcomes.'
        },
        if (has_dpar_dispersion) {
          'Residual dispersion varies according to the modeled distributional subformula(s).'
        } else {
          'It uses a common residual SD across these scenarios.'
        }
      )
    )
  } else if (fam$family == 'lognormal') {
    structure_text <- c(
      structure_text,
      if (has_dpar_dispersion) {
        'The lognormal likelihood requires positive outcomes; log-scale dispersion varies across scenarios. Expected outcomes include the lognormal mean adjustment.'
      } else {
        'The lognormal likelihood requires positive outcomes and uses a common residual SD on the log scale. Expected outcomes include the lognormal mean adjustment.'
      }
    )
  } else if (fam$family == 'student') {
    structure_text <- c(
      structure_text,
      'The Student-t likelihood permits heavier tails than Gaussian errors; degrees of freedom (nu) and scale govern tail weight.'
    )
  } else if (tolower(fam$family) == 'gamma') {
    structure_text <- c(
      structure_text,
      'The Gamma likelihood models strictly positive skewed continuous outcomes.'
    )
  } else if (tolower(fam$family) == 'beta') {
    structure_text <- c(
      structure_text,
      'The Beta likelihood models continuous outcomes strictly between 0 and 1.'
    )
  } else if (fam$family %in% c('poisson', 'negbinomial')) {
    structure_text <- c(
      structure_text,
      if (fam$family == 'negbinomial') {
        'The negative binomial likelihood models non-negative integer counts with overdispersion relative to a Poisson mean.'
      } else {
        'The Poisson likelihood models non-negative integer counts with variance equal to the mean.'
      }
    )
  } else if (fam$family == 'bernoulli') {
    structure_text <- c(
      structure_text,
      'The Bernoulli likelihood models binary 0/1 outcomes; expected predictions are event probabilities in [0, 1] and future draws are individual 0/1 realizations.',
      if (!is.null(binary$event)) {
        sprintf('The event (1) is %s = %s.', info$response, binary$event)
      }
    )
  } else if (fam$family == 'binomial') {
    structure_text <- c(
      structure_text,
      sprintf(
        'The binomial likelihood (%s) is displayed on the %s scale (%s).',
        trials_info$label,
        response_scale,
        if (response_scale == 'proportion') {
          'expected and simulated counts divided by row trials'
        } else {
          'integer event counts out of row trials'
        }
      )
    )
  } else if (fam$family == 'cumulative') {
    structure_text <- c(
      structure_text,
      sprintf(
        'The cumulative ordinal likelihood models ordered categories (%s); expected predictions give category probabilities summing to 1 and focus summaries track P(Y >= %s).',
        paste(categories, collapse = ' < '),
        threshold_category
      )
    )
  } else if (fam$family == 'categorical') {
    structure_text <- c(
      structure_text,
      sprintf(
        'The categorical multinomial likelihood models unordered classes (%s); expected predictions give class probabilities summing to 1 and focus summaries track P(Y = %s).',
        paste(categories, collapse = ', '),
        target_category
      )
    )
  }
  if (group_info$has_groups) {
    scope_desc <- paste(
      vapply(
        names(group_info$scopes),
        function(g) paste0(g, ' = ', group_info$scopes[[g]]),
        character(1)
      ),
      collapse = '; '
    )
    structure_text <- c(
      structure_text,
      sprintf(
        'Prediction level (group_scope): %s.%s',
        scope_desc,
        if (!is.null(group_info$sample_new_levels)) {
          sprintf(
            " Unseen group draws use sample_new_levels = \"%s\", and each simulated experiment draws one effect for each new group.",
            group_info$sample_new_levels
          )
        } else {
          ''
        }
      )
    )
  }
  if (cens_info$present) {
    structure_text <- c(
      structure_text,
      'Censored response (cens()): predictions describe the uncensored latent outcome distribution, not the censoring mechanism.'
    )
  }
  if (trunc_info$present) {
    structure_text <- c(
      structure_text,
      sprintf(
        'Truncated response (trunc()): lower bound %s, upper bound %s.',
        if (is.null(trunc_info$lb)) {
          '-Inf'
        } else {
          format(trunc_info$lb, digits = 6, trim = TRUE)
        },
        if (is.null(trunc_info$ub)) {
          'Inf'
        } else {
          format(trunc_info$ub, digits = 6, trim = TRUE)
        }
      )
    )
  }

  # Fitting points show one predictor against the outcome, so models with other
  # predictors have none.
  # Counts from cohorts of another size do not share the scenarios' axis, so they
  # are left out rather than shown beside it.
  trials_only <- setdiff(trials_info$vars, used_vars)
  other_predictors <- setdiff(required_predictors, c(varying, trials_only))
  other_cohorts <- identical(response_scale, 'count') &&
    !all(trials_info$fitted %in% trials_info$values)
  keep_fitting <- !is_multi && !other_cohorts && !length(other_predictors)
  fitting_points <- if (keep_fitting) {
    raw_y <- if (is.null(binary)) as.numeric(outcome) else binary$values
    raw_y2 <- cens_info$y2
    if (identical(response_scale, 'proportion')) {
      raw_y <- raw_y / trials_info$fitted
      raw_y2 <- if (!is.null(raw_y2)) raw_y2 / trials_info$fitted
    }
    raw_x <- if (varying_is_cat) {
      as.character(model$data[[varying]])
    } else {
      as.numeric(model$data[[varying]])
    }
    lapply(seq_len(min(nrow(model$data), 1000L)), function(i) {
      point <- list(x = raw_x[i], y = raw_y[i])
      if (cens_info$present) {
        point$censoring <- cens_info$status[i]
        if (identical(cens_info$status[i], 'interval')) {
          point$y_upper <- raw_y2[i]
        }
      }
      point
    })
  } else {
    list()
  }

  # Serialize scenarios cleanly (character for factors, numeric for numbers).
  scenarios_out <- lapply(seq_len(nrow(scenarios)), function(i) {
    row <- as.list(scenarios[i, , drop = FALSE])
    lapply(row, function(v) if (is.factor(v)) as.character(v) else v)
  })

  diag_info <- brms_extract_diagnostics(model)
  priors_text <- tryCatch(
    paste(
      utils::capture.output(print(brms::prior_summary(model))),
      collapse = "\n"
    ),
    error = function(e) 'Prior summary unavailable.'
  )
  capabilities <- c(
    'conditional_expected_response',
    'conditional_future_observations',
    'coherent_scenario_draws',
    if (is_multi) 'multi_category_probabilities',
    if (varying_is_cat) 'categorical_varying',
    if (group_info$has_groups) 'hierarchical_prediction_level',
    if (isTRUE(autocor_info$incl_autocor)) 'sequential_trajectories',
    if (cens_info$present) 'censored_latent_predictions',
    if (trunc_info$present) 'truncated_predictions'
  )

  # A model that schema 14 can describe is still saved as schema 14.
  needs_schema15 <- !fam$family %in%
    c('gaussian', 'lognormal') ||
    has_dpar_dispersion ||
    info$is_nl ||
    trials_info$present ||
    varying_is_cat ||
    group_info$has_groups ||
    !all(vapply(scenarios, is.numeric, logical(1))) ||
    autocor_info$present ||
    cens_info$present ||
    trunc_info$present ||
    length(info$smooths) > 0L

  payload <- list(
    title = title,
    scope = scope,
    source = source,
    assumptions = assumptions,
    response = info$response,
    outcome_units = outcome_units,
    varying = varying,
    units = as.list(units[names(scenarios)]),
    training_range = training_range_out,
    threshold = threshold,
    lower_bound = lower_bound,
    fitting_points = fitting_points,
    fitting_rows = nrow(model$data),
    scenarios = scenarios_out,
    expected = expected_out,
    future = future_out,
    structure = unname(structure_text),
    formula = info$formula_text,
    family = fam$family,
    link = fam$link,
    priors = priors_text,
    provenance = list(
      engine = 'brms',
      version = as.character(utils::packageVersion('brms')),
      model_hash = brms_model_hash(model),
      data_hash = brms_data_hash(model, info$response, required_predictors),
      seed = seed,
      draw_ids = unname(result$ids),
      created_at = now_utc(),
      max_rhat = diag_info$max_rhat,
      min_bulk_ess = diag_info$min_bulk_ess,
      divergences = diag_info$divergences,
      diagnostics = 'R-hat and divergences are partial computational checks, not evidence of scientific adequacy.'
    ),
    capabilities = unname(capabilities),
    limitations = c(
      'No causal identification is inferred.',
      'No external-model refitting, sensitivity reweighting or automatic experiment design.',
      'This snapshot contains a finite scenario grid and posterior draw subset; probabilities have Monte Carlo error.'
    )
  )
  if (needs_schema15) {
    payload$outcome_type <- outcome_type
    if (varying_is_cat) {
      payload$varying_type <- 'categorical'
      payload$observed_levels <- unname(observed_levels)
    }
    if (!is.null(response_scale)) {
      payload$response_scale <- response_scale
    }
    if (trials_info$present) {
      payload$trials <- unname(trials_info$values)
    }
    if (!is.null(categories)) {
      payload$categories <- unname(categories)
    }
    if (!is.null(threshold_category)) {
      payload$threshold_category <- threshold_category
    }
    if (!is.null(target_category)) {
      payload$target_category <- target_category
    }
    if (group_info$has_groups) {
      payload$group_scope <- group_info$scopes
      if (!is.null(group_info$sample_new_levels)) {
        payload$sample_new_levels <- group_info$sample_new_levels
      }
    }
    if (autocor_info$present) {
      payload$autocor_scope <- autocor_info$scope
    }
    if (trunc_info$present) {
      payload$truncation_bounds <- list(lb = trunc_info$lb, ub = trunc_info$ub)
    }
    if (cens_info$present) {
      payload$censoring_disclosed <- TRUE
    }
  }
  out <- seal(payload, 'suppose_model_world')
  validate_model_world(out)
  out
}

validate_model_world <- function(x) {
  check_seal(x, 'suppose_model_world')
  for (n in c(
    'title',
    'scope',
    'source',
    'assumptions',
    'response',
    'outcome_units',
    'varying',
    'formula',
    'family',
    'link'
  )) {
    check_text(x[[n]], n)
  }
  ot <- world_outcome_type(x)
  valid_ots <- c(
    'continuous',
    'binary',
    'proportion',
    'ordinal',
    'categorical',
    'count'
  )
  if (!is.character(ot) || length(ot) != 1L || !ot %in% valid_ots) {
    abort_suppose('Invalid model-world outcome_type.', 'record')
  }
  vt <- world_varying_type(x)
  if (
    !is.character(vt) ||
      length(vt) != 1L ||
      !vt %in% c('numeric', 'categorical')
  ) {
    abort_suppose('Invalid model-world varying_type.', 'record')
  }
  is_multi <- ot %in% c('ordinal', 'categorical')
  if (is_multi) {
    if (!is.null(x$threshold)) {
      abort_suppose(
        'Multi-category model worlds do not use a numeric threshold.',
        'record'
      )
    }
    cats <- x$categories
    if (
      !is.character(cats) ||
        length(cats) < 2L ||
        anyNA(cats) ||
        !all(nzchar(trimws(cats))) ||
        anyDuplicated(cats)
    ) {
      abort_suppose('Invalid multi-category model-world categories.', 'record')
    }
    if (identical(ot, 'ordinal')) {
      if (
        !is.character(x$threshold_category) ||
          length(x$threshold_category) != 1L ||
          !x$threshold_category %in% cats
      ) {
        abort_suppose('Invalid ordinal threshold_category.', 'record')
      }
    } else {
      if (
        !is.character(x$target_category) ||
          length(x$target_category) != 1L ||
          !x$target_category %in% cats
      ) {
        abort_suppose('Invalid categorical target_category.', 'record')
      }
    }
  } else {
    check_number(x$threshold, 'threshold')
    if (
      ot %in% c('binary', 'proportion') && (x$threshold < 0 || x$threshold > 1)
    ) {
      abort_suppose('Binary/proportion threshold must lie in [0, 1].', 'record')
    }
  }
  if (!is.null(x$lower_bound)) {
    check_number(x$lower_bound, 'lower_bound')
  }
  if (
    !is.null(x$response_scale) &&
      !x$response_scale %in% c('proportion', 'count')
  ) {
    abort_suppose('Invalid model-world response_scale.', 'record')
  }
  if (!is.null(x$group_scope)) {
    if (
      !is.list(x$group_scope) ||
        !length(x$group_scope) ||
        is.null(names(x$group_scope)) ||
        !all(vapply(
          x$group_scope,
          function(s) {
            is.character(s) &&
              length(s) == 1L &&
              s %in% c('new_group', 'observed_group', 'population_mean')
          },
          logical(1)
        ))
    ) {
      abort_suppose('Invalid model-world group_scope.', 'record')
    }
  }
  if (
    !is.null(x$sample_new_levels) &&
      !x$sample_new_levels %in% c('gaussian', 'uncertainty')
  ) {
    abort_suppose('Invalid model-world sample_new_levels.', 'record')
  }
  if (
    !is.null(x$autocor_scope) &&
      !x$autocor_scope %in% c('sequential_path', 'marginal_no_autocor')
  ) {
    abort_suppose('Invalid model-world autocor_scope.', 'record')
  }
  check_strings(x$structure, 'structure')
  check_strings(x$capabilities, 'capabilities')
  check_strings(x$limitations, 'limitations')
  if (
    !is.list(x$units) ||
      !length(x$units) ||
      anyDuplicated(names(x$units)) ||
      !x$varying %in% names(x$units)
  ) {
    abort_suppose('Invalid model-world units or varying predictor.', 'record')
  }
  for (unit in x$units) {
    check_text(unit, 'unit')
  }
  if (identical(vt, 'numeric')) {
    if (
      !is.numeric(x$training_range) ||
        length(x$training_range) != 2L ||
        !all(is.finite(x$training_range)) ||
        x$training_range[1] >= x$training_range[2]
    ) {
      abort_suppose('Invalid model-world fitting range.', 'record')
    }
  } else {
    if (!is.null(x$training_range)) {
      abort_suppose(
        'Categorical varying model worlds must not set numeric training_range.',
        'record'
      )
    }
    if (
      !is.character(x$observed_levels) ||
        !length(x$observed_levels) ||
        anyNA(x$observed_levels)
    ) {
      abort_suppose(
        'Invalid model-world observed_levels for categorical varying predictor.',
        'record'
      )
    }
  }
  for (field in c(
    'engine',
    'version',
    'model_hash',
    'data_hash',
    'created_at',
    'diagnostics'
  )) {
    check_text(x$provenance[[field]], field)
  }
  check_count(x$provenance$seed, 'seed', 0, .Machine$integer.max)
  validate_submodel_world(x)
  draw_ids <- x$provenance$draw_ids
  if (
    !is.numeric(draw_ids) ||
      anyNA(draw_ids) ||
      !all(is.finite(draw_ids)) ||
      any(draw_ids < 1 | draw_ids != floor(draw_ids)) ||
      anyDuplicated(draw_ids)
  ) {
    abort_suppose('Invalid model-world draw identifiers.', 'record')
  }
  n <- length(x$scenarios)
  if (
    n < 2L ||
      n > 101L ||
      !is.list(x$scenarios) ||
      !all(vapply(
        x$scenarios,
        function(r) {
          is.list(r) &&
            setequal(names(r), names(x$units)) &&
            all(vapply(
              r,
              function(v) {
                (is.numeric(v) && length(v) == 1L && is.finite(v)) ||
                  (is.character(v) &&
                    length(v) == 1L &&
                    !is.na(v) &&
                    nzchar(trimws(v)))
              },
              logical(1)
            ))
        },
        logical(1)
      ))
  ) {
    abort_suppose('Invalid model-world scenarios.', 'record')
  }
  settings <- world_scenarios(x)
  if (identical(vt, 'numeric')) {
    if (
      !is.numeric(settings[[x$varying]]) ||
        is.unsorted(settings[[x$varying]], strictly = TRUE)
    ) {
      abort_suppose('Invalid model-world scenario ordering.', 'record')
    }
  } else {
    if (anyDuplicated(as.character(settings[[x$varying]]))) {
      abort_suppose(
        'Invalid model-world categorical scenario ordering.',
        'record'
      )
    }
  }
  non_varying <- setdiff(names(settings), x$varying)
  if (
    !identical(x$autocor_scope, 'sequential_path') &&
      any(vapply(
        settings[non_varying],
        function(v) length(unique(v)) != 1L,
        logical(1)
      ))
  ) {
    abort_suppose('Invalid model-world scenario ordering.', 'record')
  }
  if (!is.null(x$trials)) {
    if (
      !is.numeric(x$trials) ||
        length(x$trials) != n ||
        any(!is.finite(x$trials) | x$trials < 1 | x$trials != floor(x$trials))
    ) {
      abort_suppose('Invalid model-world trials counts.', 'record')
    }
  }
  if (
    !is.list(x$fitting_points) ||
      length(x$fitting_points) > 1000L ||
      !all(vapply(
        x$fitting_points,
        function(r) {
          if (!is.list(r) || !all(c('x', 'y') %in% names(r))) {
            return(FALSE)
          }
          allowed_pt <- c('x', 'y', 'censoring', 'y_upper')
          if (!all(names(r) %in% allowed_pt)) {
            return(FALSE)
          }
          ok_x <- if (identical(vt, 'categorical')) {
            is.character(r$x) && length(r$x) == 1L && !is.na(r$x)
          } else {
            is.numeric(r$x) && length(r$x) == 1L && is.finite(r$x)
          }
          ok_y <- is.numeric(r$y) && length(r$y) == 1L && is.finite(r$y)
          ok_c <- is.null(r$censoring) ||
            (is.character(r$censoring) &&
              length(r$censoring) == 1L &&
              r$censoring %in% c('exact', 'right', 'left', 'interval'))
          ok_u <- if (identical(r$censoring, 'interval')) {
            is.numeric(r$y_upper) &&
              length(r$y_upper) == 1L &&
              is.finite(r$y_upper) &&
              r$y_upper >= r$y
          } else {
            is.null(r$y_upper) ||
              (is.numeric(r$y_upper) &&
                length(r$y_upper) == 1L &&
                is.finite(r$y_upper))
          }
          ok_x && ok_y && ok_c && ok_u
        },
        logical(1)
      ))
  ) {
    abort_suppose('Invalid model-world fitting points.', 'record')
  }
  if (is_multi) {
    k_cats <- length(x$categories)
    ep <- x$expected
    fu <- x$future
    probabilities <- unlist(ep)
    if (
      !is.list(ep) ||
        length(ep) < 50L ||
        length(ep) > 1000L ||
        !all(vapply(ep, is.list, logical(1))) ||
        any(lengths(ep) != n) ||
        any(unlist(lapply(ep, lengths)) != k_cats) ||
        !is.numeric(probabilities) ||
        !all(is.finite(probabilities)) ||
        any(probabilities < -1e-6 | probabilities > 1 + 1e-6) ||
        any(abs(colSums(matrix(probabilities, nrow = k_cats)) - 1) > 1e-4)
    ) {
      abort_suppose(
        'Invalid 3D multi-category model-world expected probabilities.',
        'record'
      )
    }
    if (
      !is.list(fu) ||
        length(fu) != length(ep) ||
        !all(vapply(fu, is.character, logical(1))) ||
        any(lengths(fu) != n) ||
        !all(unlist(fu) %in% x$categories)
    ) {
      abort_suppose(
        'Invalid multi-category model-world simulated outcomes.',
        'record'
      )
    }
  } else {
    for (field in c('expected', 'future')) {
      a <- x[[field]]
      if (
        !is.list(a) ||
          length(a) < 50L ||
          length(a) > 1000L ||
          !all(vapply(
            a,
            function(r) is.numeric(r) && length(r) == n && all(is.finite(r)),
            logical(1)
          ))
      ) {
        abort_suppose('Invalid model-world prediction draws.', 'record')
      }
    }
    if (!world_draws_possible(ot, unlist(x$expected), unlist(x$future))) {
      abort_suppose(
        'Model-world predictions include values that a {ot} outcome cannot take.',
        'record'
      )
    }
  }
  if (
    length(x$expected) != length(x$future) ||
      length(x$provenance$draw_ids) != length(x$expected)
  ) {
    abort_suppose('Model-world draw alignment is invalid.', 'record')
  }
  invisible(x)
}

# A projected submodel says what it was projected from, and only it does.
validate_submodel_world <- function(x) {
  links <- c('reference_model_id', 'projection_id')
  projected <- identical(x$provenance$engine, 'projpred')
  if (!projected && !any(c(links, 'selected_terms') %in% names(x))) {
    return(invisible(x))
  }
  if (!projected) {
    abort_suppose('Only a projected submodel has selected_terms.', 'record')
  }
  for (link in links) {
    check_text(x[[link]], link)
  }
  terms <- unlist(x$selected_terms) %||% character()
  if (
    !'selected_terms' %in% names(x) ||
      !is.character(terms) ||
      anyNA(terms) ||
      !all(nzchar(terms)) ||
      anyDuplicated(terms)
  ) {
    abort_suppose('Invalid submodel selected_terms.', 'record')
  }
  invisible(x)
}

# brms can round a probability just past its limit, hence the tolerance.
world_draws_possible <- function(outcome_type, expected, future) {
  within <- function(x, lower, upper) {
    all(x >= lower - 1e-6 & x <= upper + 1e-6)
  }
  switch(
    outcome_type,
    binary = within(expected, 0, 1) && all(future %in% 0:1),
    proportion = within(expected, 0, 1) && within(future, 0, 1),
    count = within(expected, 0, Inf) &&
      all(future >= 0 & future == floor(future)),
    TRUE
  )
}

#' Open a bundled model-world example
#'
#' These snapshots come from actual brms fits to synthetic data. They open without
#' brms, compilation or a model provider. Their predictions provide no evidence
#' about real processes.
#'
#' - `linear` and `curved` fit the same coating data with a straight-line and a
#'   quadratic mean. Both use Gaussian noise.
#' - `waiting` is a lognormal model of service waits, with positive, skewed
#'   outcomes and multiplicative changes in typical waiting time.
#' - `negbinomial` counts line defects that vary more than a Poisson model allows.
#' - `smooth` fits a reactor's yield with a spline, `s(temperature)`.
#' - `conversion` is a binomial model of the share of visitors who buy.
#' - `grouped` predicts coating strength at a production site the model has not
#'   seen, with sites as a group-level term.
#' - `ordinal` gives the probability of each ordered rating of a formulation.
#'
#' Rebuilding code and data-generation seeds are shipped in
#' `model-worlds/build-model-worlds.R`.
#' @param example `"linear"`, `"curved"`, `"waiting"`, `"negbinomial"`,
#'   `"smooth"`, `"conversion"`, `"grouped"` or `"ordinal"`.
#' @return A validated `suppose_model_world` snapshot.
#' @export
#' @examples
#' world <- suppose_model_example('linear')
#' world$title
suppose_model_example <- function(
  example = c(
    'linear',
    'curved',
    'waiting',
    'negbinomial',
    'smooth',
    'conversion',
    'grouped',
    'ordinal'
  )
) {
  bundled_model_world(match.arg(example))
}

bundled_model_world <- function(name) {
  x <- read_bundled(name)
  validate_model_world(x)
  restore_record_types(x)
}

read_bundled <- function(name) {
  path <- system.file(
    'model-worlds',
    paste0(name, '.json'),
    package = 'suppose'
  )
  if (!nzchar(path) || !fs::file_exists(path)) {
    abort_suppose('Bundled model-world example {.val {name}} not found.', 'io')
  }
  jsonlite::fromJSON(
    path,
    simplifyVector = TRUE,
    simplifyDataFrame = FALSE,
    simplifyMatrix = FALSE
  )
}

#' Retain a model snapshot as a simulation artifact
#'
#' This makes a model available to an inquiry without accepting an interpretation
#' or treating predictions as observations. Existing snapshots are deduplicated
#' by their content identifiers. The main claim remains unchanged.
#' @param x An elicitation record.
#' @param world A snapshot from [inspect_model()] or [suppose_model_example()].
#' @return An updated record containing the model snapshot.
#' @export
record_model_world <- function(x, world) {
  validate_record(x)
  validate_model_world(world)
  if (!world$id %in% vapply(x$model_worlds, function(w) w$id, character(1))) {
    x$model_worlds <- c(x$model_worlds, list(world))
  }
  x$model_implications <- x$model_implications %||% list()
  x$schema_version <- max(x$schema_version, world_schema(world))
  validate_record(x)
  x
}

model_world_inquiry <- function(world) {
  elicitation_record(
    claim(
      paste('What world does', world$title, 'describe?'),
      author = 'Model walkthrough',
      scope = world$scope,
      unresolved = 'Which model implications need qualification or a direct check?'
    ),
    world$title
  )
}

#' Retain an external model and a reviewed implication
#'
#' The snapshot is a simulation artifact. Reviews record the author's position
#' on a claim and a proposed challenge; they do not accept a numerical prior,
#' count as observations, refit the external model, or freeze a prospective test.
#' @param x An elicitation record.
#' @param world A snapshot from [inspect_model()] or [suppose_model_example()].
#' @param claim A separately worded claim about the model's implications.
#' @param position One of `"accept"`, `"qualify"`, or `"challenge"`.
#' @param reason Why the author takes this position, including limitations.
#' @param challenge A measurement or observation that would probe the implication.
#' @param author Person who reviewed the implication.
#' @param reviewed Must be `TRUE` after reviewing the snapshot and claim.
#' @param scenario Row of the scenario table reviewed.
#' @param threshold Reviewed numeric outcome threshold (for scalar models).
#' @param realization Shared posterior draw shown in the walkthrough.
#' @param comparison Optional comparable snapshot, retained with the review.
#' @param threshold_category Reviewed ordered category for `cumulative` ordinal
#'   models (defaults to `world$threshold_category`).
#' @param target_category Reviewed target category for `categorical` models
#'   (defaults to `world$target_category`).
#' @return An updated record with an immutable snapshot and attributed review.
#' @export
record_model_implication <- function(
  x,
  world,
  claim,
  position = c('accept', 'qualify', 'challenge'),
  reason,
  challenge,
  author,
  reviewed = FALSE,
  scenario = 1L,
  threshold = world$threshold,
  realization = 1L,
  comparison = NULL,
  threshold_category = world$threshold_category,
  target_category = world$target_category
) {
  validate_record(x)
  validate_model_world(world)
  check_seal(claim, 'suppose_claim')
  position <- match.arg(position)
  for (n in c('reason', 'challenge', 'author')) {
    check_text(get(n), n)
  }
  if (!isTRUE(reviewed)) {
    abort_suppose(
      'Review the model consequences and wording before retaining this implication.'
    )
  }
  check_count(scenario, 'scenario', 1, length(world$scenarios))
  check_count(realization, 'realization', 1, length(world$expected))
  ot <- world_outcome_type(world)
  is_multi <- world_is_multicategory(world)
  if (is_multi) {
    if (identical(ot, 'ordinal')) {
      if (
        !is.character(threshold_category) ||
          length(threshold_category) != 1L ||
          !threshold_category %in% world$categories
      ) {
        abort_suppose(
          '{.arg threshold_category} must be one of {.val {world$categories}}.',
          'category'
        )
      }
      target_category <- NULL
    } else {
      if (
        !is.character(target_category) ||
          length(target_category) != 1L ||
          !target_category %in% world$categories
      ) {
        abort_suppose(
          '{.arg target_category} must be one of {.val {world$categories}}.',
          'category'
        )
      }
      threshold_category <- NULL
    }
    threshold <- NULL
  } else {
    check_number(threshold, 'threshold')
    if (ot %in% c('binary', 'proportion') && (threshold < 0 || threshold > 1)) {
      abort_suppose(
        'For {.val {ot}} outcomes, {.arg threshold} must lie between 0 and 1.',
        'threshold'
      )
    }
    threshold_category <- NULL
    target_category <- NULL
  }
  if (!is.null(comparison)) {
    validate_model_world(comparison)
    if (!world_comparable(world, comparison) || world$id == comparison$id) {
      abort_suppose(
        'A comparison requires distinct models with the same data, scenarios, response and units.'
      )
    }
    if (
      !comparison$id %in% vapply(x$model_worlds, function(w) w$id, character(1))
    ) {
      x$model_worlds <- c(x$model_worlds, list(comparison))
    }
  }
  if (!world$id %in% vapply(x$model_worlds, function(w) w$id, character(1))) {
    x$model_worlds <- c(x$model_worlds, list(world))
  }
  review_payload <- list(
    model_id = world$id,
    claim = claim,
    position = position,
    reason = reason,
    challenge = challenge,
    author = author,
    scenario = scenario,
    threshold = threshold,
    realization = realization,
    comparison_id = comparison$id,
    summary = world_summary(
      world,
      scenario,
      threshold = threshold,
      threshold_category = threshold_category,
      target_category = target_category,
      validated = TRUE
    ),
    comparison_summary = if (is.null(comparison)) {
      NULL
    } else {
      world_summary(
        comparison,
        scenario,
        threshold = threshold,
        threshold_category = threshold_category,
        target_category = target_category,
        validated = TRUE
      )
    },
    created_at = now_utc()
  )
  if (!is.null(threshold_category)) {
    review_payload$threshold_category <- threshold_category
  }
  if (!is.null(target_category)) {
    review_payload$target_category <- target_category
  }
  review <- seal(review_payload, 'suppose_model_implication')
  x$model_implications <- c(x$model_implications, list(review))
  x$schema_version <- max(
    x$schema_version,
    world_schema(world),
    if (!is.null(comparison)) world_schema(comparison)
  )
  validate_record(x)
  x
}

validate_model_worlds <- function(x) {
  worlds <- x$model_worlds
  reviews <- x$model_implications
  if (is.null(worlds) && is.null(reviews)) {
    return(invisible(x))
  }
  if (x$schema_version < 14L || !is.list(worlds) || !is.list(reviews)) {
    abort_suppose('Invalid model-world collections.', 'record')
  }
  lapply(worlds, validate_model_world)
  needed <- max(14L, vapply(worlds, world_schema, integer(1)))
  if (x$schema_version < needed) {
    abort_suppose(
      'Schema {needed} model-world fields require schema_version >= {needed}.',
      'schema'
    )
  }
  ids <- vapply(worlds, function(w) w$id, character(1))
  if (anyDuplicated(ids)) {
    abort_suppose('Duplicate model-world snapshots.', 'record')
  }
  for (r in reviews) {
    check_seal(r, 'suppose_model_implication')
    check_seal(r$claim, 'suppose_claim')
    for (n in c('model_id', 'reason', 'challenge', 'author')) {
      check_text(r[[n]], n)
    }
    if (
      !r$model_id %in% ids ||
        !r$position %in% c('accept', 'qualify', 'challenge')
    ) {
      abort_suppose(
        'Invalid model implication reference or position.',
        'record'
      )
    }
    w <- worlds[[match(r$model_id, ids)]]
    check_count(r$scenario, 'scenario', 1, length(w$scenarios))
    check_count(r$realization, 'realization', 1, length(w$expected))
    is_multi <- world_is_multicategory(w)
    if (!is_multi) {
      check_number(r$threshold, 'threshold')
    }
    expected_summary <- world_summary(
      w,
      r$scenario,
      threshold = r$threshold,
      threshold_category = r$threshold_category,
      target_category = r$target_category,
      validated = TRUE
    )
    if (!isTRUE(all.equal(r$summary, expected_summary, tolerance = 1e-12))) {
      abort_suppose(
        'The saved implication summary does not match its predictions.',
        'record'
      )
    }
    if (!is.null(r$comparison_id)) {
      if (!r$comparison_id %in% ids) {
        abort_suppose('Missing comparison model.', 'reference')
      }
      other <- worlds[[match(r$comparison_id, ids)]]
      other_summary <- world_summary(
        other,
        r$scenario,
        threshold = r$threshold,
        threshold_category = r$threshold_category,
        target_category = r$target_category,
        validated = TRUE
      )
      if (
        !world_comparable(w, other) ||
          !isTRUE(all.equal(
            r$comparison_summary,
            other_summary,
            tolerance = 1e-12
          ))
      ) {
        abort_suppose('Invalid model comparison summary.', 'record')
      }
    } else if (!is.null(r$comparison_summary)) {
      abort_suppose('Unexpected comparison summary.', 'record')
    }
  }
  invisible(x)
}

world_matrix <- function(x, field) do.call(rbind, x[[field]])

world_array_3d <- function(x) {
  n_draws <- length(x$expected)
  n_scen <- length(x$scenarios)
  k_cats <- length(x$categories)
  arr <- array(NA_real_, dim = c(n_draws, n_scen, k_cats))
  for (i in seq_len(n_draws)) {
    arr[i, , ] <- do.call(rbind, x$expected[[i]])
  }
  dimnames(arr) <- list(NULL, NULL, x$categories)
  arr
}

world_scenarios <- function(x) {
  do.call(
    rbind,
    lapply(x$scenarios, function(row) {
      as.data.frame(row, stringsAsFactors = FALSE)
    })
  )
}

world_reference_index <- function(x) {
  if (identical(world_varying_type(x), 'categorical')) {
    settings <- vapply(
      x$scenarios,
      function(s) as.character(s[[x$varying]]),
      character(1)
    )
    in_obs <- which(settings %in% x$observed_levels)
    return(if (length(in_obs)) in_obs[1] else 1L)
  }
  settings <- vapply(x$scenarios, function(s) s[[x$varying]], numeric(1))
  which.min(abs(settings - mean(x$training_range)))
}

world_scenario_outside <- function(x, index) {
  val <- x$scenarios[[index]][[x$varying]]
  if (identical(world_varying_type(x), 'categorical')) {
    return(!as.character(val) %in% x$observed_levels)
  }
  val < x$training_range[1] || val > x$training_range[2]
}

world_summary <- function(
  x,
  index,
  threshold = x$threshold,
  validated = FALSE,
  threshold_category = x$threshold_category,
  target_category = x$target_category
) {
  if (!validated) {
    validate_model_world(x)
  }
  check_count(index, 'index', 1, length(x$scenarios))
  ot <- world_outcome_type(x)
  reference <- world_reference_index(x)
  if (ot %in% c('ordinal', 'categorical')) {
    cats <- x$categories
    k_cats <- length(cats)
    arr <- world_array_3d(x)
    fu <- do.call(rbind, x$future)
    cat_probs <- stats::setNames(
      lapply(seq_len(k_cats), function(k) {
        unname(stats::quantile(arr[, index, k], c(0.05, 0.5, 0.95)))
      }),
      cats
    )
    if (identical(ot, 'ordinal')) {
      if (
        !is.character(threshold_category) ||
          length(threshold_category) != 1L ||
          !threshold_category %in% cats
      ) {
        abort_suppose(
          '{.arg threshold_category} must be one of {.val {cats}}.',
          'category'
        )
      }
      k_idx <- match(threshold_category, cats)
      p_focus <- rowSums(arr[, index, k_idx:k_cats, drop = FALSE])
      p_ref <- rowSums(arr[, reference, k_idx:k_cats, drop = FALSE])
      change <- p_focus - p_ref
      y_ranks <- match(fu[, index], cats)
      return(list(
        outcome_type = 'ordinal',
        threshold_category = threshold_category,
        expected_at_least = unname(stats::quantile(
          p_focus,
          c(0.05, 0.5, 0.95)
        )),
        future_at_least = mean(y_ranks >= k_idx),
        category_probs = cat_probs,
        draws = nrow(fu),
        reference_index = reference,
        change = unname(stats::quantile(change, c(0.05, 0.5, 0.95))),
        increase_fraction = mean(change > 0)
      ))
    }
    if (
      !is.character(target_category) ||
        length(target_category) != 1L ||
        !target_category %in% cats
    ) {
      abort_suppose(
        '{.arg target_category} must be one of {.val {cats}}.',
        'category'
      )
    }
    c_idx <- match(target_category, cats)
    p_focus <- arr[, index, c_idx]
    p_ref <- arr[, reference, c_idx]
    change <- p_focus - p_ref
    return(list(
      outcome_type = 'categorical',
      target_category = target_category,
      expected_target = unname(stats::quantile(p_focus, c(0.05, 0.5, 0.95))),
      future_target = mean(fu[, index] == target_category),
      category_probs = cat_probs,
      draws = nrow(fu),
      reference_index = reference,
      change = unname(stats::quantile(change, c(0.05, 0.5, 0.95))),
      increase_fraction = mean(change > 0)
    ))
  }
  check_number(threshold, 'threshold')
  if (ot %in% c('binary', 'proportion') && (threshold < 0 || threshold > 1)) {
    abort_suppose(
      'For {.val {ot}} outcomes, {.arg threshold} must lie between 0 and 1.',
      'threshold'
    )
  }
  means <- world_matrix(x, 'expected')
  change <- means[, index] - means[, reference]
  e <- means[, index]
  y <- world_matrix(x, 'future')[, index]
  if (identical(ot, 'binary')) {
    return(list(
      outcome_type = 'binary',
      expected = unname(stats::quantile(e, c(0.05, 0.5, 0.95))),
      future_event_rate = mean(y == 1),
      expected_above = mean(e > threshold),
      draws = length(y),
      reference_index = reference,
      change = unname(stats::quantile(change, c(0.05, 0.5, 0.95))),
      increase_fraction = mean(change > 0)
    ))
  }
  list(
    expected = unname(stats::quantile(e, c(0.05, 0.5, 0.95))),
    future = unname(stats::quantile(y, c(0.05, 0.5, 0.95))),
    expected_above = mean(e > threshold),
    future_above = mean(y > threshold),
    impossible = if (is.null(x$lower_bound)) NULL else mean(y < x$lower_bound),
    draws = length(y),
    reference_index = reference,
    change = unname(stats::quantile(change, c(0.05, 0.5, 0.95))),
    increase_fraction = mean(change > 0)
  )
}
