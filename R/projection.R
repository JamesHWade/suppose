#' Compare smaller versions of a model
#'
#' Asks how much predictive performance is lost when a checked reference model is
#' reduced to fewer predictors. [projpred](https://mc-stan.org/projpred/) searches
#' for the best submodel of each size and scores it on observations that were left
#' out. The search is repeated for every fold, so the scores also account for
#' having searched.
#'
#' The result holds numbers and text only. It is linked to `world` by the
#' fingerprints of the fitted model and its data, and the live fit is not kept.
#'
#' A selected predictor is not shown to be a cause. When predictors move together,
#' any of them may be selected, and `correlated` lists such pairs.
#' @section Reading the result:
#' `path` has one entry for each size, starting with no predictors. `elpd_diff` is
#' the difference from the reference model in expected log predictive density,
#' and `elpd_diff_se` its standard error. Below zero, the submodel predicts
#' worse. `ranking` holds the share of folds that found each term at each
#' position. A term that only some folds find early is not a stable choice.
#'
#' `suggested_size` is the smallest size within one standard error of the
#' reference model. It is missing if no size that was searched qualifies.
#' `concerns` lists problems with the reference model, its refits, or
#' leave-one-out itself that could make the scores unreliable.
#' @section What to leave out:
#' `validation_scheme` has no default, because the right choice depends on what
#' you will predict.
#'
#' * `"loo"` leaves out one observation at a time. It suits observations that are
#'   exchangeable: any one tells you as much about any other.
#' * `"kfold"` refits the model once for each fold. Say what stays together: with
#'   `group`, whole groups are left out; with `time`, whole blocks of time; with
#'   `folds`, sets you choose.
#'
#' In a model with group-level terms, a scheme that leaves out only part of a
#' group tests predictions for known groups. It is refused unless
#' `known_groups_reason` says that this is what you want to predict.
#'
#' Time blocks are predicted from earlier and later data alike, so they do not
#' test a forecast.
#' @section Families:
#' `projection_mode` records how the model was projected:
#'
#' * `"traditional"`: directly, for `gaussian`, `poisson`, `bernoulli` and
#'   `binomial`.
#' * `"latent_response_scale"`: through the linear predictor, for `lognormal`,
#'   `student`, `Gamma`, `Beta`, `negbinomial` and `cumulative`, and for any
#'   outcome with `cens()`.
#' * `"augmented_data"`: one term for all outcome categories, for `categorical`.
#'
#' Links are the usual ones: identity, log for counts and `Gamma`, and logit for
#' `Beta` and `categorical`. `bernoulli`, `binomial` and `cumulative` also allow
#' probit and cloglog.
#'
#' Scores are always log predictive densities of the observed outcomes, as
#' `evaluation_scale` records.
#' @param model A `brmsfit`, sampled with MCMC, that you have already checked.
#' @param world The [inspect_model()] snapshot of the same fit.
#' @param validation_scheme `"loo"` or `"kfold"`. See What to leave out.
#' @param folds For `"kfold"`, one fold label for each row of the fitting data.
#' @param group For `"kfold"`, the name of a column in the fitting data, or one
#'   value for each row. Rows with the same value are left out together.
#' @param time For `"kfold"`, the name of a numeric column in the fitting data, or
#'   one number for each row. It is cut into `k` consecutive blocks.
#' @param k Number of folds to make from `group` or `time`. If there are fewer
#'   groups or times, each is its own fold.
#' @param known_groups_reason Why predicting new observations of groups already in
#'   the data is the question.
#' @param predictor_costs Optional cost of measuring each predictor: a named
#'   number for every one, with 0 for those that are free.
#' @param cost_units What `predictor_costs` are counted in, such as `"USD"`.
#' @param max_terms Largest submodel to consider. By default, all terms up to 19.
#' @param correlation_threshold Report pairs of predictors whose correlation is at
#'   least this strong. A pair with a categorical predictor uses the multiple
#'   correlation.
#' @param loo_perturb_alpha For `"loo"`, how much projpred varies the weights of
#'   the observations between searches. Smaller values vary them more. The
#'   default is 10.
#' @param seed Integer seed for the projection and any refits.
#' @return A sealed `suppose_projection`. Keep it with [record_projection()].
#' @seealso [inspect_model()] for the snapshot, and [record_projection()].
#' @export
#' @examples
#' \dontrun{
#' fit <- brms::brm(yield ~ temperature + pressure + (1 | site), data = runs)
#' world <- inspect_model(fit, ...)
#' compare_submodels(
#'   fit,
#'   world,
#'   validation_scheme = "kfold",
#'   group = "site",
#'   predictor_costs = c(temperature = 5, pressure = 120, site = 0),
#'   cost_units = "USD for each run"
#' )
#' }
compare_submodels <- function(
  model,
  world,
  validation_scheme,
  folds = NULL,
  group = NULL,
  time = NULL,
  k = 5L,
  known_groups_reason = NULL,
  predictor_costs = NULL,
  cost_units = NULL,
  max_terms = NULL,
  correlation_threshold = 0.7,
  loo_perturb_alpha = NULL,
  seed = 47L
) {
  if (
    missing(validation_scheme) ||
      !is.character(validation_scheme) ||
      length(validation_scheme) != 1L ||
      !validation_scheme %in% c("loo", "kfold")
  ) {
    abort_suppose(
      c(
        "Choose a {.arg validation_scheme}; there is no default.",
        "i" = "{.val loo} leaves out one observation at a time. {.val kfold} leaves out whole groups, blocks of time, or folds you choose."
      ),
      "validation_scheme"
    )
  }
  check_count(seed, "seed", 0, .Machine$integer.max)
  check_number(correlation_threshold, "correlation_threshold", 0, 1)
  check_text(known_groups_reason, "known_groups_reason", optional = TRUE)
  if (!is.null(max_terms)) {
    check_count(max_terms, "max_terms")
  }
  rlang::check_installed("brms")
  info <- brms_introspect_model(model)
  spec <- projection_spec(info)
  used <- projection_predictors(info)
  check_projection_reference(model, info, world)
  costs <- check_predictor_costs(predictor_costs, cost_units, used$all)
  plan <- projection_plan(
    validation_scheme,
    model$data,
    folds = folds,
    group = group,
    time = time,
    k = k,
    loo_perturb_alpha = loo_perturb_alpha,
    seed = seed
  )
  check_fold_levels(plan$folds, model$data[used$population])
  if (info$family_spec$outcome_type %in% c("ordinal", "categorical")) {
    check_fold_levels(plan$folds, model$data[info$response], outcome = TRUE)
  }
  split <- split_groups(plan$folds, model$data, info$groups)
  check_known_groups(split, plan, known_groups_reason)

  require_projpred()
  found <- projpred_compare(model, spec, plan, max_terms, seed)
  if (!is.null(costs)) {
    found$path$cumulative_cost <- cumulative_costs(
      found$path$term,
      costs,
      always = used$offset
    )
  }
  # brms also warns about these; `concerns` says it once and keeps it.
  diagnostics <- suppressWarnings(brms_extract_diagnostics(model))
  out <- seal(
    list(
      reference = list(
        model_id = world$id,
        title = world$title,
        model_hash = world$provenance$model_hash,
        data_hash = world$provenance$data_hash,
        response = info$response,
        outcome_units = world$outcome_units,
        formula = info$formula_text,
        family = info$family$family,
        link = info$family$link,
        rows = nrow(model$data),
        elpd = found$reference$elpd,
        elpd_se = found$reference$elpd_se
      ),
      projection_mode = spec$mode,
      evaluation_scale = "response",
      validation = list(
        scheme = plan$scheme,
        search_validated = TRUE,
        loo_perturb_alpha = plan$loo_perturb_alpha,
        fold_basis = plan$basis,
        fold_rows = if (!is.null(plan$folds)) tabulate(plan$folds),
        fold_hash = if (!is.null(plan$folds)) digest::digest(plan$folds),
        known_groups = if (length(split)) as.list(split),
        known_groups_reason = known_groups_reason
      ),
      path = found$path,
      reference_size = found$reference_size,
      suggested_size = found$suggested_size,
      ranking = found$ranking,
      costs = if (!is.null(costs)) {
        list(units = cost_units, predictors = as.list(costs))
      },
      correlated = list(
        threshold = correlation_threshold,
        pairs = correlated_predictors(
          model$data[used$population],
          correlation_threshold
        ),
        note = "Predictors in a pair can stand in for each other in these data. Selecting one does not show that it is the cause."
      ),
      diagnostics = c(
        diagnostics,
        list(pareto_k = found$pareto_k, folds = found$fold_diagnostics)
      ),
      concerns = projection_concerns(diagnostics, found),
      limitations = c(
        "Submodels imitate the reference model and are judged against it, so they inherit its mistakes.",
        "The suggested size is a rule of thumb: the smallest size whose score is within one standard error of the reference model's.",
        projection_limitations(info, spec),
        if (length(split)) {
          sprintf(
            "Left-out observations come from known groups (%s). The scores do not describe a new one.",
            paste(split, collapse = ", ")
          )
        },
        if (identical(plan$basis, "time")) {
          "Each block of time was predicted from later data as well as earlier data, so this is not a test of a forecast."
        }
      ),
      warnings = found$warnings,
      provenance = list(
        engine = "projpred",
        version = found$version,
        brms_version = as.character(utils::packageVersion("brms")),
        search = "forward",
        search_draws = found$search_draws,
        scoring_draws = found$scoring_draws,
        seed = seed,
        created_at = now_utc()
      )
    ),
    "suppose_projection"
  )
  validate_projection(out)
  out
}

#' Open a bundled comparison of submodels
#'
#' A brms model of synthetic pilot runs, a comparison of its submodels, and one of
#' those submodels. brms and projpred made them, and neither is needed to open,
#' plot or record them.
#'
#' The yield depends on the oven temperature, the flow, and which of 12 sites made
#' it. A cheap probe follows the oven temperature within about one degree, and has
#' no effect of its own. The comparison leaves out one site at a time and counts
#' what each predictor costs to measure. The submodel keeps the oven temperature
#' and the site.
#'
#' The data and their seed are invented, so the results say nothing about a real
#' process. `model-worlds/build-model-worlds.R`, in the installed package, rebuilds
#' them.
#' @return A list with `world`, a snapshot as from [inspect_model()]; `projection`,
#'   a result of [compare_submodels()]; and `submodel`, a snapshot from
#'   [project_submodel()].
#' @export
#' @examples
#' pilot <- suppose_projection_example()
#' pilot$projection
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_projection(pilot$projection, "cost")
#' }
suppose_projection_example <- function() {
  projection <- restore_record_types(read_bundled("pilot-comparison"))
  validate_projection(projection)
  out <- list(
    world = bundled_model_world("pilot"),
    projection = projection,
    submodel = bundled_model_world("pilot-submodel")
  )
  check_projection_world(projection, out["world"])
  out
}

# Checks before anything runs --------------------------------------------------

check_projection_reference <- function(
  model,
  info,
  world,
  call = rlang::caller_env()
) {
  validate_model_world(world)
  if (!is.null(world$reference_model_id)) {
    abort_suppose(
      "{.arg world} describes a submodel. Use the snapshot of its reference model.",
      "model_mismatch",
      call = call
    )
  }
  # Snapshots from before brms_model_hash() hold a hash of the R object.
  known <- world$provenance$model_hash %in%
    c(brms_model_hash(model), digest::digest(model))
  if (!known) {
    abort_suppose(
      c(
        "This fit is not the one {.arg world} describes.",
        "i" = "Their fingerprints differ. Use the original fit, or call {.fn inspect_model} on this one."
      ),
      "model_mismatch",
      call = call
    )
  }
  active <- names(Filter(
    function(scope) !identical(scope, "population_mean"),
    world$group_scope %||% list()
  ))
  is_active <- info$re_df$group %in% active
  needed <- c(
    info$fixed_vars,
    brms_group_term_vars(info$re_df[is_active, , drop = FALSE]),
    all.vars(info$adforms$trials)
  )
  # A snapshot has no values for a group it averages over, or for how the outcome
  # was recorded.
  left_out <- c(
    brms_group_term_vars(info$re_df[!is_active, , drop = FALSE]),
    all.vars(info$adforms$cens)
  )
  predictors <- setdiff(
    info$all_vars,
    c(info$response, setdiff(left_out, needed))
  )
  if (
    !identical(
      world$provenance$data_hash,
      brms_data_hash(model, info$response, predictors)
    )
  ) {
    abort_suppose(
      "The fitting data of this fit are not the data {.arg world} describes.",
      "data_mismatch",
      call = call
    )
  }
  invisible(world)
}

# Which columns a submodel may drop, which it never can, and which only name
# groups.
projection_predictors <- function(info, call = rlang::caller_env()) {
  all <- union(info$fixed_vars, brms_group_term_vars(info$re_df))
  offset <- all.vars(info$brmsterms$dpars$mu$offset)
  group <- unique(unlist(strsplit(as.character(info$groups), ":", TRUE)))
  if (!length(setdiff(all, offset))) {
    abort_suppose(
      "The model has no predictors to leave out.",
      "unsupported",
      call = call
    )
  }
  list(
    all = all,
    offset = offset,
    population = setdiff(all, setdiff(group, info$fixed_vars))
  )
}

check_predictor_costs <- function(
  costs,
  units,
  predictors,
  call = rlang::caller_env()
) {
  if (is.null(costs)) {
    if (!is.null(units)) {
      abort_suppose(
        "{.arg cost_units} needs {.arg predictor_costs}.",
        call = call
      )
    }
    return(NULL)
  }
  if (is.null(units)) {
    abort_suppose(
      "Say what {.arg predictor_costs} are counted in with {.arg cost_units}.",
      call = call
    )
  }
  check_text(units, "cost_units")
  if (
    !is.numeric(costs) ||
      !all(is.finite(costs)) ||
      any(costs < 0) ||
      is.null(names(costs)) ||
      anyDuplicated(names(costs))
  ) {
    abort_suppose(
      "{.arg predictor_costs} must be named numbers, each zero or more.",
      call = call
    )
  }
  missing <- setdiff(predictors, names(costs))
  extra <- setdiff(names(costs), predictors)
  if (length(missing) || length(extra)) {
    abort_suppose(
      c(
        "{.arg predictor_costs} must name every predictor in the model once.",
        if (length(missing)) {
          c("x" = "Missing: {.val {missing}}. Use 0 if one is free.")
        },
        if (length(extra)) c("x" = "Not in the model: {.val {extra}}.")
      ),
      call = call
    )
  }
  costs[predictors]
}

projection_plan <- function(
  scheme,
  data,
  folds,
  group,
  time,
  k,
  loo_perturb_alpha,
  seed,
  call = rlang::caller_env()
) {
  given <- Filter(
    Negate(is.null),
    list(folds = folds, group = group, time = time)
  )
  if (identical(scheme, "loo")) {
    if (length(given)) {
      abort_suppose(
        "{.arg {names(given)}} appl{?ies/y} only to {.code validation_scheme = \"kfold\"}.",
        "validation_scheme",
        call = call
      )
    }
    loo_perturb_alpha <- loo_perturb_alpha %||% 10
    if (
      !is.numeric(loo_perturb_alpha) ||
        length(loo_perturb_alpha) != 1L ||
        !is.finite(loo_perturb_alpha) ||
        loo_perturb_alpha <= 0
    ) {
      abort_suppose(
        "{.arg loo_perturb_alpha} must be one number above zero.",
        call = call
      )
    }
    return(list(scheme = scheme, loo_perturb_alpha = loo_perturb_alpha))
  }
  if (!is.null(loo_perturb_alpha)) {
    abort_suppose(
      "{.arg loo_perturb_alpha} applies only to {.code validation_scheme = \"loo\"}.",
      "validation_scheme",
      call = call
    )
  }
  if (length(given) != 1L) {
    abort_suppose(
      c(
        "{.val kfold} needs exactly one of {.arg group}, {.arg time} or {.arg folds}, to say which observations stay together.",
        "i" = "For random folds, supply {.code folds = sample(rep_len(1:5, {nrow(data)}))}."
      ),
      "validation_scheme",
      call = call
    )
  }
  basis <- names(given)
  value <- given[[1]]
  n <- nrow(data)
  if (
    basis != "folds" &&
      is.character(value) &&
      length(value) == 1L &&
      value %in% names(data)
  ) {
    value <- data[[value]]
  }
  if (!is.atomic(value) || length(value) != n || anyNA(value)) {
    abort_suppose(
      c(
        "{.arg {basis}} needs one value for each of the {n} rows of the fitting data, with none missing.",
        if (basis != "folds") {
          c(
            "i" = "Or name one of its columns: {.val {names(data)}}. A fit keeps only the columns its formula uses."
          )
        }
      ),
      "validation_scheme",
      call = call
    )
  }
  if (basis != "folds") {
    check_count(k, "k", 2, n)
  }
  assigned <- switch(
    basis,
    folds = match(value, sort(unique(value))),
    group = group_folds(value, k, seed),
    time = time_folds(value, k, call)
  )
  if (max(assigned) < 2L) {
    abort_suppose(
      "{.arg {basis}} must have at least two different values.",
      "validation_scheme",
      call = call
    )
  }
  list(scheme = scheme, basis = basis, folds = assigned)
}

# Whole groups, each added to the smallest fold so far. Ties are random.
group_folds <- function(value, k, seed) {
  rows <- table(as.character(value))
  shuffled <- withr::with_seed(seed, sample.int(length(rows)))
  size <- numeric(min(k, length(rows)))
  fold <- stats::setNames(integer(length(rows)), names(rows))
  # The largest groups go first, so the folds end up close in size.
  for (g in shuffled[order(-rows[shuffled])]) {
    smallest <- which.min(size)
    fold[[g]] <- smallest
    size[smallest] <- size[smallest] + rows[[g]]
  }
  unname(fold[as.character(value)])
}

# Consecutive blocks with about as many rows each. A time is never divided.
time_folds <- function(value, k, call) {
  if (!is.numeric(value) || !all(is.finite(value))) {
    abort_suppose(
      "{.arg time} must hold finite numbers, such as days since the start.",
      "validation_scheme",
      call = call
    )
  }
  times <- sort(unique(value))
  k <- min(k, length(times))
  rows <- tabulate(match(value, times))
  before <- cumsum(rows) - rows
  block <- pmin(k, floor(k * before / sum(rows)) + 1)
  match(block, unique(block))[match(value, times)]
}

# A model cannot predict from a category that its fold never saw, or predict one.
check_fold_levels <- function(
  folds,
  data,
  outcome = FALSE,
  call = rlang::caller_env()
) {
  if (is.null(folds)) {
    return(invisible())
  }
  for (name in names(data)) {
    value <- data[[name]]
    if (is.numeric(value) && !outcome) {
      next
    }
    seen <- table(as.character(value), folds) > 0
    alone <- rownames(seen)[rowSums(seen) == 1]
    if (length(alone)) {
      abort_suppose(
        c(
          "{.val {name}} has {cli::qty(length(alone))}{?a level/levels} found in only one fold: {.val {alone}}.",
          "x" = if (outcome) {
            "A model fitted without that fold would not know {cli::qty(length(alone))}{?it/they} can happen."
          } else {
            "{cli::qty(length(alone))}{?Its effect/Their effects} cannot be learned when that fold is left out."
          },
          "i" = if (outcome) {
            "Choose folds that share every level."
          } else {
            "Choose folds that share every level, or model {.val {name}} as a group-level term."
          }
        ),
        "validation_scheme",
        call = call
      )
    }
  }
  invisible()
}

# The model's groups that have rows on both sides of a split.
split_groups <- function(folds, data, groups) {
  folds <- folds %||% seq_len(nrow(data))
  divided <- vapply(
    as.character(groups),
    function(g) {
      columns <- lapply(data[strsplit(g, ":", TRUE)[[1]]], as.character)
      label <- do.call(paste, c(unname(columns), sep = "\r"))
      any(tapply(folds, label, function(f) length(unique(f)) > 1L))
    },
    logical(1)
  )
  as.character(groups)[divided]
}

check_known_groups <- function(
  split,
  plan,
  reason,
  call = rlang::caller_env()
) {
  if (length(split) && is.null(reason)) {
    left_out <- if (identical(plan$scheme, "loo")) {
      "Leave-one-out leaves"
    } else {
      "These folds leave"
    }
    abort_suppose(
      c(
        "{left_out} out only part of a {.val {split}} group, so the scores would describe new observations of known groups.",
        "i" = "To test predictions for a new group, use {.code validation_scheme = \"kfold\"} and {.arg group}.",
        "i" = "If known groups are what you will predict, say so in {.arg known_groups_reason}."
      ),
      "known_groups",
      call = call
    )
  }
  if (!length(split) && !is.null(reason)) {
    abort_suppose(
      "{.arg known_groups_reason} does not apply: no group in this model is split by the validation.",
      "known_groups",
      call = call
    )
  }
  invisible()
}

# What the artifact adds to projpred's answer ----------------------------------

term_predictors <- function(term) {
  if (identical(term, "(Intercept)")) {
    return(character())
  }
  all.vars(str2lang(term))
}

# A predictor is paid for once, however many terms use it.
cumulative_costs <- function(terms, costs, always = character()) {
  measured <- Reduce(
    function(so_far, term) union(so_far, term_predictors(term)),
    terms,
    accumulate = TRUE,
    always
  )[-1]
  vapply(
    measured,
    function(names) sum(costs[intersect(names, names(costs))]),
    numeric(1)
  )
}

correlated_predictors <- function(data, threshold) {
  data <- data[vapply(data, function(v) length(unique(v)) > 1L, logical(1))]
  columns <- function(v) {
    if (is.numeric(v)) {
      return(matrix(v))
    }
    stats::model.matrix(~ factor(as.character(v)))[, -1, drop = FALSE]
  }
  if (length(data) < 2L) {
    return(list())
  }
  pairs <- utils::combn(names(data), 2, simplify = FALSE)
  found <- lapply(pairs, function(pair) {
    a <- data[[pair[1]]]
    b <- data[[pair[2]]]
    both_numeric <- is.numeric(a) && is.numeric(b)
    list(
      first = pair[1],
      second = pair[2],
      kind = if (both_numeric) "correlation" else "multiple correlation",
      value = if (both_numeric) {
        stats::cor(a, b)
      } else {
        min(1, stats::cancor(columns(a), columns(b))$cor[1])
      }
    )
  })
  found <- Filter(function(p) abs(p$value) >= threshold, found)
  found[order(-vapply(found, function(p) abs(p$value), numeric(1)))]
}

# What a projection takes over from the reference model as it is.
kept_parameters <- function(info, spec) {
  if (identical(info$family_key, "cumulative")) {
    "category thresholds"
  } else if (spec$ours) {
    spec$latent$parameters
  }
}

projection_limitations <- function(info, spec) {
  kept <- kept_parameters(info, spec)
  c(
    if (identical(spec$mode, "latent_response_scale")) {
      "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
    },
    if (length(kept)) {
      sprintf(
        "Submodels keep the reference model's %s instead of finding their own.",
        kept
      )
    },
    if (identical(spec$mode, "augmented_data")) {
      "A term enters a submodel for every outcome category at once."
    },
    if (spec$censored) {
      "A censored observation is scored by the probability of what was recorded, not by its unknown value."
    },
    if (identical(info$family_key, "binomial")) {
      "One observation is one row with all of its trials, so a whole row is left out at a time."
    }
  )
}

projection_concerns <- function(diagnostics, found) {
  sampling <- function(d, who) {
    c(
      if (is.null(d$max_rhat)) {
        sprintf("R-hat could not be read for %s.", who)
      } else if (d$max_rhat > 1.01) {
        sprintf(
          "R-hat reaches %.3f for %s, so its chains may not agree.",
          d$max_rhat,
          who
        )
      },
      if (is.null(d$min_bulk_ess)) {
        sprintf("Effective sample size could not be read for %s.", who)
      } else if (d$min_bulk_ess < 100) {
        sprintf(
          "Effective sample size falls to %.0f for %s.",
          d$min_bulk_ess,
          who
        )
      },
      if (is.null(d$divergences)) {
        sprintf("Divergent transitions could not be read for %s.", who)
      } else if (d$divergences > 0) {
        sprintf(
          "%s divergent transition%s for %s.",
          format_count(d$divergences),
          if (d$divergences == 1) "" else "s",
          who
        )
      }
    )
  }
  k <- found$pareto_k
  as.character(c(
    sampling(diagnostics, "the reference model"),
    if (!is.null(found$fold_diagnostics)) {
      sampling(found$fold_diagnostics, "the models refitted for the folds")
    },
    if (!is.null(k) && k$high > 0) {
      sprintf(
        "Leave-one-out is unreliable for %s of %s observations (Pareto k above %.2f). K-fold validation does not rely on it.",
        format_count(k$high),
        format_count(k$rows),
        k$threshold
      )
    },
    if (is.null(found$suggested_size)) {
      "No size that was searched came within one standard error of the reference model, so none is suggested."
    }
  ))
}

# Validation, printing and retention -------------------------------------------

validate_projection <- function(x) {
  check_seal(x, "suppose_projection")
  bad <- function(what) {
    abort_suppose("Invalid projection {what}.", "record")
  }
  numbers <- function(v, n, lower = -Inf, upper = Inf) {
    is.numeric(v) &&
      length(v) == n &&
      all(is.finite(v)) &&
      all(v >= lower & v <= upper)
  }
  for (field in c(
    "model_id",
    "title",
    "model_hash",
    "data_hash",
    "response",
    "outcome_units",
    "formula",
    "family",
    "link"
  )) {
    check_text(x$reference[[field]], field)
  }
  if (!numbers(c(x$reference$elpd, x$reference$elpd_se), 2L)) {
    bad("reference score")
  }
  if (
    !isTRUE(
      x$projection_mode %in%
        c("traditional", "latent_response_scale", "augmented_data")
    ) ||
      !identical(x$evaluation_scale, "response")
  ) {
    bad("mode or evaluation scale")
  }
  v <- x$validation
  if (!isTRUE(v$scheme %in% c("loo", "kfold")) || !isTRUE(v$search_validated)) {
    bad("validation scheme")
  }
  if (identical(v$scheme, "loo")) {
    if (!numbers(v$loo_perturb_alpha, 1L, 0)) {
      bad("validation scheme")
    }
  } else if (
    !isTRUE(v$fold_basis %in% c("folds", "group", "time")) ||
      length(v$fold_rows) < 2L ||
      !numbers(v$fold_rows, length(v$fold_rows), 1) ||
      sum(v$fold_rows) != x$reference$rows
  ) {
    bad("folds")
  }
  if (length(v$known_groups)) {
    check_text(v$known_groups_reason, "known_groups_reason")
  }

  path <- x$path
  n <- length(path$size)
  scores <- c("elpd", "elpd_se", "elpd_diff", "elpd_diff_se")
  if (
    n < 1L ||
      !isTRUE(all.equal(as.numeric(path$size), seq_len(n) - 1)) ||
      !is.character(path$term) ||
      length(path$term) != n ||
      !all(vapply(path[scores], numbers, logical(1), n = n))
  ) {
    bad("path")
  }
  if (is.null(x$costs) != is.null(path$cumulative_cost)) {
    bad("costs")
  }
  if (!is.null(x$costs)) {
    check_text(x$costs$units, "cost_units")
    if (
      !numbers(unlist(x$costs$predictors), length(x$costs$predictors), 0) ||
        !numbers(path$cumulative_cost, n, 0) ||
        is.unsorted(path$cumulative_cost)
    ) {
      bad("costs")
    }
  }
  if (
    !is.null(x$suggested_size) &&
      !(numbers(x$suggested_size, 1L, 0, n - 1) &&
        within_one_se(path, x$suggested_size))
  ) {
    bad("suggested size")
  }
  if (
    length(x$ranking$shares) != length(x$ranking$terms) ||
      !all(vapply(
        x$ranking$shares,
        numbers,
        logical(1),
        n = length(x$ranking$terms),
        lower = 0,
        upper = 1
      ))
  ) {
    bad("ranking")
  }
  for (pair in x$correlated$pairs) {
    if (!numbers(pair$value, 1L, -1, 1)) {
      bad("correlated predictors")
    }
  }
  check_text(x$correlated$note, "correlated note")
  check_strings(x$limitations, "limitations")
  for (field in c("engine", "version", "brms_version", "created_at")) {
    check_text(x$provenance[[field]], field)
  }
  invisible(x)
}

# The share of folds whose own search had this term among its first `size`.
fold_shares <- function(x) {
  shares <- do.call(rbind, x$ranking$shares)
  vapply(
    seq_along(x$ranking$terms),
    function(j) sum(shares[seq_len(j), j]),
    numeric(1)
  )
}

#' @export
print.suppose_projection <- function(x, ...) {
  validate_projection(x)
  v <- x$validation
  cli::cli_h2("Smaller versions of {x$reference$title}")
  cli::cli_text(
    "Reference model: {.code {x$reference$formula}} ({x$reference$family}), {format_count(x$reference$rows)} observations."
  )
  basis <- switch(
    v$fold_basis %||% "loo",
    loo = "one observation at a time",
    group = "whole groups",
    time = "blocks of time",
    folds = "the supplied folds"
  )
  cli::cli_text(
    "Scores leave out {basis}{if (is.null(v$fold_rows)) '' else sprintf(' (%d folds)', length(v$fold_rows))}, and the search was repeated each time."
  )
  rows <- projection_rows(x)
  shown <- data.frame(
    size = rows$size,
    adds = rows$adds,
    elpd_diff = sprintf("%.1f", rows$difference),
    se = sprintf("%.1f", rows$se)
  )
  if (!is.null(x$costs)) {
    shown$cost <- format(rows$cost, trim = TRUE)
  }
  shown$found_by <- ifelse(
    is.na(rows$found_by),
    "",
    paste0(floor(100 * rows$found_by + 1e-9), "% of folds")
  )
  cli::cli_verbatim(utils::capture.output(print(shown, row.names = FALSE)))
  if (!is.null(x$reference_size)) {
    cli::cli_text(
      "Size {x$reference_size} has every term, so it is the reference model itself."
    )
  }
  if (!is.null(x$costs)) {
    cli::cli_text(
      "Cost is counted in {x$costs$units}, once for each predictor."
    )
  }
  if (!is.null(x$suggested_size)) {
    chosen <- rows$adds[rows$size > 0 & rows$size <= x$suggested_size]
    cli::cli_text(
      "projpred suggests size {x$suggested_size}{if (length(chosen)) paste0(': ', paste(chosen, collapse = ', ')) else ' (no predictors)'}. That is a rule of thumb, not a decision."
    )
  }
  for (pair in x$correlated$pairs) {
    cli::cli_text(
      "{pair$first} and {pair$second} move together ({pair$kind} {sprintf('%.2f', pair$value)})."
    )
  }
  if (length(x$correlated$pairs)) {
    cli::cli_text("{x$correlated$note}")
  } else {
    cli::cli_text("A selected predictor is not shown to be a cause.")
  }
  for (concern in x$concerns) {
    cli::cli_text("Check: {concern}")
  }
  invisible(x)
}

#' Keep a comparison of submodels, and what you decided
#'
#' Adds the result of [compare_submodels()] to a record. With `selected_size`, it
#' also adds your decision: use a submodel, or keep the reference model. The size
#' that projpred suggests is never recorded as a decision for you.
#'
#' Nothing already in the record changes. The claim, the snapshots and any earlier
#' decisions stay as they are, and a new decision is added after them. Adding the
#' same comparison twice has no effect.
#'
#' Records that hold a comparison use schema 18, which earlier versions of Suppose
#' cannot read.
#' @section Choosing other terms:
#' `selected_size` stands for the terms the search had found by that size. To choose
#' different ones, such as a cheaper predictor that moves with a selected one, make
#' the snapshot with `project_submodel(terms = )` and give it as `submodel`. The
#' decision then records its terms. The record says that the comparison did not
#' score them.
#' @param x An elicitation record that holds the reference model's snapshot. Add
#'   it with [record_model_world()].
#' @param projection A result of [compare_submodels()].
#' @param selected_size Your decision: the number of terms to keep, or
#'   `"keep_reference"`. Leave it out to keep the comparison without deciding.
#' @param reason Why you decided this.
#' @param author Who decided.
#' @param reviewed Must be `TRUE` once you have reviewed the scores, the predictors
#'   that move together, the concerns and the limitations.
#' @param submodel Optional snapshot from [project_submodel()] to keep with the
#'   decision: the submodel you chose, or the one you compared before keeping the
#'   reference model.
#' @return The updated record.
#' @seealso [plot_projection()] to see the comparison before you decide.
#' @export
#' @examples
#' \dontrun{
#' comparison <- compare_submodels(fit, world, validation_scheme = "loo")
#' record <- record_projection(
#'   record,
#'   comparison,
#'   selected_size = 1,
#'   reason = "The probe costs $2 and moves with the oven reading.",
#'   author = "Process engineer",
#'   reviewed = TRUE,
#'   submodel = project_submodel(fit, world, comparison, terms = "probe")
#' )
#' }
record_projection <- function(
  x,
  projection,
  selected_size = NULL,
  reason = NULL,
  author = NULL,
  reviewed = FALSE,
  submodel = NULL
) {
  validate_record(x)
  validate_projection(projection)
  check_projection_world(projection, x$model_worlds)
  choice <- if (!is.null(selected_size)) {
    projection_choice(
      projection,
      selected_size,
      submodel,
      reason,
      author,
      reviewed
    )
  } else if (
    !is.null(reason) ||
      !is.null(author) ||
      !is.null(submodel) ||
      !isFALSE(reviewed)
  ) {
    abort_suppose(c(
      "Say what you decided with {.arg selected_size}: a number of terms, or {.val keep_reference}.",
      "i" = "To keep a snapshot without deciding, use {.fn record_model_world}."
    ))
  }
  x$schema_version <- max(x$schema_version, 18L)
  if (!projection$id %in% vapply(x$projections, `[[`, character(1), "id")) {
    x$projections <- c(x$projections, list(projection))
  }
  if (!is.null(submodel)) {
    x <- record_model_world(x, submodel)
  }
  if (!is.null(choice)) {
    x$projection_choices <- c(x$projection_choices, list(choice))
  }
  validate_record(x)
  x
}

check_projection_world <- function(
  projection,
  worlds,
  call = rlang::caller_env()
) {
  ids <- vapply(worlds, `[[`, character(1), "id")
  at <- match(projection$reference$model_id, ids)
  if (is.na(at)) {
    abort_suppose(
      "The record does not hold the reference model of this comparison. Add its snapshot with {.fn record_model_world} first.",
      "reference",
      call = call
    )
  }
  hashes <- c("model_hash", "data_hash")
  if (
    !identical(
      unlist(projection$reference[hashes]),
      unlist(worlds[[at]]$provenance[hashes])
    )
  ) {
    abort_suppose(
      "This comparison and the snapshot it names describe different fits.",
      "reference",
      call = call
    )
  }
  invisible()
}

validate_projections <- function(x) {
  if (is.null(x$projections)) {
    return(invisible(x))
  }
  if (x$schema_version < 18L || !is.list(x$projections)) {
    abort_suppose("Invalid projection collection.", "record")
  }
  for (projection in x$projections) {
    validate_projection(projection)
    check_projection_world(projection, x$model_worlds)
  }
  if (anyDuplicated(vapply(x$projections, `[[`, character(1), "id"))) {
    abort_suppose("Duplicate submodel comparisons.", "record")
  }
  invisible(x)
}
