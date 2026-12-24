# Runs projpred on a brms reference model. projpred does the search, the
# projections and the cross-validation. This file says which models it is given,
# how, and what is kept of the answer.

# A family is projected directly, or through its linear predictor ("latent").
# For the latent ones projpred needs the outcome's own likelihood; without it,
# leave-one-out weights and outcome-scale scores do not exist.
projection_families <- function() {
  list(
    gaussian = list(link = "identity", mode = "traditional"),
    poisson = list(link = "log", mode = "traditional"),
    negbinomial = list(
      link = "log",
      mode = "latent_response_scale",
      parameters = "shape",
      log_density = function(y, mean, scale, p) {
        stats::dnbinom(y, size = p$shape, mu = mean, log = TRUE)
      }
    ),
    gamma = list(
      link = "log",
      mode = "latent_response_scale",
      parameters = "shape",
      log_density = function(y, mean, scale, p) {
        stats::dgamma(y, shape = p$shape, rate = p$shape / mean, log = TRUE)
      }
    ),
    beta = list(
      link = "logit",
      mode = "latent_response_scale",
      parameters = "phi",
      log_density = function(y, mean, scale, p) {
        stats::dbeta(y, mean * p$phi, (1 - mean) * p$phi, log = TRUE)
      }
    ),
    student = list(
      link = "identity",
      mode = "latent_response_scale",
      parameters = "nu",
      # projpred widens sigma by the signal a submodel loses.
      scale = "sigma",
      log_density = function(y, mean, scale, p) {
        stats::dt((y - mean) / scale, df = p$nu, log = TRUE) - log(scale)
      }
    )
  )
}

projection_spec <- function(info, call = rlang::caller_env()) {
  refuse <- function(...) {
    abort_suppose(c(...), "unsupported", call = call, .envir = parent.frame())
  }
  families <- projection_families()
  spec <- families[[info$family_key]]
  if (is.null(spec)) {
    refuse(
      "Submodels of a {.val {info$family_key}} model cannot be compared yet.",
      "i" = "Supported families: {.val {names(families)}}."
    )
  }
  if (!identical(info$family$link, spec$link)) {
    refuse(
      "Submodels of a {.val {info$family_key}} model need the {.val {spec$link}} link, not {.val {info$family$link}}."
    )
  }
  if (length(info$active_adforms)) {
    refuse(
      "Submodels of a model with {.fn {info$active_adforms}} cannot be compared yet."
    )
  }
  if (isTRUE(info$autocor$present)) {
    refuse(
      "{.pkg projpred} cannot project a model with correlation terms such as {.fn {info$autocor$kinds}}.",
      "i" = "If a model without them passes your checks, use it as the reference, with {.code validation_scheme = \"kfold\"} and {.arg time}."
    )
  }
  if (info$is_nl) {
    refuse("{.pkg projpred} cannot project a nonlinear formula.")
  }
  if (length(info$aux_dpars)) {
    refuse(
      "{.pkg projpred} cannot project a model with its own formula for {.val {info$aux_dpars}}."
    )
  }
  spec
}

# One place to reach projpred, so tests can stand in for it.
projpred_fun <- function(name) getExportedValue("projpred", name)
require_projpred <- function() {
  rlang::check_installed(
    "projpred",
    version = "3.1.0",
    reason = "to compare smaller versions of a model."
  )
}

# projpred passes one row per projected draw, or per cluster of draws, and expects
# the family's other parameters averaged over the same clusters.
latent_log_density <- function(spec, draws) {
  function(
    ilpreds,
    dis = rep(NA, nrow(ilpreds)),
    y_oscale,
    wobs = rep(1, ncol(ilpreds)),
    cens,
    cl_ref,
    wdraws_ref = rep(1, length(cl_ref))
  ) {
    size <- dim(ilpreds)
    p <- projpred_fun("cl_agg")(draws, cl = cl_ref, wdraws = wdraws_ref)
    p <- lapply(seq_along(spec$parameters), function(j) as.vector(p[, j]))
    names(p) <- spec$parameters
    y <- matrix(y_oscale, size[1], size[2], byrow = TRUE)
    weights <- matrix(wobs, size[1], size[2], byrow = TRUE)
    # Everything else has one value per row, so it recycles down the columns.
    weights * matrix(spec$log_density(y, ilpreds, dis, p), size[1], size[2])
  }
}

# What the formula adds to the linear predictor without estimating it.
offset_values <- function(offset, data) {
  if (is.null(offset)) {
    return(rep(0, nrow(data)))
  }
  as.vector(stats::model.offset(stats::model.frame(offset, data)))
}

projection_refmodel <- function(model, spec, seed, refit = FALSE) {
  refit_folds <- function(folds, ...) {
    brms::kfold(
      model,
      K = max(folds),
      folds = folds,
      save_fits = TRUE,
      seed = seed,
      refresh = 0
    )$fits[, "fit"]
  }
  if (identical(spec$mode, "traditional")) {
    return(projpred_fun("get_refmodel")(
      model,
      cvfun = refit_folds,
      brms_seed = seed
    ))
  }
  # brms builds this object for some of these families, but not for Gamma or Beta
  # (brms 2.24.1). Building it here treats them all alike.
  draws <- brms_posterior_draws(model)
  link <- stats::make.link(spec$link)
  formula <- stats::formula(model)$formula
  offset <- brms::brmsterms(stats::formula(model))$dpars$mu$offset
  suppressMessages(projpred_fun("init_refmodel")(
    model,
    data = as.data.frame(model$data),
    formula = formula,
    # Every submodel keeps the offset. projpred takes it to be zero unless told, and
    # would then ask the predictors to make up for it.
    extract_model_data = function(object, newdata, extract_y = TRUE, ...) {
      list(
        y = if (extract_y) newdata[[as.character(formula[[2]])]],
        weights = rep(1, nrow(newdata)),
        offset = offset_values(offset, newdata)
      )
    },
    family = structure(
      list(
        family = stats::family(model)$family,
        link = spec$link,
        linkfun = link$linkfun,
        linkinv = link$linkinv
      ),
      class = "family"
    ),
    ref_predfun = function(fit, newdata = NULL) {
      # A held-out group is new to its fold's model, so its effect is drawn. The
      # seed makes repeated calls describe the same group.
      t(withr::with_seed(
        seed,
        brms::posterior_linpred(
          fit,
          newdata = newdata,
          allow_new_levels = TRUE,
          sample_new_levels = "gaussian"
        )
      ))
    },
    dis = if (!is.null(spec$scale)) as.vector(draws[, spec$scale]),
    cvfun = refit_folds,
    # Each fold's model has its own draws of the other parameters.
    cvrefbuilder = function(fit) {
      projection_refmodel(fit, spec, seed, refit = TRUE)
    },
    called_from_cvrefbuilder = refit,
    latent = TRUE,
    latent_ll_oscale = latent_log_density(
      spec,
      draws[, spec$parameters, drop = FALSE]
    )
  ))
}

worst_diagnostics <- function(all) {
  # Unknown for one fold is unknown for all of them.
  worst <- function(field, pick) {
    values <- lapply(all, `[[`, field)
    if (any(vapply(values, is.null, logical(1)))) {
      return(NULL)
    }
    pick(unlist(values))
  }
  list(
    max_rhat = worst("max_rhat", max),
    min_bulk_ess = worst("min_bulk_ess", min),
    divergences = worst("divergences", sum)
  )
}

# The rule behind a suggested size: at most one standard error (of the difference)
# below the reference model.
within_one_se <- function(path, size) {
  at <- match(size, path$size)
  isTRUE(path$elpd_diff[at] + path$elpd_diff_se[at] >= -1e-8)
}

# Everything kept from projpred, as plain numbers and text.
projpred_compare <- function(
  model,
  spec,
  plan,
  max_terms,
  seed,
  call = rlang::caller_env()
) {
  warned <- character()
  result <- tryCatch(
    withCallingHandlers(
      withr::with_preserve_seed({
        refmodel <- projection_refmodel(model, spec, seed)
        fold_fits <- NULL
        cv <- if (identical(plan$scheme, "loo")) {
          list(cv_method = "LOO", loo_perturb_alpha = plan$loo_perturb_alpha)
        } else {
          fold_fits <- projpred_fun("run_cvfun")(
            refmodel,
            folds = plan$folds,
            seed = seed
          )
          list(cv_method = "kfold", cvfits = fold_fits)
        }
        selection <- do.call(
          projpred_fun("cv_varsel"),
          c(
            list(
              refmodel,
              method = "forward",
              validate_search = TRUE,
              nterms_max = max_terms,
              seed = seed,
              verbose = 0
            ),
            cv
          )
        )
        scores <- summary(
          selection,
          stats = "elpd",
          type = c("mean", "se", "diff", "diff.se")
        )
        ranking <- projpred_fun("ranking")(selection)
        list(
          selection = selection,
          scores = scores,
          shares = projpred_fun("cv_proportions")(ranking),
          suggested = projpred_fun("suggest_size")(selection, warnings = FALSE),
          fold_diagnostics = if (!is.null(fold_fits)) {
            worst_diagnostics(lapply(
              fold_fits,
              function(fit) suppressWarnings(brms_extract_diagnostics(fit))
            ))
          }
        )
      }),
      warning = function(w) {
        warned <<- c(warned, trimws(cli::ansi_strip(conditionMessage(w))))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      abort_suppose(
        "{.pkg projpred} could not compare submodels of this model; nothing was retained.",
        "projection_failed",
        parent = e,
        call = call
      )
    }
  )
  scores <- result$scores$perf_sub
  path <- list(
    size = as.integer(scores$size),
    term = as.character(scores$ranking_fulldata),
    elpd = as.numeric(scores$elpd),
    elpd_se = as.numeric(scores$elpd.se),
    elpd_diff = as.numeric(scores$elpd.diff),
    elpd_diff_se = as.numeric(scores$elpd.diff.se)
  )
  reference <- as.numeric(result$scores$perf_ref[c("elpd", "elpd.se")])
  if (!all(is.finite(c(unlist(path[-2]), reference)))) {
    abort_suppose(
      "{.pkg projpred} did not score every submodel; nothing was retained.",
      "projection_failed",
      call = call
    )
  }
  selection <- result$selection
  high <- result$scores$pareto_k_high$ref
  list(
    path = path,
    reference = list(elpd = reference[1], elpd_se = reference[2]),
    # At this size projpred reports the reference model, not a projection.
    reference_size = if (!is.null(result$scores$full_ref_size)) {
      as.integer(result$scores$full_ref_size)
    },
    # When no size is good enough, projpred names the largest one it searched.
    suggested_size = if (within_one_se(path, result$suggested)) {
      as.integer(result$suggested)
    },
    ranking = list(
      terms = colnames(result$shares),
      shares = lapply(seq_len(nrow(result$shares)), function(j) {
        as.numeric(result$shares[j, ])
      })
    ),
    pareto_k = if (identical(plan$scheme, "loo")) {
      list(
        high = as.integer(high[["n_high"]]),
        rows = as.integer(high[["n"]]),
        threshold = as.numeric(high[["threshold"]]),
        max = max(selection$loo_ref$diagnostics$pareto_k)
      )
    },
    fold_diagnostics = result$fold_diagnostics,
    search_draws = as.integer(selection$nprjdraws_search),
    scoring_draws = as.integer(selection$nprjdraws_eval),
    version = as.character(selection$projpred_version),
    warnings = unique(warned)
  )
}
