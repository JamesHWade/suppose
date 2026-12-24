# Runs projpred on a brms reference model. projpred does the search, the
# projections and the cross-validation. This file says which models it is given,
# how, and what is kept of the answer.

# How each family is projected:
#
# - "traditional" and "augmented_data" project onto the outcome's own likelihood.
# - "latent_response_scale" projects the linear predictor, then scores submodels
#   on the outcome. For that projpred needs the outcome's likelihood. It has one
#   for `cumulative`; `latent` supplies the others, and those of censored data.
#   `random` simulates outcomes, and `average` is their mean where the inverse link
#   does not give it.
projection_families <- function() {
  binary <- c("logit", "probit", "cloglog")
  list(
    gaussian = list(
      links = "identity",
      mode = "traditional",
      latent = list(
        scale = "sigma",
        density = function(y, mean, scale, p) {
          stats::dnorm(y, mean, scale, log = TRUE)
        },
        cdf = function(y, mean, scale, p, ...) {
          stats::pnorm(y, mean, scale, ...)
        },
        random = function(n, mean, scale, p) stats::rnorm(n, mean, scale)
      )
    ),
    lognormal = list(
      links = "identity",
      mode = "latent_response_scale",
      latent = list(
        scale = "sigma",
        density = function(y, mean, scale, p) {
          stats::dlnorm(y, mean, scale, log = TRUE)
        },
        cdf = function(y, mean, scale, p, ...) {
          stats::plnorm(y, mean, scale, ...)
        },
        random = function(n, mean, scale, p) stats::rlnorm(n, mean, scale),
        average = function(mean, scale) exp(mean + scale^2 / 2)
      )
    ),
    student = list(
      links = "identity",
      mode = "latent_response_scale",
      latent = list(
        parameters = "nu",
        scale = "sigma",
        density = function(y, mean, scale, p) {
          stats::dt((y - mean) / scale, df = p$nu, log = TRUE) - log(scale)
        },
        cdf = function(y, mean, scale, p, ...) {
          stats::pt((y - mean) / scale, df = p$nu, ...)
        },
        random = function(n, mean, scale, p) {
          mean + scale * stats::rt(n, df = p$nu)
        }
      )
    ),
    gamma = list(
      links = "log",
      mode = "latent_response_scale",
      latent = list(
        parameters = "shape",
        density = function(y, mean, scale, p) {
          stats::dgamma(y, p$shape, rate = p$shape / mean, log = TRUE)
        },
        cdf = function(y, mean, scale, p, ...) {
          stats::pgamma(y, p$shape, rate = p$shape / mean, ...)
        },
        random = function(n, mean, scale, p) {
          stats::rgamma(n, p$shape, rate = p$shape / mean)
        }
      )
    ),
    beta = list(
      links = "logit",
      mode = "latent_response_scale",
      latent = list(
        parameters = "phi",
        density = function(y, mean, scale, p) {
          stats::dbeta(y, mean * p$phi, (1 - mean) * p$phi, log = TRUE)
        },
        cdf = function(y, mean, scale, p, ...) {
          stats::pbeta(y, mean * p$phi, (1 - mean) * p$phi, ...)
        },
        random = function(n, mean, scale, p) {
          stats::rbeta(n, mean * p$phi, (1 - mean) * p$phi)
        }
      )
    ),
    poisson = list(
      links = "log",
      mode = "traditional",
      latent = list(
        density = function(y, mean, scale, p) {
          stats::dpois(y, mean, log = TRUE)
        },
        cdf = function(y, mean, scale, p, ...) stats::ppois(y, mean, ...),
        random = function(n, mean, scale, p) stats::rpois(n, mean)
      )
    ),
    negbinomial = list(
      links = "log",
      mode = "latent_response_scale",
      latent = list(
        parameters = "shape",
        density = function(y, mean, scale, p) {
          stats::dnbinom(y, size = p$shape, mu = mean, log = TRUE)
        },
        cdf = function(y, mean, scale, p, ...) {
          stats::pnbinom(y, size = p$shape, mu = mean, ...)
        },
        random = function(n, mean, scale, p) {
          stats::rnbinom(n, size = p$shape, mu = mean)
        }
      )
    ),
    bernoulli = list(links = binary, mode = "traditional"),
    binomial = list(links = binary, mode = "traditional"),
    cumulative = list(links = binary, mode = "latent_response_scale"),
    categorical = list(links = "logit", mode = "augmented_data")
  )
}

projection_spec <- function(info, call = rlang::caller_env()) {
  refuse <- function(...) {
    abort_suppose(c(...), "unsupported", call = call, .envir = parent.frame())
  }
  key <- info$family_key
  spec <- projection_families()[[key]]
  if (!info$family$link %in% spec$links) {
    refuse(
      "Submodels of a {.val {key}} model need the {.or {.val {spec$links}}} link, not {.val {info$family$link}}."
    )
  }
  if ("trunc" %in% info$active_adforms) {
    refuse("{.pkg projpred} cannot project a model with {.fn trunc}.")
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
  has_offset <- !all(vapply(
    info$brmsterms$dpars,
    function(part) is.null(part$offset),
    logical(1)
  ))
  if (identical(spec$mode, "augmented_data") && has_offset) {
    refuse(
      "{.pkg projpred} cannot project a {.val {key}} model with {.fn offset}."
    )
  }
  spec$censored <- "cens" %in% info$active_adforms
  if (spec$censored && is.null(spec$latent)) {
    refuse("Submodels of a censored {.val {key}} model cannot be compared.")
  }
  if (spec$censored) {
    spec$mode <- "latent_response_scale"
  }
  spec$ours <- identical(spec$mode, "latent_response_scale") &&
    !is.null(spec$latent)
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

# The log probability between two points. Far from the center both ends round to the
# same probability, so work on the log scale and from the nearer tail.
log_interval <- function(cdf, from, to) {
  log_minus <- function(a, b) a + log1p(-exp(b - a))
  below <- cdf(to, log.p = TRUE)
  above <- cdf(from, lower.tail = FALSE, log.p = TRUE)
  ifelse(
    below < above,
    log_minus(below, cdf(from, log.p = TRUE)),
    log_minus(above, cdf(to, lower.tail = FALSE, log.p = TRUE))
  )
}

# projpred may project clusters of draws. Then each of the family's other parameters
# is averaged over the same clusters.
cluster_parameters <- function(latent, draws, cl_ref, wdraws_ref) {
  if (!length(latent$parameters)) {
    return(list())
  }
  averaged <- projpred_fun("cl_agg")(draws, cl = cl_ref, wdraws = wdraws_ref)
  p <- lapply(seq_along(latent$parameters), function(j) {
    as.vector(averaged[, j])
  })
  stats::setNames(p, latent$parameters)
}

# In these functions, `ilpreds` has one row per projected draw and one column per
# observation.
latent_log_density <- function(latent, draws, censored = FALSE) {
  log_density <- function(
    ilpreds,
    dis = rep(NA, nrow(ilpreds)),
    y_oscale,
    wobs = rep(1, ncol(ilpreds)),
    cens,
    cl_ref,
    wdraws_ref = rep(1, length(cl_ref))
  ) {
    p <- cluster_parameters(latent, draws, cl_ref, wdraws_ref)
    side <- if (censored) cens[, 1] else rep(0, length(y_oscale))
    out <- matrix(nrow = nrow(ilpreds), ncol = ncol(ilpreds))
    for (kind in unique(side)) {
      at <- which(side == kind)
      by_row <- function(v) {
        matrix(v[at], nrow(ilpreds), length(at), byrow = TRUE)
      }
      y <- by_row(y_oscale)
      # Everything else has one value per row, so it recycles down the columns.
      mean <- ilpreds[, at, drop = FALSE]
      upto <- function(q, ...) latent$cdf(q, mean, dis, p, ...)
      # The probability of what was recorded, as brms has it.
      out[, at] <- switch(
        as.character(kind),
        "0" = latent$density(y, mean, dis, p),
        "1" = upto(y, lower.tail = FALSE, log.p = TRUE),
        "-1" = upto(y, log.p = TRUE),
        "2" = log_interval(upto, y, by_row(cens[, 2]))
      )
    }
    out * matrix(wobs, nrow(out), ncol(out), byrow = TRUE)
  }
  if (censored) {
    attr(log_density, "cens_var") <- ~ cbind(.censored, .censored_to)
  }
  log_density
}

latent_sampler <- function(latent, draws) {
  function(
    ilpreds_resamp,
    dis_resamp,
    wobs,
    cl_ref,
    wdraws_ref = rep(1, length(cl_ref)),
    idxs_prjdraws
  ) {
    p <- cluster_parameters(latent, draws, cl_ref, wdraws_ref)
    p <- lapply(p, `[`, idxs_prjdraws)
    n <- length(ilpreds_resamp)
    matrix(
      latent$random(n, ilpreds_resamp, dis_resamp, p),
      nrow(ilpreds_resamp)
    )
  }
}

latent_average <- function(latent) {
  if (is.null(latent$average)) {
    return(NULL)
  }
  function(ilpreds, dis, cl_ref, wdraws_ref = rep(1, length(cl_ref))) {
    latent$average(ilpreds, dis)
  }
}

# projpred reads these beside the outcome: how each one was censored, coded as in
# brms, and the end of an interval. It accepts no missing values, so where there is
# no interval the end is 0, which is never read.
censoring_columns <- function(model) {
  cens <- brms_parse_cens(
    brms::brmsterms(stats::formula(model))$adforms,
    model$data
  )
  codes <- c(exact = 0, right = 1, left = -1, interval = 2)
  end <- numeric(length(cens$status))
  within <- cens$status == "interval"
  end[within] <- cens$y2[within]
  data.frame(.censored = unname(codes[cens$status]), .censored_to = end)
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
  if (!spec$ours) {
    return(projpred_fun("get_refmodel")(
      model,
      latent = identical(spec$mode, "latent_response_scale"),
      cvfun = refit_folds,
      brms_seed = seed
    ))
  }
  # brms builds this object for some of these families, but not for Gamma or Beta
  # (brms 2.24.1), and without the outcome's likelihood. Building it here treats
  # them all alike.
  draws <- brms_posterior_draws(model)
  fam <- stats::family(model)
  link <- stats::make.link(fam$link)
  latent <- spec$latent
  parameters <- draws[, latent$parameters, drop = FALSE]
  formula <- stats::formula(model)$formula
  # The left side may hold cens(); only the outcome's name belongs here.
  formula[[2]] <- brms_response(formula)
  offset <- brms::brmsterms(stats::formula(model))$dpars$mu$offset
  data <- as.data.frame(model$data)
  if (spec$censored) {
    data <- cbind(data, censoring_columns(model))
  }
  suppressMessages(projpred_fun("init_refmodel")(
    model,
    data = data,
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
        family = fam$family,
        link = fam$link,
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
    # projpred widens this by the signal that a submodel loses.
    dis = if (!is.null(latent$scale)) as.vector(draws[, latent$scale]),
    cvfun = refit_folds,
    # Each fold's model has its own draws of the other parameters.
    cvrefbuilder = function(fit) {
      projection_refmodel(fit, spec, seed, refit = TRUE)
    },
    called_from_cvrefbuilder = refit,
    latent = TRUE,
    latent_ll_oscale = latent_log_density(latent, parameters, spec$censored),
    latent_ppd_oscale = latent_sampler(latent, parameters),
    latent_epred = latent_average(latent)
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

# Runs projpred without touching the caller's random numbers. Its warnings are
# returned, so that they can be kept with the result.
run_projpred <- function(code, task, call) {
  warned <- character()
  value <- tryCatch(
    withCallingHandlers(
      withr::with_preserve_seed(code),
      warning = function(w) {
        warned <<- c(warned, trimws(cli::ansi_strip(conditionMessage(w))))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      abort_suppose(
        "{.pkg projpred} could not {task}; nothing was retained.",
        "projection_failed",
        parent = e,
        call = call,
        .envir = rlang::env(task = task)
      )
    }
  )
  list(value = value, warnings = unique(warned))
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
  ran <- run_projpred(
    {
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
    },
    "compare submodels of this model",
    call
  )
  result <- ran$value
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
    warnings = ran$warnings
  )
}

# Projects the reference model onto `terms`, and predicts at `newdata`.
projpred_predict <- function(
  model,
  spec,
  terms,
  newdata,
  draws,
  seed,
  call = rlang::caller_env()
) {
  ran <- run_projpred(
    {
      submodel <- projpred_fun("project")(
        projection_refmodel(model, spec, seed),
        predictor_terms = terms,
        ndraws = draws,
        seed = seed,
        verbose = 0
      )
      # The effect of a new group is drawn at random. One seed for both gives it the
      # same effect in the expected and the simulated outcomes of a draw.
      list(
        # projpred spreads the draws it uses evenly over the posterior.
        draw_ids = which(!is.na(submodel$cl_ref)),
        expected = projpred_fun("proj_epred")(submodel, newdata, .seed = seed),
        future = projpred_fun("proj_predict")(submodel, newdata, .seed = seed)
      )
    },
    "predict from this submodel",
    call
  )
  out <- ran$value
  shape <- c(length(out$draw_ids), nrow(newdata))
  if (
    !identical(dim(out$expected)[1:2], shape) ||
      !identical(dim(out$future), shape) ||
      !all(is.finite(out$expected)) ||
      !all(is.finite(out$future))
  ) {
    abort_suppose(
      "{.pkg projpred} did not predict every outcome; nothing was retained.",
      "projection_failed",
      call = call
    )
  }
  c(
    out,
    list(
      version = as.character(utils::packageVersion("projpred")),
      warnings = ran$warnings
    )
  )
}
