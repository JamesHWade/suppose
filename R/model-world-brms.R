# What inspect_model() needs to know about a brms fit: which models it accepts,
# what their formulas say, and how to simulate from them. The formula is read
# through brms::brmsterms(), so anything not listed here is refused by name.

brms_supported_families <- function() {
  list(
    gaussian = list(links = c("identity", "log"), outcome_type = "continuous"),
    lognormal = list(links = "identity", outcome_type = "continuous"),
    student = list(links = c("identity", "log"), outcome_type = "continuous"),
    gamma = list(links = c("log", "identity"), outcome_type = "continuous"),
    beta = list(links = "logit", outcome_type = "continuous"),
    poisson = list(links = "log", outcome_type = "count"),
    negbinomial = list(links = "log", outcome_type = "count")
  )
}

brms_collect_calls <- function(expr) {
  if (is.null(expr) || !is.call(expr)) {
    return(character())
  }
  head_name <- if (is.symbol(expr[[1]])) as.character(expr[[1]]) else ""
  children <- unlist(
    lapply(as.list(expr)[-1], brms_collect_calls),
    use.names = FALSE
  )
  c(head_name, children)
}

brms_introspect_model <- function(model, call = rlang::caller_env()) {
  if (!inherits(model, "brmsfit")) {
    abort_suppose("{.arg model} must be a fitted {.cls brmsfit}.", call = call)
  }
  if (!identical(model$algorithm, "sampling")) {
    abort_suppose(
      "This adapter requires an MCMC sampling fit ({.code algorithm = \"sampling\"}), not {.val {model$algorithm %||% 'unknown'}}.",
      "unsupported",
      call = call
    )
  }
  if (identical(attr(model$prior, "sample_prior"), "only")) {
    abort_suppose(
      "A prior-only fit needs a separate prior-predictive contract; this adapter describes fitted posterior predictions.",
      "unsupported",
      call = call
    )
  }
  if (length(model$stanvars)) {
    abort_suppose(
      "Custom Stan code ({.arg stanvars}) requires a separate prediction contract.",
      "unsupported",
      call = call
    )
  }
  if (length(model$data2)) {
    abort_suppose(
      "Models requiring external {.arg data2} matrices (such as spatial car/sar models) are not supported.",
      "unsupported",
      call = call
    )
  }
  fam <- stats::family(model)
  if (
    is.null(fam) ||
      inherits(fam, "customfamily") ||
      identical(fam$family, "custom")
  ) {
    abort_suppose(
      "Custom brms families are not supported by {.fn inspect_model}.",
      "unsupported",
      call = call
    )
  }
  form <- stats::formula(model)
  bt <- tryCatch(
    brms::brmsterms(form),
    error = function(e) {
      abort_suppose(
        "Could not introspect model formula via {.fn brms::brmsterms}.",
        "unsupported",
        parent = e,
        call = call
      )
    }
  )
  if (inherits(bt, "mvbrmsterms") || !inherits(bt, "brmsterms")) {
    abort_suppose(
      "Multivariate brms models are not supported; supply a univariate {.cls brmsfit}.",
      "unsupported",
      call = call
    )
  }
  supported <- brms_supported_families()
  fam_key <- tolower(fam$family)
  if (
    !fam_key %in% names(supported) ||
      !fam$link %in% supported[[fam_key]]$links
  ) {
    abort_suppose(
      c(
        "Unsupported family/link {.val {fam$family}} ({.val {fam$link}}).",
        "i" = "Supported families: {.val {names(supported)}}."
      ),
      "unsupported",
      call = call
    )
  }
  response <- form$formula[[2]]
  while (is.call(response) && identical(response[[1]], quote(`|`))) {
    response <- response[[2]]
  }
  if (!is.symbol(response)) {
    abort_suppose(
      c(
        "The formula computes its response: {.code {rlang::as_label(response)}}.",
        "x" = "Predictions would be on that scale, but the data and units describe the original outcome.",
        "i" = "Add the computed outcome to the data as its own column and refit, or use a family such as {.fn brms::lognormal}."
      ),
      "unsupported",
      call = call
    )
  }
  response <- as.character(response)
  adforms <- bt$adforms %||% list()
  active_adforms <- names(Filter(Negate(is.null), adforms))
  if (length(active_adforms)) {
    abort_suppose(
      "Response-side addition term(s) {.val {active_adforms}} are not supported.",
      "unsupported",
      call = call
    )
  }
  # Special terms can sit in the formula of any parameter.
  all_parts <- c(bt$dpars %||% list(), bt$nlpars %||% list())
  smooth_labels <- character()
  for (nm in names(all_parts)) {
    part <- all_parts[[nm]]
    if (!is.list(part)) {
      next
    }
    if (!is.null(part$sp)) {
      abort_suppose(
        "Special predictor terms ({deparse(part$sp)}) such as {.fn me}, {.fn mi}, or {.fn mo} are not supported.",
        "unsupported",
        call = call
      )
    }
    if (!is.null(part$gp)) {
      abort_suppose(
        "Gaussian process terms ({.fn gp}) are not supported.",
        "unsupported",
        call = call
      )
    }
    if (!is.null(part$sm)) {
      sm_calls <- brms_collect_calls(part$sm[[length(part$sm)]])
      bad_sm <- setdiff(
        sm_calls[sm_calls %in% c("s", "t2", "te", "ti")],
        "s"
      )
      if (length(bad_sm)) {
        abort_suppose(
          "Only {.fn s} smooth terms are supported (found {.fn {bad_sm}}).",
          "unsupported",
          call = call
        )
      }
      smooth_labels <- c(
        smooth_labels,
        paste(deparse(part$sm, width.cutoff = 500L), collapse = " ")
      )
    }
    if (is.data.frame(part$re) && nrow(part$re) > 0L) {
      abort_suppose(
        "Group-level terms ({.val {unique(as.character(part$re$group))}}) are not supported: a prediction would need to say which groups it describes.",
        "unsupported",
        call = call
      )
    }
  }
  has_autocor <- any(vapply(
    all_parts,
    function(p) !is.null(p$ac),
    logical(1)
  )) ||
    !is.null(form$autocor) ||
    length(form$acformula) > 0L ||
    (!is.null(model$autocor) && !inherits(model$autocor, "cor_empty"))
  if (has_autocor) {
    abort_suppose(
      "Autocorrelation terms are not supported: simulated outcomes would need to follow the fitted correlation.",
      "unsupported",
      call = call
    )
  }

  # Formulas for parameters other than the mean.
  dpar_names <- names(bt$dpars %||% list())
  aux_dpars <- setdiff(dpar_names, "mu")
  dpar_formulas <- vapply(
    aux_dpars,
    function(nm) {
      f_sub <- form$pforms[[nm]] %||% bt$dpars[[nm]]$formula
      if (is.null(f_sub)) {
        nm
      } else {
        paste(deparse(f_sub, width.cutoff = 500L), collapse = " ")
      }
    },
    character(1)
  )

  is_nl <- length(bt$nlpars %||% list()) > 0L ||
    isTRUE(attr(form$formula, "nl"))
  nl_formulas <- if (is_nl) {
    vapply(
      names(bt$nlpars %||% list()),
      function(nm) {
        f_sub <- form$pforms[[nm]] %||% bt$nlpars[[nm]]$formula
        if (is.null(f_sub)) {
          nm
        } else {
          paste(deparse(f_sub, width.cutoff = 500L), collapse = " ")
        }
      },
      character(1)
    )
  } else {
    character()
  }

  all_vars <- all.vars(bt$allvars %||% form$formula)

  list(
    brmsterms = bt,
    family = fam,
    family_key = fam_key,
    family_spec = supported[[fam_key]],
    response = response,
    all_vars = all_vars,
    adforms = adforms,
    active_adforms = active_adforms,
    aux_dpars = aux_dpars,
    dpar_formulas = dpar_formulas,
    is_nl = is_nl,
    nl_formulas = nl_formulas,
    smooths = unique(smooth_labels),
    formula_text = paste(
      deparse(form$formula, width.cutoff = 500L),
      collapse = " "
    )
  )
}

# Expected and future outcomes for the same posterior draws, from one prepared set
# of predictions.
brms_predict_scenarios <- function(
  model,
  scenarios,
  draw_ids
) {
  prepared <- brms::prepare_predictions(
    model,
    newdata = scenarios,
    draw_ids = draw_ids,
    check_response = FALSE
  )
  list(
    # posterior_epred() has no defaults for these once predictions are prepared.
    expected = brms::posterior_epred(
      prepared,
      dpar = NULL,
      nlpar = NULL,
      sort = FALSE,
      summary = FALSE
    ),
    future = brms::posterior_predict(prepared, summary = FALSE)
  )
}

brms_extract_diagnostics <- function(model) {
  s <- tryCatch(summary(model), error = function(e) NULL)
  pull_col <- function(obj, col) {
    vals <- numeric()
    if (is.null(obj)) {
      return(vals)
    }
    tables <- list(obj$fixed, obj$spec_pars, obj$splines)
    for (tbl in tables) {
      if ((is.matrix(tbl) || is.data.frame(tbl)) && col %in% colnames(tbl)) {
        vals <- c(vals, as.numeric(tbl[, col]))
      }
    }
    vals[is.finite(vals)]
  }
  rhats <- pull_col(s, "Rhat")
  ess <- pull_col(s, "Bulk_ESS")
  # Unknown stays unknown: a missing count must not read as zero divergences.
  divergences <- tryCatch(
    {
      nuts <- brms::nuts_params(model)
      as.integer(sum(nuts$Value[nuts$Parameter == "divergent__"]))
    },
    error = function(e) NULL
  )
  list(
    max_rhat = if (length(rhats)) max(rhats) else NULL,
    min_bulk_ess = if (length(ess)) min(ess) else NULL,
    divergences = divergences
  )
}
