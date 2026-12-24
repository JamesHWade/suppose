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
    negbinomial = list(links = "log", outcome_type = "count"),
    bernoulli = list(
      links = c("logit", "probit", "cloglog"),
      outcome_type = "binary"
    ),
    binomial = list(
      links = c("logit", "probit", "cloglog"),
      outcome_type = "binomial"
    ),
    cumulative = list(
      links = c("logit", "probit", "cloglog", "cauchit"),
      outcome_type = "ordinal"
    ),
    categorical = list(links = "logit", outcome_type = "categorical")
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

brms_parse_autocor <- function(ac_forms, call = rlang::caller_env()) {
  ac_forms <- Filter(Negate(is.null), ac_forms)
  if (!length(ac_forms)) {
    return(list(
      present = FALSE,
      kinds = character(),
      time_vars = character(),
      group_vars = character(),
      labels = character(),
      lagged = FALSE
    ))
  }
  temporal_allow <- c("ar", "ma", "arma", "cosy")
  spatial_reject <- c("car", "sar", "fcor", "unstr")
  kinds <- character()
  time_vars <- character()
  group_vars <- character()
  labels <- character()
  lagged <- FALSE
  for (f in ac_forms) {
    rhs <- if (inherits(f, "formula")) f[[length(f)]] else f
    labels <- c(
      labels,
      paste(deparse(rhs, width.cutoff = 500L), collapse = " ")
    )
    # Split top-level '+' terms in autocorrelation formula.
    terms_list <- list()
    split_plus <- function(e) {
      if (is.call(e) && identical(as.character(e[[1]]), "+")) {
        split_plus(e[[2]])
        split_plus(e[[3]])
      } else {
        terms_list[[length(terms_list) + 1L]] <<- e
      }
    }
    split_plus(rhs)
    for (term in terms_list) {
      if (!is.call(term) || !is.symbol(term[[1]])) {
        next
      }
      fn <- as.character(term[[1]])
      if (fn %in% spatial_reject) {
        abort_suppose(
          "Spatial or matrix autocorrelation ({.fn {fn}}) requires external {.arg data2} structures and is not supported by {.fn inspect_model}.",
          "unsupported",
          call = call
        )
      }
      if (!fn %in% temporal_allow) {
        abort_suppose(
          "Unsupported autocorrelation structure {.fn {fn}}; supported temporal structures are {.val {temporal_allow}}.",
          "unsupported",
          call = call
        )
      }
      kinds <- c(kinds, fn)
      # brms accepts these arguments by position too, as in ar(day, site).
      args <- as.list(match.call(getExportedValue("brms", fn), term))[-1]
      time_vars <- c(time_vars, all.vars(args$time))
      group_vars <- c(group_vars, all.vars(args$gr))
      lagged <- lagged ||
        (fn != "cosy" && !isTRUE(eval(args$cov %||% FALSE, baseenv())))
    }
  }
  list(
    present = length(kinds) > 0L,
    kinds = unique(kinds),
    time_vars = unique(time_vars),
    group_vars = unique(group_vars),
    labels = unique(labels),
    # Lags carried from row to row, rather than one covariance for all rows.
    lagged = lagged
  )
}

# The value a response addition such as cens() or trials() has in each row. The
# argument may be an expression, as in cens(1 - event).
brms_eval_addition <- function(arg, data, call = rlang::caller_env()) {
  value <- tryCatch(
    eval(arg, data, baseenv()),
    error = function(e) {
      abort_suppose(
        "Could not evaluate {.code {rlang::as_label(arg)}} from the model formula.",
        "unsupported",
        parent = e,
        call = call
      )
    }
  )
  rep_len(value, nrow(data))
}

brms_parse_trials <- function(
  adforms,
  data,
  scenarios,
  call = rlang::caller_env()
) {
  tr_form <- adforms$trials
  if (is.null(tr_form)) {
    return(list(
      present = FALSE,
      vars = character(),
      values = NULL,
      fitted = NULL,
      label = NULL
    ))
  }
  arg <- tr_form[[length(tr_form)]][[2]]
  vars <- all.vars(arg)
  label <- sprintf("trials(%s)", rlang::as_label(arg))
  missing <- setdiff(vars, names(scenarios))
  if (length(missing)) {
    abort_suppose(
      "The model uses {.code {label}}; supply {.val {missing}} in {.arg scenarios}.",
      "scenarios",
      call = call
    )
  }
  count <- function(rows, where) {
    values <- brms_eval_addition(arg, rows, call = call)
    if (
      !is.numeric(values) ||
        !all(is.finite(values)) ||
        any(values < 1 | values != floor(values))
    ) {
      abort_suppose(
        "{.code {label}} must give positive whole numbers in {where}.",
        "scenarios",
        call = call
      )
    }
    as.integer(values)
  }
  list(
    present = TRUE,
    vars = vars,
    values = count(scenarios, "`scenarios`"),
    fitted = count(data, "the fitting data"),
    label = label
  )
}

brms_normalize_censor_status <- function(x) {
  if (is.logical(x)) {
    return(ifelse(x, "right", "exact"))
  }
  if (is.numeric(x)) {
    out <- rep(NA_character_, length(x))
    out[x == 0] <- "exact"
    out[x == 1] <- "right"
    out[x == -1] <- "left"
    out[x == 2] <- "interval"
    return(out)
  }
  ch <- tolower(trimws(as.character(x)))
  out <- rep(NA_character_, length(ch))
  out[ch %in% c("none", "0", "exact", "false")] <- "exact"
  out[ch %in% c("right", "1", "true")] <- "right"
  out[ch %in% c("left", "-1")] <- "left"
  out[ch %in% c("interval", "2")] <- "interval"
  out
}

# The arguments of a response addition, matched by name and position as brms does.
brms_addition_args <- function(form, fn) {
  as.list(match.call(getExportedValue("brms", fn), form[[length(form)]]))[-1]
}

brms_parse_cens <- function(adforms, data, call = rlang::caller_env()) {
  cens_form <- adforms$cens
  if (is.null(cens_form)) {
    return(list(
      present = FALSE,
      vars = character(),
      status = NULL,
      y2 = NULL
    ))
  }
  args <- brms_addition_args(cens_form, "resp_cens")
  indicator <- brms_eval_addition(args$x, data, call = call)
  status <- brms_normalize_censor_status(indicator)
  if (anyNA(status)) {
    abort_suppose(
      "Unrecognized values in {.code cens({rlang::as_label(args$x)})}; expected brms censoring codes (none/0, right/1, left/-1, interval/2).",
      "data",
      call = call
    )
  }
  y2 <- if (!is.null(args$y2)) {
    as.numeric(brms_eval_addition(args$y2, data, call = call))
  }
  if (any(status == "interval") && is.null(y2)) {
    abort_suppose(
      "Interval-censored observations require an upper bound variable in {.fn cens}.",
      "data",
      call = call
    )
  }
  list(
    present = TRUE,
    vars = all.vars(cens_form),
    status = status,
    y2 = y2
  )
}

brms_parse_trunc <- function(adforms, call = rlang::caller_env()) {
  trunc_form <- adforms$trunc
  if (is.null(trunc_form)) {
    return(list(present = FALSE, vars = character(), lb = NULL, ub = NULL))
  }
  args <- brms_addition_args(trunc_form, "resp_trunc")
  eval_bound <- function(e, name) {
    if (is.null(e)) {
      return(NULL)
    }
    if (length(all.vars(e)) > 0L) {
      abort_suppose(
        "Variable-dependent truncation bounds ({.arg {name}}) are not supported; supply constant numeric bounds in {.fn trunc}.",
        "unsupported",
        call = call
      )
    }
    val <- tryCatch(eval(e, envir = baseenv()), error = function(err) NA_real_)
    if (!is.numeric(val) || length(val) != 1L || is.na(val)) {
      abort_suppose(
        "Truncation bound {.arg {name}} must evaluate to a numeric scalar.",
        "unsupported",
        call = call
      )
    }
    if (is.infinite(val)) NULL else unname(as.numeric(val))
  }
  lb <- eval_bound(args$lb, "lb")
  ub <- eval_bound(args$ub, "ub")
  if (!is.null(lb) && !is.null(ub) && lb >= ub) {
    abort_suppose(
      "Truncation lower bound ({lb}) must be less than upper bound ({ub}).",
      "unsupported",
      call = call
    )
  }
  list(
    present = TRUE,
    vars = all.vars(trunc_form),
    lb = lb,
    ub = ub
  )
}

# Variables used outside group-level and autocorrelation terms. A prediction that
# leaves those terms out still needs these.
brms_fixed_vars <- function(parts) {
  unique(unlist(
    lapply(parts, function(part) {
      lapply(part[c("fe", "sm", "offset", "covars")], all.vars)
    }),
    use.names = FALSE
  ))
}

brms_group_term_vars <- function(rows) {
  unique(unlist(
    lapply(seq_len(NROW(rows)), function(i) {
      c(all.vars(rows$gcall[[i]]$allvars), all.vars(rows$form[[i]]))
    }),
    use.names = FALSE
  ))
}

# What is left of `|`: `y` in `y | cens(status) ~ x`.
brms_response <- function(formula) {
  response <- formula[[2]]
  while (is.call(response) && identical(response[[1]], quote(`|`))) {
    response <- response[[2]]
  }
  response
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
  response <- brms_response(form$formula)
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
  allowed_adforms <- c("trials", "cens", "trunc")
  bad_adforms <- setdiff(active_adforms, allowed_adforms)
  if (length(bad_adforms)) {
    abort_suppose(
      c(
        "Unsupported response-side addition term(s): {.val {bad_adforms}}.",
        "i" = "Supported additions are {.val {allowed_adforms}}."
      ),
      "unsupported",
      call = call
    )
  }
  if ("trials" %in% active_adforms && !identical(fam_key, "binomial")) {
    abort_suppose(
      "{.fn trials} response additions are supported only for {.val binomial} models.",
      "unsupported",
      call = call
    )
  }
  if (identical(fam_key, "binomial") && !"trials" %in% active_adforms) {
    abort_suppose(
      "{.val binomial} models require an explicit {.code trials()} response addition.",
      "unsupported",
      call = call
    )
  }

  # Special terms can sit in the formula of any parameter.
  all_parts <- c(bt$dpars %||% list(), bt$nlpars %||% list())
  smooth_labels <- character()
  group_rows <- list()
  ac_forms <- list()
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
    if (!is.null(part$cs)) {
      abort_suppose(
        "Category-specific effects ({.fn cs}) are not supported.",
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
      group_rows[[length(group_rows) + 1L]] <- part$re
    }
    if (!is.null(part$ac)) {
      ac_forms[[length(ac_forms) + 1L]] <- part$ac
    }
  }
  if (!is.null(form$autocor)) {
    ac_forms[[length(ac_forms) + 1L]] <- form$autocor
  }
  if (length(form$acformula)) {
    ac_forms[[length(ac_forms) + 1L]] <- form$acformula
  }
  if (
    !is.null(model$autocor) && !identical(class(model$autocor)[1], "cor_empty")
  ) {
    ac_forms[[length(ac_forms) + 1L]] <- model$autocor
  }
  autocor <- brms_parse_autocor(ac_forms, call = call)

  re_df <- if (length(group_rows)) do.call(rbind, group_rows) else NULL
  if (any(re_df$gtype == "mm")) {
    abort_suppose(
      "Multi-membership terms ({.fn mm}) are not supported: a prediction level would need a set of groups and weights for every scenario.",
      "unsupported",
      call = call
    )
  }
  groups <- if (!is.null(re_df)) {
    unique(as.character(re_df$group))
  } else {
    character()
  }
  # Formulas for parameters other than the mean.
  dpar_names <- names(bt$dpars %||% list())
  is_cat <- identical(fam_key, "categorical")
  aux_dpars <- if (is_cat) {
    character()
  } else {
    setdiff(dpar_names, "mu")
  }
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
  if (is_cat && !length(bt$dpars)) {
    all_vars <- union(all_vars, all.vars(form$formula))
  }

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
    fixed_vars = brms_fixed_vars(all_parts),
    re_df = re_df,
    groups = groups,
    autocor = autocor,
    formula_text = paste(
      deparse(form$formula, width.cutoff = 500L),
      collapse = " "
    )
  )
}

brms_resolve_group_scope <- function(
  info,
  group_scope,
  sample_new_levels,
  model_data,
  scenarios,
  call = rlang::caller_env()
) {
  groups <- info$groups
  if (!length(groups)) {
    if (!is.null(group_scope)) {
      abort_suppose(
        "{.arg group_scope} applies only to hierarchical models with group-level terms ({.code |}).",
        "group_scope",
        call = call
      )
    }
    return(list(
      has_groups = FALSE,
      scopes = NULL,
      sample_new_levels = NULL,
      re_formula = NULL,
      allow_new_levels = FALSE,
      used_vars = character(),
      unused_vars = character()
    ))
  }
  valid_scopes <- c("new_group", "observed_group", "population_mean")
  if (is.null(group_scope)) {
    abort_suppose(
      c(
        "Hierarchical models with group-level terms ({.val {groups}}) require an explicit {.arg group_scope} with no silent default.",
        "i" = "Supply one of {.val {valid_scopes}} as a scalar or a named character vector keyed by grouping factor."
      ),
      "group_scope",
      call = call
    )
  }
  if (
    !is.character(group_scope) || anyNA(group_scope) || !length(group_scope)
  ) {
    abort_suppose(
      "{.arg group_scope} must be a character scalar or named vector using {.val {valid_scopes}}.",
      "group_scope",
      call = call
    )
  }
  if (length(group_scope) == 1L && is.null(names(group_scope))) {
    scopes <- stats::setNames(rep(group_scope, length(groups)), groups)
  } else {
    if (
      is.null(names(group_scope)) ||
        anyDuplicated(names(group_scope)) ||
        !setequal(names(group_scope), groups)
    ) {
      abort_suppose(
        "Named {.arg group_scope} must specify every grouping factor exactly once: {.val {groups}}.",
        "group_scope",
        call = call
      )
    }
    scopes <- group_scope[groups]
  }
  if (!all(scopes %in% valid_scopes)) {
    abort_suppose(
      "Each {.arg group_scope} entry must be one of {.val {valid_scopes}}.",
      "group_scope",
      call = call
    )
  }
  sample_new_levels <- rlang::arg_match(
    sample_new_levels,
    c("gaussian", "uncertainty"),
    error_call = call
  )
  # Validate supplied group levels in scenarios against model_data.
  active_groups <- names(scopes)[scopes != "population_mean"]
  for (g in active_groups) {
    g_vars <- strsplit(g, ":", fixed = TRUE)[[1]]
    missing_g <- setdiff(g_vars, names(scenarios))
    if (length(missing_g)) {
      abort_suppose(
        "Group scope {.val {scopes[[g]]}} for {.val {g}} requires column(s) {.val {missing_g}} in {.arg scenarios}.",
        "group_scope",
        call = call
      )
    }
    if (length(g_vars) == 1L) {
      obs_vals <- unique(as.character(model_data[[g_vars]]))
      scen_vals <- unique(as.character(scenarios[[g_vars]]))
    } else {
      obs_vals <- unique(apply(
        model_data[g_vars],
        1,
        paste,
        collapse = ":"
      ))
      scen_vals <- unique(apply(
        scenarios[g_vars],
        1,
        paste,
        collapse = ":"
      ))
    }
    if (identical(scopes[[g]], "observed_group")) {
      unseen <- setdiff(scen_vals, obs_vals)
      if (length(unseen)) {
        abort_suppose(
          "Group scope {.val observed_group} for {.val {g}} cannot use unseen level(s) {.val {unseen}}; choose observed levels or use {.code group_scope = \"new_group\"}.",
          "group_scope",
          call = call
        )
      }
    } else if (identical(scopes[[g]], "new_group")) {
      already_seen <- intersect(scen_vals, obs_vals)
      if (length(already_seen)) {
        abort_suppose(
          "Group scope {.val new_group} for {.val {g}} expects an unseen group label, not observed level(s) {.val {already_seen}}; use {.code group_scope = \"observed_group\"} or supply a new label.",
          "group_scope",
          call = call
        )
      }
    }
  }
  is_active <- info$re_df$group %in% active_groups
  # Construct re_formula for brms::posterior_epred / posterior_predict.
  if (!length(active_groups)) {
    re_formula <- NA
  } else if (length(active_groups) == length(groups)) {
    re_formula <- NULL
  } else {
    keep_rows <- info$re_df[is_active, , drop = FALSE]
    parts <- vapply(
      seq_len(nrow(keep_rows)),
      function(i) {
        rhs <- paste(
          deparse(keep_rows$form[[i]][[2]], width.cutoff = 500L),
          collapse = " "
        )
        sep <- if (isFALSE(keep_rows$cor[i])) {
          "||"
        } else if (
          !is.null(keep_rows$id) &&
            !is.na(keep_rows$id[i]) &&
            nzchar(keep_rows$id[i])
        ) {
          paste0("| ", keep_rows$id[i], " |")
        } else {
          "|"
        }
        term <- keep_rows$gcall[[i]]
        # gr(site, by = arm) has to be repeated in full to match the fitted term.
        group <- if (nzchar(term$by)) term$label else keep_rows$group[i]
        sprintf("(%s %s %s)", rhs, sep, group)
      },
      character(1)
    )
    re_formula <- stats::as.formula(paste(
      "~",
      paste(unique(parts), collapse = " + ")
    ))
  }
  uses_new <- any(scopes == "new_group")
  list(
    has_groups = TRUE,
    scopes = as.list(scopes),
    sample_new_levels = if (uses_new) sample_new_levels else NULL,
    re_formula = re_formula,
    allow_new_levels = uses_new,
    used_vars = brms_group_term_vars(info$re_df[is_active, , drop = FALSE]),
    unused_vars = brms_group_term_vars(info$re_df[!is_active, , drop = FALSE])
  )
}

brms_resolve_autocor_scope <- function(
  info,
  autocor_scope,
  scenarios,
  call = rlang::caller_env()
) {
  if (!isTRUE(info$autocor$present)) {
    if (!is.null(autocor_scope)) {
      abort_suppose(
        "{.arg autocor_scope} applies only to models with temporal autocorrelation ({.fn ar}, {.fn ma}, {.fn arma}, {.fn cosy}).",
        "autocor_scope",
        call = call
      )
    }
    return(list(
      present = FALSE,
      scope = NULL,
      incl_autocor = NULL,
      used_vars = character(),
      unused_vars = character()
    ))
  }
  valid <- c("sequential_path", "marginal_no_autocor")
  if (
    is.null(autocor_scope) ||
      !is.character(autocor_scope) ||
      length(autocor_scope) != 1L ||
      !autocor_scope %in% valid
  ) {
    abort_suppose(
      c(
        "Models with temporal autocorrelation ({.val {info$autocor$kinds}}) require an explicit {.arg autocor_scope} with no silent default.",
        "i" = "Choose {.val sequential_path} (each simulated experiment is one correlated path) or {.val marginal_no_autocor} (the autocorrelation is left out)."
      ),
      "autocor_scope",
      call = call
    )
  }
  sequential <- identical(autocor_scope, "sequential_path")
  term_vars <- c(info$autocor$time_vars, info$autocor$group_vars)
  if (sequential) {
    if (!is.null(info$adforms$trunc)) {
      abort_suppose(
        "{.pkg brms} cannot keep a correlated path inside {.fn trunc} bounds; use {.code autocor_scope = \"marginal_no_autocor\"}.",
        "unsupported",
        call = call
      )
    }
    if (
      info$autocor$lagged &&
        !(info$family_key %in%
          c("gaussian", "student") &&
          info$family$link == "identity")
    ) {
      abort_suppose(
        "A {.val sequential_path} for {.val {info$family$family}} ({.val {info$family$link}}) needs one covariance for the whole path; refit with {.code cov = TRUE} in the autocorrelation term.",
        "unsupported",
        call = call
      )
    }
    for (gv in info$autocor$group_vars) {
      if (length(unique(as.character(scenarios[[gv]]))) != 1L) {
        abort_suppose(
          "{.code autocor_scope = \"sequential_path\"} follows one series, so {.arg scenarios} needs a single value of {.val {gv}}.",
          "autocor_scope",
          call = call
        )
      }
    }
    for (tv in info$autocor$time_vars) {
      if (!tv %in% names(scenarios)) {
        abort_suppose(
          "{.code autocor_scope = \"sequential_path\"} requires time variable {.val {tv}} in {.arg scenarios}.",
          "autocor_scope",
          call = call
        )
      }
      t_vals <- scenarios[[tv]]
      if (
        !is.numeric(t_vals) ||
          !all(is.finite(t_vals)) ||
          is.unsorted(t_vals, strictly = TRUE)
      ) {
        abort_suppose(
          "{.code autocor_scope = \"sequential_path\"} requires strictly increasing finite time values in {.val {tv}}.",
          "autocor_scope",
          call = call
        )
      }
    }
  }
  list(
    present = TRUE,
    scope = autocor_scope,
    incl_autocor = sequential,
    used_vars = if (sequential) term_vars else character(),
    unused_vars = if (sequential) character() else term_vars
  )
}

# Expected and future outcomes for the same posterior draws, from one prepared set
# of predictions.
# Asking brms for each separately would invent a new group twice, so the two would
# describe different groups.
brms_predict_scenarios <- function(
  model,
  scenarios,
  draw_ids,
  args = list(),
  lagged_path = FALSE
) {
  if (lagged_path) {
    args$incl_autocor <- FALSE
  }
  prepared <- do.call(
    brms::prepare_predictions,
    c(
      list(
        model,
        newdata = scenarios,
        draw_ids = draw_ids,
        check_response = FALSE
      ),
      args
    )
  )
  # posterior_epred() has no defaults for these once predictions are prepared.
  expect <- function(dpar = NULL) {
    brms::posterior_epred(
      prepared,
      dpar = dpar,
      nlpar = NULL,
      sort = FALSE,
      summary = FALSE
    )
  }
  expected <- expect()
  future <- if (lagged_path) {
    lags <- function(name) {
      draws <- brms::as_draws_matrix(model)
      unclass(draws[
        draw_ids,
        grepl(paste0("^", name, "\\["), colnames(draws)),
        drop = FALSE
      ])
    }
    simulate_lagged_path(
      expected,
      sigma = expect("sigma"),
      nu = if ("nu" %in% names(prepared$dpars)) expect("nu"),
      ar = lags("ar"),
      ma = lags("ma")
    )
  } else {
    brms::posterior_predict(prepared, summary = FALSE)
  }
  list(expected = expected, future = future)
}

# One path per draw, in which each outcome carries earlier residuals forward. brms
# returns independent rows here: it simulates the earlier outcomes internally,
# then draws the returned ones afresh. This is its recursion, with one set of
# outcomes: residuals are measured before the autoregressive part is added.
simulate_lagged_path <- function(mean, sigma, nu, ar, ma) {
  residual <- outcome <- matrix(0, nrow(mean), ncol(mean))
  for (n in seq_len(ncol(mean))) {
    carried <- function(coefficients) {
      lag <- seq_len(min(ncol(coefficients), n - 1L))
      rowSums(
        coefficients[, lag, drop = FALSE] * residual[, n - lag, drop = FALSE]
      )
    }
    noise <- if (is.null(nu)) {
      stats::rnorm(nrow(mean))
    } else {
      stats::rt(nrow(mean), nu[, n])
    }
    center <- mean[, n] + carried(ma)
    outcome[, n] <- center + carried(ar) + sigma[, n] * noise
    residual[, n] <- outcome[, n] - center
  }
  outcome
}

# brms codes a two-level outcome as 0 and 1 by level order, whatever its type.
brms_binary_outcome <- function(y) {
  if (is.numeric(y) && all(y %in% 0:1)) {
    return(list(values = as.numeric(y), event = NULL))
  }
  y <- as.factor(y)
  list(
    values = as.numeric(y) - 1,
    event = levels(y)[nlevels(y)]
  )
}

brms_posterior_draws <- function(model) as.matrix(model)

# Identifies a fit by what it says, not by the R object that holds it. Saving and
# reloading a fit, or adding a criterion to it, changes the object (its compiled
# program and its functions) but not the model.
brms_model_hash <- function(model) {
  draws <- brms_posterior_draws(model)
  parameters <- sort(colnames(draws), method = "radix")
  fam <- stats::family(model)
  formula <- unclass(stats::formula(model))
  digest::digest(list(
    parameters = parameters,
    draws = as.vector(draws[, parameters, drop = FALSE]),
    program = as.character(model$model),
    # Stan gets offsets, series and knots as data, so the program does not show
    # them. The family holds functions, which change when a fit is reloaded.
    formula = plain_formula(formula[setdiff(names(formula), "family")]),
    autocor = plain_formula(model$autocor),
    knots = attr(model$data, "knots"),
    family = c(fam$family, fam$link),
    data = lapply(as.list(model$data), function(v) {
      if (!is.factor(v)) {
        return(as.vector(v))
      }
      # The order of the levels says which outcome is the event, or comes first.
      # The contrasts say what a predictor's coefficients mean, and an ordered
      # factor has others by default.
      list(levels(v), as.integer(v), is.ordered(v), attr(v, "contrasts"))
    })
  ))
}

# A formula as text, with what brms keeps in its attributes, such as `autocor`.
# Environments differ between sessions, so they are left out.
plain_formula <- function(x) {
  in_order <- function(parts) {
    lapply(parts[sort(names(parts), method = "radix")], plain_formula)
  }
  if (is.list(x)) {
    return(if (is.null(names(x))) lapply(x, plain_formula) else in_order(x))
  }
  if (!is.language(x)) {
    return(x)
  }
  extra <- attributes(x)
  extra[c("class", ".Environment", "allvars")] <- NULL
  c(
    list(paste(deparse(x, width.cutoff = 500L), collapse = " ")),
    if (length(extra)) in_order(extra)
  )
}

# The outcome and the predictors a snapshot uses, so snapshots of different models
# of the same data can be compared.
brms_data_hash <- function(model, response, predictors) {
  digest::digest(lapply(model$data[c(response, sort(predictors))], unname))
}

brms_extract_diagnostics <- function(model) {
  s <- tryCatch(summary(model), error = function(e) NULL)
  pull_col <- function(obj, col) {
    vals <- numeric()
    if (is.null(obj)) {
      return(vals)
    }
    tables <- list(obj$fixed, obj$spec_pars, obj$splines, obj$cor_pars)
    if (is.list(obj$random)) {
      tables <- c(tables, unname(obj$random))
    }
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
