# Fixtures for inspect_model(). Nothing here compiles or runs Stan.

make_mock_brmsfit <- function(
  formula,
  data,
  family = stats::gaussian(),
  algorithm = "sampling",
  sample_prior = "no",
  stanvars = NULL,
  data2 = NULL
) {
  bf_obj <- if (
    inherits(formula, "brmsformula") || inherits(formula, "mvbrmsformula")
  ) {
    formula
  } else {
    brms::bf(formula, family = family)
  }
  fit <- tryCatch(
    suppressMessages(suppressWarnings(brms::brm(
      formula = bf_obj,
      data = data,
      family = if (inherits(bf_obj, "mvbrmsformula")) {
        stats::gaussian()
      } else {
        bf_obj$family %||% family
      },
      empty = TRUE
    ))),
    error = function(e) {
      structure(
        list(
          formula = bf_obj,
          family = bf_obj$family %||% family,
          data = data,
          algorithm = "sampling",
          prior = structure(list(), sample_prior = "no"),
          stanvars = NULL,
          data2 = NULL
        ),
        class = "brmsfit"
      )
    }
  )
  fit$algorithm <- algorithm
  attr(fit$prior, "sample_prior") <- sample_prior
  if (!is.null(stanvars)) {
    fit$stanvars <- stanvars
  }
  if (!is.null(data2)) {
    fit$data2 <- data2
  }
  fit
}

# Replaces the draws only, so a test can say what a model predicts. Tests of the
# draws themselves use brms_fit_with_draws().
with_mock_brms_preds <- function(
  epred_fn,
  predict_fn,
  ndraws_val = 200L,
  code
) {
  captured <- new.env(parent = emptyenv())
  captured$calls <- list()
  testthat::local_mocked_bindings(
    ndraws = function(x, ...) ndraws_val,
    prior_summary = function(object, ...) {
      structure("mock prior", class = "character")
    },
    .package = "brms"
  )
  testthat::local_mocked_bindings(
    brms_posterior_draws = function(model) {
      matrix(1:4, 2, dimnames = list(NULL, c("b_Intercept", "sigma")))
    },
    brms_extract_diagnostics = function(model) {
      list(max_rhat = 1.002, min_bulk_ess = 850, divergences = 0L)
    },
    brms_predict_scenarios = function(
      model,
      scenarios,
      draw_ids,
      args = list(),
      lagged_path = FALSE
    ) {
      captured$calls[[length(captured$calls) + 1L]] <- args
      list(
        expected = epred_fn(model, scenarios, draw_ids),
        future = predict_fn(model, scenarios, draw_ids)
      )
    }
  )
  force(code)
  captured
}

inspect_defaults <- function(
  model,
  scenarios,
  varying,
  units,
  ...,
  draws = 60L
) {
  inspect_model(
    model,
    scenarios = scenarios,
    varying = varying,
    units = units,
    outcome_units = "units",
    title = "Mock world",
    scope = "Synthetic test scope.",
    source = "Synthetic test fixture.",
    assumptions = "Analyst test assumption.",
    draws = draws,
    seed = 11L,
    ...
  )
}

# What each panel of the workbench shows for one world at its reference setting.
world_panels <- function(w) {
  shown <- NULL
  shiny::testServer(
    model_world_server,
    args = list(
      current = shiny::reactiveVal(NULL),
      guard = function() NULL,
      model = w
    ),
    {
      do.call(
        session$setInputs,
        Filter(
          Negate(is.null),
          list(
            model = w$id,
            mounted = 1,
            scenario = w$scenarios[[world_reference_index(w)]][[w$varying]],
            threshold = w$threshold,
            threshold_category = w$threshold_category,
            target_category = w$target_category,
            realization = 1,
            comparison = "none"
          )
        )
      )
      panels <- c("intro", "consequences", "implications", "plot_description")
      shown <<- vapply(
        stats::setNames(panels, panels),
        function(panel) as.character(output[[panel]]$html),
        character(1)
      )
    }
  )
  shown
}

# A real brmsfit without Stan: brms builds the model object, and the draws are
# supplied. brms then runs its own prediction code on parameters we know, so tests
# can check exact answers instead of replacing brms with canned matrices.
brms_fit_with_draws <- function(formula, data, draws, ...) {
  fit <- suppressMessages(suppressWarnings(
    brms::brm(formula, data = data, empty = TRUE, ...)
  ))
  draws <- cbind(as.data.frame(draws, optional = TRUE), lprior = 0, lp__ = 0)
  n <- nrow(draws)
  base <- sub("\\[.*$", "", names(draws))
  sizes <- lapply(split(names(draws), factor(base, unique(base))), function(v) {
    index <- regmatches(v, regexpr("(?<=\\[).*(?=\\]$)", v, perl = TRUE))
    if (length(index)) length(index) else numeric()
  })
  pars <- names(sizes)
  sim <- list(
    samples = list(as.list(draws)),
    chains = 1L,
    iter = n,
    thin = 1L,
    warmup = 0L,
    n_save = n,
    warmup2 = 0L,
    permutation = list(seq_len(n)),
    pars_oi = pars,
    dims_oi = sizes,
    fnames_oi = names(draws),
    n_flatnames = ncol(draws)
  )
  fit$fit <- methods::new(
    methods::getClass("stanfit", where = asNamespace("rstan")),
    model_name = "supplied draws",
    model_pars = pars,
    par_dims = sizes,
    mode = 0L,
    sim = sim,
    inits = list(),
    stan_args = list(list(iter = n, warmup = 0L, thin = 1L, chain_id = 1L)),
    stanmodel = methods::new(methods::getClass(
      "stanmodel",
      where = asNamespace("rstan")
    )),
    date = "",
    .MISC = new.env(parent = emptyenv())
  )
  fit
}
