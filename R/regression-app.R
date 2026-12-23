regression_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(
    id = ns("panel"),
    shiny::tags$summary("Fit and compare models"),
    shiny::tags$p(
      "Review a regression prior (1-5 numeric predictors plus optional derived features), fit observations with unknown measurement noise, and inspect what changes between competing models. Chat can prepare these controls."
    ),
    shiny::tags$details(
      shiny::tags$summary("Attach predictor measurements"),
      shiny::tags$p(
        "First retain outcomes under Measured observations for model updating. Upload 1 to 5 numeric predictor columns plus observation_id; IDs must match those outcomes exactly. Predictor measurements have their own source and units."
      ),
      shiny::uiOutput(ns("evidence_selection")),
      shiny::fileInput(
        ns("predictor_csv"),
        "Predictor measurements CSV",
        accept = ".csv"
      ),
      shiny::textInput(
        ns("predictor_units"),
        "Predictor units (name=unit, separated by commas)",
        placeholder = "temperature=degC, duration=minutes"
      ),
      shiny::textInput(ns("predictor_source"), "Predictor source identifier"),
      shiny::actionButton(
        ns("preview_predictors"),
        "Preview predictor attachment"
      ),
      shiny::uiOutput(ns("predictor_preview"))
    ),
    shiny::uiOutput(ns("selection")),
    shiny::uiOutput(ns("model_selection")),
    shiny::uiOutput(ns("drop_control")),
    shiny::uiOutput(ns("model_summary")),
    shiny::tags$details(
      shiny::tags$summary("Add or edit derived features"),
      shiny::tags$p(
        "Derived features are deterministic modeling choices computed from recorded predictors, never new observations. Interactions require both linear main effects; quadratics require the linear main effect; Arrhenius requires explicit temperature units (K, degC, or degF)."
      ),
      shiny::selectInput(
        ns("derived_target"),
        "Add derived feature to",
        c("Extended model" = "extended", "Baseline model" = "baseline")
      ),
      shiny::selectInput(
        ns("derived_kind"),
        "Derived feature family",
        c(
          "Centered interaction (z1:z2)" = "interaction",
          "Centered quadratic (z^2)" = "quadratic",
          "Log ratio log(x / ref)" = "log",
          "Arrhenius 1 / T_K" = "arrhenius",
          "Square root sqrt(x)" = "sqrt",
          "Reciprocal 1 / x" = "reciprocal"
        )
      ),
      shiny::uiOutput(ns("derived_predictors_ui")),
      shiny::numericInput(
        ns("derived_ref"),
        "Optional positive reference value for log(x / ref) (blank = predictor midrange)",
        NA_real_,
        min = 0.000001
      ),
      shiny::textInput(
        ns("derived_rationale"),
        "Scientific rationale (required)",
        placeholder = "e.g. Cure rate may depend on both temperature and duration"
      ),
      shiny::actionButton(ns("add_derived"), "Add derived feature"),
      shiny::actionButton(ns("clear_derived"), "Clear derived features")
    ),
    shiny::uiOutput(ns("incoming")),
    shiny::tags$details(
      shiny::tags$summary("Adjust regression priors"),
      shiny::numericInput(
        ns("location"),
        "Expected outcome at the reference values",
        0
      ),
      shiny::numericInput(
        ns("intercept_sd"),
        "Uncertainty SD for that reference mean",
        10,
        min = 0.000001
      ),
      shiny::numericInput(
        ns("effect_sd"),
        "Effect uncertainty SD per meaningful predictor change",
        5,
        min = 0.000001
      ),
      shiny::numericInput(
        ns("derived_sd"),
        "Derived-feature effect SD (blank = effect_sd / 2 suggestion)",
        NA_real_,
        min = 0.000001
      ),
      shiny::numericInput(
        ns("noise_sd"),
        "Prior root expected measurement variance",
        5,
        min = 0.000001
      ),
      shiny::numericInput(
        ns("noise_shape"),
        "Variance prior shape (default 3)",
        3,
        min = 2.000001
      ),
      shiny::numericInput(
        ns("ppc_draws"),
        "Predictive-check replicates (increase for a borderline check)",
        1000,
        min = 200,
        max = 5000,
        step = 200
      ),
      shiny::tags$p(
        "These are new regression assumptions. Initial suggestions may use the current elicited prior, but never realized outcome values. Reference values and meaningful changes use predictor midranges and half-ranges. The R API also accepts explicit transformations."
      )
    ),
    shiny::tags$details(
      shiny::tags$summary("Outcome transformation (optional, requires y > 0)"),
      shiny::p(
        "Priors apply on the modeled (transformed) scale. Leave-one-out scores include the exact Jacobian, and leave out modeled values that no positive outcome can reach, so competing models compare on the original outcome scale. Learned Box-Cox estimates lambda inside every LOO fold from training data only."
      ),
      shiny::selectInput(
        ns("baseline_outcome_transform"),
        "Baseline outcome transform",
        c(
          "None (original scale)" = "none",
          "Log: log(y)" = "log",
          "Square root Box-Cox (lambda = 0.5)" = "sqrt",
          "Fixed Box-Cox lambda" = "box_cox",
          "Learned Box-Cox (profile likelihood)" = "box_cox_learned"
        ),
        selected = "none"
      ),
      shiny::numericInput(
        ns("baseline_box_cox_lambda"),
        "Baseline fixed Box-Cox lambda (when Fixed Box-Cox selected)",
        0.5,
        min = -5,
        max = 5,
        step = 0.1
      ),
      shiny::selectInput(
        ns("extended_outcome_transform"),
        "Extended outcome transform",
        c(
          "None (original scale)" = "none",
          "Log: log(y)" = "log",
          "Square root Box-Cox (lambda = 0.5)" = "sqrt",
          "Fixed Box-Cox lambda" = "box_cox",
          "Learned Box-Cox (profile likelihood)" = "box_cox_learned"
        ),
        selected = "none"
      ),
      shiny::numericInput(
        ns("extended_box_cox_lambda"),
        "Extended fixed Box-Cox lambda (when Fixed Box-Cox selected)",
        0.5,
        min = -5,
        max = 5,
        step = 0.1
      )
    ),
    shiny::actionButton(ns("preview"), "Preview regression priors"),
    shiny::uiOutput(ns("prior_card")),
    shiny::uiOutput(ns("result_card")),
    shiny::tags$div(
      role = "status",
      `aria-live` = "polite",
      shiny::textOutput(ns("status"))
    ),
    shiny::uiOutput(ns("search_ledger")),
    shiny::uiOutput(ns("retained"))
  )
}

regression_prior_details <- function(spec) {
  models <- regression_spec_models(spec)
  shiny::tagList(
    shiny::tags$h4("New regression assumptions to review"),
    shiny::tags$p(sprintf(
      "At the reference values: expected outcome %.3g %s, marginal prior SD %.3g. Linear coefficients start at zero with marginal SD %.3g per meaningful change%s. Prior root expected measurement variance: %.3g %s; inverse-gamma shape %.3g.",
      spec$settings$location,
      spec$units,
      spec$settings$intercept_sd,
      spec$settings$effect_sd,
      # A regression saved before derived features has no such setting, and a
      # missing value would make sprintf() drop the whole paragraph.
      if (is.null(spec$settings$derived_sd)) {
        ""
      } else {
        sprintf(
          "; derived features use marginal SD %.3g%s",
          spec$settings$derived_sd,
          if (isTRUE(spec$settings$derived_sd_suggested)) {
            " (default suggestion: effect_sd / 2)"
          } else {
            ""
          }
        )
      },
      spec$settings$noise_sd,
      spec$units,
      spec$settings$noise_shape
    )),
    shiny::tags$ul(lapply(
      source_predictor_transforms(spec$transforms),
      function(t) {
        shiny::tags$li(sprintf(
          "%s: reference %.3g %s; meaningful change %.3g %s.",
          t$name,
          t$center,
          t$units,
          t$scale,
          t$units
        ))
      }
    )),
    if (length(spec$transforms$derived)) {
      shiny::tagList(
        shiny::tags$h5(
          "Derived features (modeling choices, not new measurements)"
        ),
        shiny::tags$ul(lapply(spec$transforms$derived, function(f) {
          shiny::tags$li(sprintf(
            "%s (%s, %s): %s [Domain: %s]",
            f$term,
            f$formula,
            f$units,
            f$rationale,
            f$domain
          ))
        }))
      )
    },
    if (length(spec$prior_changes)) {
      shiny::tagList(
        shiny::tags$h4("What these priors imply about change"),
        shiny::tags$ul(lapply(spec$prior_changes, function(d) {
          cond <- if (!is.null(d$conditioning)) {
            paste0(" [at ", d$conditioning, "]")
          } else {
            ""
          }
          shiny::tags$li(sprintf(
            "%s%s%s, %.3g to %.3g %s: central 90%% prior interval for the mean change is %.3g to %.3g %s.",
            if (identical(spec$comparison_type, "non_nested")) {
              paste0(d$model, ": ")
            } else {
              ""
            },
            d$predictor,
            cond,
            d$from,
            d$to,
            d$predictor_units,
            d$lower,
            d$upper,
            d$units
          ))
        })),
        shiny::tags$p(
          "Other predictors held fixed; excludes new-measurement noise. These zero-centered effect priors do not reproduce earlier two-mean judgments. Check that scientifically useful changes remain plausible before fitting."
        )
      )
    },
    shiny::tags$p(paste(
      "Baseline:",
      paste(models[[1]]$model_terms, collapse = " + "),
      if (outcome_transform_is_active(models[[1]]$outcome_transform)) {
        paste0(" [outcome: ", models[[1]]$outcome_transform$label, "]")
      } else {
        ""
      },
      if (length(models) == 2L) {
        paste0(
          "; extended (",
          spec$comparison_type,
          "): ",
          paste(models[[2]]$model_terms, collapse = " + "),
          if (outcome_transform_is_active(models[[2]]$outcome_transform)) {
            paste0(" [outcome: ", models[[2]]$outcome_transform$label, "]")
          } else {
            ""
          }
        )
      } else {
        ""
      }
    )),
    if (length(spec$prior_domain_warnings)) {
      shiny::tags$p(
        class = "alert alert-warning",
        paste(unlist(spec$prior_domain_warnings), collapse = " ")
      )
    },
    shiny::tags$details(
      shiny::tags$summary("Full assumptions and references"),
      shiny::tags$ul(lapply(spec$assumptions, shiny::tags$li)),
      inquiry_field("Predictor dataset", spec$design_id),
      inquiry_field("Outcome evidence", spec$evidence_id),
      inquiry_field("Claim revision", spec$revision)
    )
  )
}

regression_result_details <- function(result) {
  sh <- result$search_history
  shiny::tagList(
    shiny::tags$h4("Posterior results and model criticism"),
    if (!is.null(sh)) {
      shiny::tags$p(
        class = if (isTRUE(sh$repeated_search)) "alert alert-warning" else NULL,
        if (isTRUE(sh$repeated_search)) {
          sh$warning
        } else {
          sprintf(
            "Exploratory search ledger: review #%d on this dataset (%d fitted models, %d LOO comparisons).",
            sh$reviews,
            sh$models_fitted,
            sh$comparisons
          )
        }
      )
    },
    shiny::tags$p(
      "Exact Bayesian regression with unknown common noise. No sampling convergence checks are required. Predictive discrepancy checks use reproducible joint simulations."
    ),
    lapply(result$fits, function(f) {
      ot <- regression_fit_outcome_transform(f)
      has_ot <- outcome_transform_is_active(ot)
      shiny::tagList(
        shiny::tags$h5(paste(
          f$label,
          "\u2014",
          paste(f$terms[-1], collapse = " + "),
          if (has_ot) paste0(" [outcome: ", ot$label, "]") else ""
        )),
        if (has_ot && isTRUE(ot$learned) && length(ot$fold_lambdas)) {
          shiny::tags$p(sprintf(
            "Learned Box-Cox stability: full-data lambda_hat = %.4g; per-fold lambda_-i range [%.4g, %.4g], SD %.4g (estimated strictly from training rows inside each LOO fold).",
            ot$lambda,
            ot$fold_lambda_range[1],
            ot$fold_lambda_range[2],
            ot$fold_lambda_sd
          ))
        } else if (has_ot) {
          shiny::tags$p(sprintf(
            "Fixed outcome transform: %s (lambda = %.4g fixed a priori). Coefficients and noise SD below are on the modeled scale; predictions and plots are back-transformed to %s.",
            ot$kind,
            ot$lambda,
            result$spec$units
          ))
        },
        if (!is.null(f$domain_warning)) {
          shiny::tags$p(class = "alert alert-warning", f$domain_warning)
        },
        if (!is.null(f$prior_scale_warning)) {
          shiny::tags$p(class = "alert alert-warning", f$prior_scale_warning)
        },
        if (length(f$derived)) {
          shiny::tags$ul(lapply(f$derived, function(d) {
            shiny::tags$li(sprintf(
              "Derived %s (%s, %s): %s",
              d$term,
              d$formula,
              d$units,
              d$rationale
            ))
          }))
        },
        shiny::tags$p(sprintf(
          "Measurement noise SD%s: median %.3g %s; central 90%% interval %.3g to %.3g. Original-scale leave-one-out log predictive score: %.2f.",
          if (has_ot) " (modeled scale)" else "",
          f$noise$median,
          if (has_ot) "modeled units" else result$spec$units,
          f$noise$lower,
          f$noise$upper,
          f$elpd
        )),
        shiny::tags$table(
          class = "table table-sm",
          shiny::tags$caption(
            "Coefficient means and central 90% intervals; effects are per recorded meaningful change"
          ),
          shiny::tags$thead(shiny::tags$tr(lapply(
            c("Term", "Mean", "Lower", "Upper"),
            shiny::tags$th
          ))),
          shiny::tags$tbody(lapply(f$coefficients, function(c) {
            shiny::tags$tr(
              shiny::tags$td(c$term),
              shiny::tags$td(sprintf("%.3g", c$mean)),
              shiny::tags$td(sprintf("%.3g", c$lower)),
              shiny::tags$td(sprintf("%.3g", c$upper))
            )
          }))
        ),
        shiny::tags$table(
          class = "table table-sm",
          shiny::tags$caption(
            "Posterior predictive checks; fitted data are reused"
          ),
          shiny::tags$thead(shiny::tags$tr(lapply(
            c(
              "Check",
              "Replicated \u2265 observed",
              "Simulation 95% interval",
              "Review"
            ),
            shiny::tags$th
          ))),
          shiny::tags$tbody(lapply(f$checks, function(c) {
            shiny::tags$tr(
              shiny::tags$td(gsub("_", " ", c$statistic)),
              shiny::tags$td(sprintf("%.1f%%", 100 * c$tail_area)),
              shiny::tags$td(
                if (is.null(c$mc_interval)) {
                  "Not recorded"
                } else {
                  sprintf(
                    "%.1f\u2013%.1f%%",
                    100 * c$mc_interval[1],
                    100 * c$mc_interval[2]
                  )
                }
              ),
              shiny::tags$td(
                if (c$status == "review_mismatch") {
                  "Review mismatch"
                } else if (c$status == "simulation_uncertain") {
                  "Borderline; increase replicates"
                } else {
                  "No flag"
                }
              )
            )
          }))
        )
      )
    }),
    shiny::tags$p(sprintf(
      "Each model has %d checks, so an occasional flag is expected even from an adequate model. Checks use %d joint replicates (seed %d); tail-area resolution %.3g. The simulation interval describes Monte Carlo uncertainty in the tail area. Checks near the 2.5%% or 97.5%% screening boundaries remain borderline. Residual checks flag only a pattern stronger than the model reproduces. No flag does not establish adequate fit; these are not probabilities that a model is true.",
      length(result$fits[[1]]$checks),
      result$draws,
      result$seed,
      1 / result$draws
    )),
    if (!is.null(result$comparison)) {
      shiny::tagList(
        shiny::tags$h4(sprintf(
          "Does the extended model improve prediction? (%s comparison)",
          result$comparison$comparison_type %||% "nested"
        )),
        shiny::tags$p(sprintf(
          "Extended minus baseline leave-one-out log predictive score: %.2f; approximate paired standard error %.2f. Positive favors the extended model.",
          result$comparison$extended_minus_baseline,
          result$comparison$paired_se
        )),
        shiny::tags$p(result$comparison$interpretation)
      )
    },
    shiny::tags$p(
      "These results can motivate another revision or retaining neither model. Earlier models and frozen prospective tests keep their original meaning."
    )
  )
}

regression_optional_number <- function(x) {
  if (is.null(x) || !length(x) || is.na(x)) NULL else x
}

# A browser reports an emptied multiple select as NULL. Once a control exists its
# value therefore stands, even when empty; before that, the default does.
regression_selected <- function(input, name, default) {
  selected <- if (name %in% names(input)) input[[name]] else default
  selected <- as.character(selected %||% character())
  unname(selected[nzchar(selected)])
}

# The drawer has no control for a learned transform's bounds, so bounds from a
# draft stay until another kind is chosen.
regression_outcome_choice <- function(kind, lambda, previous) {
  kind <- kind %||% "none"
  if (identical(kind, "box_cox")) {
    return(list(kind = kind, lambda = lambda %||% 0.5))
  }
  if (identical(kind, previous$kind)) previous else list(kind = kind)
}

# The drawer describes the extended model by how it differs from the baseline.
# Any pair of models can be written this way, including one that replaces a
# linear predictor with a derived feature.
regression_model_controls <- function(baseline, extended) {
  list(
    baseline = as.character(baseline$predictors),
    added = if (is.null(extended)) {
      character()
    } else {
      setdiff(as.character(extended$predictors), baseline$predictors)
    },
    left_out = if (is.null(extended)) {
      character()
    } else {
      setdiff(as.character(baseline$predictors), extended$predictors)
    }
  )
}

# The extended model may only take something away from the baseline, such as its
# squared term or its outcome transform. The other controls then look the same as
# having no extended model.
regression_only_drops <- function(baseline, extended) {
  !is.null(extended) &&
    regression_can_drop(baseline$derived, baseline$outcome_transform) &&
    !regression_can_drop(extended$derived, extended$outcome_transform) &&
    setequal(extended$predictors, baseline$predictors)
}

regression_can_drop <- function(derived, outcome_transform) {
  length(derived) > 0L || outcome_transform_is_active(outcome_transform)
}

regression_server <- function(
  id,
  current,
  guard,
  draft = function() NULL,
  author = function() "You",
  retained = function() NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    prior <- shiny::reactiveVal(NULL)
    result <- shiny::reactiveVal(NULL)
    source <- shiny::reactiveVal(NULL)
    incoming <- shiny::reactiveVal(NULL)
    predictor_preview <- shiny::reactiveVal(NULL)
    baseline_derived <- shiny::reactiveVal(list())
    extended_derived <- shiny::reactiveVal(list())
    only_drops <- shiny::reactiveVal(FALSE)
    derived_sd_val <- shiny::reactiveVal(NULL)
    baseline_ot_val <- shiny::reactiveVal(list(kind = "none"))
    extended_ot_val <- shiny::reactiveVal(list(kind = "none"))
    status <- shiny::reactiveVal(
      "Attach predictor measurements, then ask chat to prepare a regression or preview the starting priors."
    )
    initialized <- FALSE
    safely <- function(code) {
      tryCatch(force(code), error = function(e) {
        status(cli::ansi_strip(conditionMessage(e)))
      })
    }
    shiny::observeEvent(
      current()$revisions[[1]]$claim$id,
      {
        prior(NULL)
        result(NULL)
        source(NULL)
        incoming(NULL)
        predictor_preview(NULL)
        baseline_derived(list())
        extended_derived(list())
        only_drops(FALSE)
        derived_sd_val(NULL)
        baseline_ot_val(list(kind = "none"))
        extended_ot_val(list(kind = "none"))
        initialized <<- FALSE
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    shiny::observe({
      if (!initialized && length(current()$predictors)) {
        defaults <- regression_form_defaults(current())
        for (name in c(
          "location",
          "intercept_sd",
          "effect_sd",
          "noise_sd",
          "noise_shape"
        )) {
          shiny::updateNumericInput(session, name, value = defaults[[name]])
        }
        shiny::updateNumericInput(
          session,
          "derived_sd",
          value = defaults$derived_sd %||% NA_real_
        )
        baseline_derived(defaults$baseline$derived %||% list())
        extended_derived(
          if (!is.null(defaults$extended)) {
            defaults$extended$derived %||% list()
          } else {
            list()
          }
        )
        only_drops(regression_only_drops(defaults$baseline, defaults$extended))
        derived_sd_val(defaults$derived_sd)
        baseline_ot_val(
          defaults$baseline$outcome_transform %||% list(kind = "none")
        )
        extended_ot_val(
          if (!is.null(defaults$extended)) {
            defaults$extended$outcome_transform %||% list(kind = "none")
          } else {
            list(kind = "none")
          }
        )
        initialized <<- TRUE
      }
    })
    output$evidence_selection <- shiny::renderUI({
      entries <- current()$observations
      if (!length(entries)) {
        return(shiny::tags$p("Attach outcome observations first."))
      }
      choices <- stats::setNames(
        vapply(entries, `[[`, character(1), "id"),
        vapply(
          entries,
          function(e) paste(e$data$source, "revision", e$revision, e$data$role),
          character(1)
        )
      )
      shiny::selectInput(
        session$ns("evidence_id"),
        "Outcome evidence to link",
        choices
      )
    })
    shiny::observeEvent(
      input$preview_predictors,
      safely({
        guard()
        shiny::req(input$predictor_csv)
        tokens <- trimws(strsplit(
          input$predictor_units %||% "",
          ",",
          fixed = TRUE
        )[[1]])
        parts <- strsplit(tokens, "=", fixed = TRUE)
        if (!length(parts) || any(lengths(parts) != 2L)) {
          abort_suppose("Specify each predictor unit as name=unit.")
        }
        units <- stats::setNames(
          vapply(parts, function(p) trimws(p[2]), character(1)),
          vapply(parts, function(p) trimws(p[1]), character(1))
        )
        predictor_preview(regression_predictors(
          current(),
          input$evidence_id,
          input$predictor_csv$datapath,
          units,
          input$predictor_source,
          author()
        ))
        status("Review the linked predictor measurements before attaching.")
      })
    )
    output$predictor_preview <- shiny::renderUI({
      d <- predictor_preview()
      if (is.null(d)) {
        return(NULL)
      }
      shiny::tagList(
        shiny::tags$p(paste(
          length(d$rows),
          "matched measurements from",
          d$source
        )),
        shiny::tags$ul(lapply(names(d$units), function(n) {
          shiny::tags$li(paste(n, "in", d$units[[n]]))
        })),
        shiny::actionButton(
          session$ns("attach_predictors"),
          "Attach reviewed predictors"
        )
      )
    })
    shiny::observeEvent(
      input$attach_predictors,
      safely({
        guard()
        shiny::req(predictor_preview())
        current(record_predictors(current(), predictor_preview()))
        predictor_preview(NULL)
        prior(NULL)
        result(NULL)
        status(
          "Predictor measurements retained. Prepare and review the regression priors next."
        )
      })
    )
    output$selection <- shiny::renderUI({
      designs <- current()$predictors
      if (!length(designs)) {
        return(shiny::tags$p("No predictor dataset is attached yet."))
      }
      choices <- stats::setNames(
        vapply(designs, `[[`, character(1), "id"),
        vapply(
          designs,
          function(d) paste(d$source, paste(names(d$units), collapse = ", ")),
          character(1)
        )
      )
      selected <- shiny::isolate(input$design_id)
      if (!isTRUE(selected %in% unname(choices))) {
        selected <- utils::tail(unname(choices), 1)
      }
      shiny::selectInput(
        session$ns("design_id"),
        "Predictor dataset",
        choices,
        selected = selected
      )
    })
    active_design <- shiny::reactive({
      designs <- current()$predictors
      if (!length(designs)) {
        return(NULL)
      }
      d <- Filter(function(d) identical(d$id, input$design_id), designs)
      if (length(d)) d[[1]] else utils::tail(designs, 1)[[1]]
    })
    output$incoming <- shiny::renderUI({
      d <- incoming()
      if (is.null(d)) {
        return(NULL)
      }
      shiny::tagList(
        form_draft_notice(d),
        shiny::actionButton(
          session$ns("use_chat_draft"),
          "Use chat draft instead of my newer edits"
        )
      )
    })
    output$model_selection <- shiny::renderUI({
      d <- active_design()
      if (is.null(d)) {
        return(NULL)
      }
      names <- names(d$units)
      saved <- source()
      drafted <- !is.null(saved) && identical(saved$values$design_id, d$id)
      described <- if (drafted) {
        saved$values
      } else {
        regression_form_defaults(current())
      }
      chosen <- regression_model_controls(
        described$baseline,
        described$extended
      )
      if (!identical(described$design_id, d$id)) {
        chosen <- lapply(chosen, function(x) character())
      }
      if (!drafted) {
        chosen <- shiny::isolate(lapply(
          stats::setNames(names(chosen), names(chosen)),
          function(name) regression_selected(input, name, chosen[[name]])
        ))
      }
      chosen <- lapply(chosen, intersect, names)
      if (!length(chosen$baseline) && !length(baseline_derived())) {
        chosen$baseline <- names[1]
      }
      shiny::tagList(
        shiny::selectInput(
          session$ns("baseline"),
          "Baseline linear predictor(s)",
          names,
          selected = chosen$baseline,
          multiple = TRUE
        ),
        shiny::selectInput(
          session$ns("added"),
          "Linear predictor(s) the extended model adds",
          names,
          selected = chosen$added,
          multiple = TRUE
        ),
        shiny::selectInput(
          session$ns("left_out"),
          "Baseline predictor(s) the extended model leaves out",
          names,
          selected = chosen$left_out,
          multiple = TRUE
        ),
        shiny::tags$p(
          class = "hint",
          "Leave a predictor out when a derived feature replaces it, such as log(duration) in place of duration."
        )
      )
    })
    output$drop_control <- shiny::renderUI({
      if (!regression_can_drop(baseline_derived(), baseline_ot_val())) {
        return(NULL)
      }
      shiny::checkboxInput(
        session$ns("only_drops"),
        "Compare with the baseline minus its derived features and outcome transform",
        value = shiny::isolate(only_drops())
      )
    })
    shiny::observeEvent(
      input$only_drops,
      only_drops(isTRUE(input$only_drops)),
      ignoreInit = TRUE
    )
    output$derived_predictors_ui <- shiny::renderUI({
      d <- active_design()
      if (is.null(d)) {
        return(NULL)
      }
      names <- names(d$units)
      keep <- function(name, position) {
        previous <- shiny::isolate(input[[name]])
        if (isTRUE(previous %in% names)) previous else names[position]
      }
      shiny::tagList(
        shiny::selectInput(
          session$ns("derived_x"),
          "Primary predictor",
          names,
          selected = keep("derived_x", 1L)
        ),
        if (
          identical(input$derived_kind, "interaction") && length(names) >= 2L
        ) {
          shiny::selectInput(
            session$ns("derived_y"),
            "Second predictor (for interaction)",
            names,
            selected = keep("derived_y", 2L)
          )
        }
      )
    })
    shiny::observeEvent(
      input$add_derived,
      safely({
        guard()
        kind <- input$derived_kind %||% "interaction"
        feat <- as_derived_feature(list(
          kind = kind,
          predictors = c(
            input$derived_x,
            if (identical(kind, "interaction")) input$derived_y
          ),
          rationale = input$derived_rationale %||% "",
          ref = if (identical(kind, "log")) {
            regression_optional_number(input$derived_ref)
          }
        ))
        item <- derived_feature_to_form(feat)
        if (identical(input$derived_target, "baseline")) {
          baseline_derived(c(baseline_derived(), list(item)))
        } else {
          extended_derived(c(extended_derived(), list(item)))
        }
        prior(NULL)
        result(NULL)
        status(sprintf(
          "Added derived feature %s (%s) to %s. Preview regression priors to inspect its implications.",
          feat$term,
          feat$formula,
          input$derived_target %||% "extended"
        ))
      })
    )
    shiny::observeEvent(
      input$clear_derived,
      safely({
        guard()
        if (identical(input$derived_target, "baseline")) {
          baseline_derived(list())
        } else {
          extended_derived(list())
        }
        prior(NULL)
        result(NULL)
        status(sprintf(
          "Cleared derived features on %s.",
          input$derived_target %||% "extended"
        ))
      })
    )
    shiny::observeEvent(
      input$derived_sd,
      {
        derived_sd_val(regression_optional_number(input$derived_sd))
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    shiny::observeEvent(
      list(input$baseline_outcome_transform, input$baseline_box_cox_lambda),
      {
        baseline_ot_val(regression_outcome_choice(
          input$baseline_outcome_transform,
          input$baseline_box_cox_lambda,
          baseline_ot_val()
        ))
      },
      ignoreInit = TRUE
    )
    shiny::observeEvent(
      list(input$extended_outcome_transform, input$extended_box_cox_lambda),
      {
        extended_ot_val(regression_outcome_choice(
          input$extended_outcome_transform,
          input$extended_box_cox_lambda,
          extended_ot_val()
        ))
      },
      ignoreInit = TRUE
    )
    output$model_summary <- shiny::renderUI({
      v <- values()
      describe <- function(model, label) {
        if (is.null(model)) {
          return(NULL)
        }
        features <- lapply(model$derived, as_derived_feature)
        terms <- c(model$predictors, vapply(features, `[[`, "", "term"))
        shiny::tagList(
          shiny::tags$p(
            shiny::tags$strong(label),
            paste0(
              if (length(terms)) {
                paste(terms, collapse = " + ")
              } else {
                "no terms yet"
              },
              if (outcome_transform_is_active(model$outcome_transform)) {
                ot <- as_outcome_transform(model$outcome_transform)
                paste(", fitted to", ot$label)
              }
            )
          ),
          if (length(features)) {
            shiny::tags$ul(lapply(features, function(f) {
              shiny::tags$li(sprintf("%s: %s", f$term, f$rationale))
            }))
          }
        )
      }
      shiny::tags$div(
        describe(v$baseline, "Baseline model:"),
        describe(v$extended, "Extended model:")
      )
    })
    values <- shiny::reactive({
      if (!length(current()$predictors)) {
        return(list())
      }
      defaults <- regression_form_defaults(current())
      default <- regression_model_controls(
        defaults$baseline,
        defaults$extended
      )
      base_preds <- regression_selected(input, "baseline", default$baseline)
      added_preds <- regression_selected(input, "added", default$added)
      left_out <- regression_selected(input, "left_out", default$left_out)
      bd <- baseline_derived()
      ed <- extended_derived()
      b_ot <- baseline_ot_val()
      e_ot <- extended_ot_val()
      base_model <- list(
        predictors = base_preds,
        derived = bd,
        outcome_transform = b_ot
      )
      left_out <- intersect(left_out, base_preds)
      ext_model <- if (
        length(added_preds) ||
          length(left_out) ||
          length(ed) ||
          !identical(e_ot$kind, "none") ||
          (only_drops() && regression_can_drop(bd, b_ot))
      ) {
        list(
          predictors = union(setdiff(base_preds, left_out), added_preds),
          derived = ed,
          outcome_transform = e_ot
        )
      } else {
        NULL
      }
      list(
        design_id = input$design_id %||% defaults$design_id,
        baseline = base_model,
        extended = ext_model,
        location = input$location %||% defaults$location,
        intercept_sd = input$intercept_sd %||% defaults$intercept_sd,
        effect_sd = input$effect_sd %||% defaults$effect_sd,
        derived_sd = derived_sd_val(),
        noise_sd = input$noise_sd %||% defaults$noise_sd,
        noise_shape = input$noise_shape %||% defaults$noise_shape
      )
    })
    form_state <- shiny::reactive(list(
      values = values(),
      version = regression_form_version(values())
    ))
    sync_ui_from_values <- function(v) {
      d <- Filter(
        function(d) identical(d$id, v$design_id),
        current()$predictors
      )[[1]]
      choices <- names(d$units)
      chosen <- regression_model_controls(v$baseline, v$extended)
      shiny::updateSelectInput(session, "design_id", selected = v$design_id)
      for (name in names(chosen)) {
        shiny::updateSelectInput(
          session,
          name,
          choices = choices,
          selected = chosen[[name]]
        )
      }
      baseline_derived(v$baseline$derived %||% list())
      extended_derived(
        if (!is.null(v$extended)) v$extended$derived %||% list() else list()
      )
      b_ot <- outcome_transform_to_form(
        v$baseline$outcome_transform %||% "none"
      )
      e_ot <- if (!is.null(v$extended)) {
        outcome_transform_to_form(v$extended$outcome_transform %||% "none")
      } else {
        list(kind = "none")
      }
      baseline_ot_val(b_ot)
      extended_ot_val(e_ot)
      shiny::updateSelectInput(
        session,
        "baseline_outcome_transform",
        selected = b_ot$kind
      )
      if (!is.null(b_ot$lambda)) {
        shiny::updateNumericInput(
          session,
          "baseline_box_cox_lambda",
          value = b_ot$lambda
        )
      }
      shiny::updateSelectInput(
        session,
        "extended_outcome_transform",
        selected = e_ot$kind
      )
      if (!is.null(e_ot$lambda)) {
        shiny::updateNumericInput(
          session,
          "extended_box_cox_lambda",
          value = e_ot$lambda
        )
      }
      only_drops(regression_only_drops(v$baseline, v$extended))
      shiny::updateCheckboxInput(session, "only_drops", value = only_drops())
      derived_sd_val(v$derived_sd)
      shiny::updateNumericInput(
        session,
        "derived_sd",
        value = v$derived_sd %||% NA_real_
      )
      for (name in c(
        "location",
        "intercept_sd",
        "effect_sd",
        "noise_sd",
        "noise_shape"
      )) {
        shiny::updateNumericInput(session, name, value = v[[name]])
      }
    }
    restore_settings <- function() {
      v <- regression_form_defaults(current())
      sync_ui_from_values(v)
      prior(NULL)
      result(NULL)
      source(NULL)
      incoming(NULL)
      status(
        "Reviewed model settings are ready to continue. Preview its priors before fitting another revision."
      )
    }
    apply_draft <- function(d) {
      check_seal(d, "suppose_form_draft")
      if (!identical(d$base_id, proposal_basis_id(current()))) {
        abort_suppose(
          "This draft belongs to an earlier record. Ask chat to refresh it.",
          "stale"
        )
      }
      preview <- workbench_form_preview(current(), "regression", d$values)
      v <- preview$values
      sync_ui_from_values(v)
      prior(list(spec = preview$fit, values = v))
      result(NULL)
      source(d)
      incoming(NULL)
      status(
        "Chat filled the model form and prepared prior predictions. Review the assumptions and independence setting before fitting."
      )
    }
    shiny::observeEvent(
      draft(),
      safely({
        d <- draft()
        if (
          !is.null(d$form_base_id) &&
            !identical(d$form_base_id, form_state()$version)
        ) {
          incoming(d)
          status(
            "You edited the form while chat worked. Your edits are kept; choose whether to use the incoming draft."
          )
        } else {
          apply_draft(d)
        }
      })
    )
    shiny::observeEvent(
      input$use_chat_draft,
      safely({
        guard()
        shiny::req(incoming())
        apply_draft(incoming())
      })
    )
    shiny::observeEvent(
      input$preview,
      safely({
        guard()
        p <- workbench_form_preview(current(), "regression", values())
        prior(list(spec = p$fit, values = p$values))
        result(NULL)
        if (
          !is.null(source()) && !identical(source()$base_id, p$fit$basis_id)
        ) {
          source(NULL)
        }
        status(
          "Review the new prior assumptions and predictive intervals before fitting."
        )
      })
    )
    output$prior_card <- shiny::renderUI({
      p <- prior()
      if (is.null(p)) {
        return(NULL)
      }
      shiny::tagList(
        form_draft_notice(source()),
        regression_prior_details(p$spec),
        shiny::plotOutput(session$ns("prior_plot"), height = "500px"),
        shiny::checkboxInput(
          session$ns("independent"),
          "These rows are independent measurement units",
          shiny::isolate(input$independent) %||%
            any(vapply(
              current()$regressions,
              function(e) {
                identical(e$result$spec$evidence_id, p$spec$evidence_id) &&
                  isTRUE(e$result$independent)
              },
              logical(1)
            ))
        ),
        shiny::actionButton(
          session$ns("fit"),
          "Fit reviewed priors and check predictions"
        )
      )
    })
    output$prior_plot <- shiny::renderPlot(
      {
        shiny::req(prior())
        print(regression_app_plot(prior()$spec))
      },
      alt = "Prior mean and outcome intervals at the recorded predictor values. These new assumptions have not yet been fitted."
    )
    shiny::observeEvent(
      input$fit,
      safely({
        guard()
        shiny::req(prior())
        if (
          !identical(
            regression_form_version(values()),
            regression_form_version(prior()$values)
          )
        ) {
          abort_suppose(
            "Settings changed. Preview priors again before fitting.",
            "stale"
          )
        }
        result(fit_regression(
          current(),
          prior()$spec,
          independent = input$independent,
          reviewed = TRUE,
          draws = input$ppc_draws %||% 1000
        ))
        status(
          "Fits and checks are ready. Review the predictive discrepancies, disagreement surface, and comparison, then retain your choice."
        )
      })
    )
    output$result_card <- shiny::renderUI({
      r <- result()
      if (is.null(r)) {
        return(NULL)
      }
      default_focal <- regression_default_focal(r$spec)
      shiny::tagList(
        regression_result_details(r),
        shiny::plotOutput(session$ns("prediction_plot"), height = "500px"),
        shiny::plotOutput(session$ns("residual_plot"), height = "500px"),
        shiny::tags$details(
          shiny::tags$summary("Inspect joint predictive simulations"),
          shiny::plotOutput(session$ns("checks_plot"), height = "900px")
        ),
        if (!is.null(r$comparison)) {
          shiny::tagList(
            shiny::plotOutput(session$ns("comparison_plot"), height = "350px"),
            if (length(r$spec$source_predictors) > 2L) {
              shiny::selectInput(
                session$ns("disagreement_focal"),
                "Focal predictor(s) for model disagreement (1-2; others held at reference values)",
                choices = r$spec$source_predictors,
                selected = default_focal,
                multiple = TRUE
              )
            },
            shiny::plotOutput(session$ns("disagreement_plot"), height = "420px")
          )
        },
        shiny::radioButtons(
          session$ns("choice"),
          "Which model should be retained for this review?",
          c(
            stats::setNames(
              vapply(r$fits, `[[`, character(1), "label"),
              vapply(r$fits, `[[`, character(1), "label")
            ),
            "Neither is adequate" = "neither"
          ),
          selected = if (length(r$fits) == 1L) "baseline" else "neither"
        ),
        shiny::textAreaInput(
          session$ns("reason"),
          "Reason for the choice and remaining limitations",
          value = source()$reason %||% ""
        ),
        shiny::actionButton(
          session$ns("retain"),
          "Retain reviewed model choice"
        )
      )
    })
    for (view in c("prediction", "residuals", "checks", "comparison")) {
      local({
        v <- view
        name <- if (v == "residuals") "residual_plot" else paste0(v, "_plot")
        output[[name]] <- shiny::renderPlot(
          {
            shiny::req(result())
            print(regression_app_plot(result(), v))
          },
          alt = paste(
            "Regression",
            v,
            "view. Numeric results and model-check explanations appear above."
          )
        )
      })
    }
    output$disagreement_plot <- shiny::renderPlot(
      {
        r <- shiny::req(result())
        shiny::req(length(r$fits) == 2L)
        # The choice outlives the fit it was made for.
        focal <- intersect(
          input$disagreement_focal,
          regression_spec_source_predictors(r$spec)
        )
        if (!length(focal) || length(focal) > 2L) {
          focal <- regression_default_focal(r$spec)
        }
        print(regression_app_plot(r, "disagreement", focal = focal))
      },
      alt = "Model disagreement surface showing where baseline and extended predictions diverge across feasible predictor settings."
    )
    shiny::observeEvent(
      input$retain,
      safely({
        guard()
        shiny::req(result())
        if (!isTRUE(result()$draws == (input$ppc_draws %||% 1000))) {
          abort_suppose(
            "Predictive-check settings changed. Fit again before retaining.",
            "stale"
          )
        }
        if (
          !identical(
            regression_form_version(values()),
            regression_form_version(prior()$values)
          )
        ) {
          abort_suppose(
            "Model settings changed. Preview and fit again before retaining.",
            "stale"
          )
        }
        current(record_regression(
          current(),
          result(),
          input$choice,
          author(),
          input$reason,
          reviewed = TRUE,
          form_draft = source()
        ))
        prior(NULL)
        result(NULL)
        source(NULL)
        retained()
        status(
          "Reviewed model choice retained with both fits and their checks. Earlier scientific history is unchanged."
        )
      })
    )
    output$search_ledger <- shiny::renderUI({
      hist <- regression_search_history(current())
      if (!length(hist)) {
        return(NULL)
      }
      shiny::tagList(lapply(hist, function(sh) {
        if (isTRUE(sh$repeated_search)) {
          shiny::tags$p(class = "alert alert-warning", sh$warning)
        } else {
          shiny::tags$p(
            class = "hint",
            sprintf(
              "Exploratory search history (%s): %d review, %d fitted model(s).",
              substr(sh$evidence_id, 1, 8),
              sh$reviews,
              sh$models_fitted
            )
          )
        }
      }))
    })
    output$retained <- shiny::renderUI(lapply(
      current()$regressions,
      function(e) {
        key <- paste0("saved_", substr(e$id, 1, 12))
        output[[key]] <- shiny::renderPlot(
          print(regression_app_plot(e$result, "residuals")),
          alt = "Retained residual patterns for the reviewed models."
        )
        shiny::tags$details(
          shiny::tags$summary(paste(
            "Reviewed regression:",
            e$choice,
            "\u2014",
            e$reason
          )),
          inquiry_field("Reviewed by", e$author),
          form_draft_notice(e$form_draft),
          regression_prior_details(e$result$spec),
          regression_result_details(e$result),
          shiny::plotOutput(session$ns(key), height = "500px")
        )
      }
    ))
    output$status <- shiny::renderText(status())
    list(
      prior = prior,
      result = result,
      source = source,
      incoming = incoming,
      status = status,
      form_state = form_state,
      restore_settings = function() safely(restore_settings()),
      restore = function(d) safely(apply_draft(d))
    )
  })
}

regression_app_plot <- function(
  x,
  view = if (identical(x$type, "suppose_regression_spec")) {
    "prior"
  } else {
    "prediction"
  },
  focal = NULL
) {
  plot <- plot_regression(x, view, focal = focal)
  widths <- c(title = 35, subtitle = 45, caption = 48, x = 40, y = 28)
  labels <- lapply(names(widths), function(name) {
    text <- plot$labels[[name]]
    if (is.null(text)) {
      return(NULL)
    }
    paste(strwrap(text, width = widths[[name]]), collapse = "\n")
  })
  plot + do.call(ggplot2::labs, stats::setNames(labels, names(widths)))
}
