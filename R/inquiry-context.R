# Rebuild an agent's history from the visible transcript. Placeholders left by
# cancelled, failed or stopped responses stay visible to the person, but the
# model never wrote them, so they are not replayed as its replies.
inquiry_visible_messages <- function(messages, record) {
  if (is.null(inquiry_opening(record))) {
    return(messages)
  }
  lessons <- vapply(worked_examples(), worked_lesson, "")
  Filter(
    function(m) !identical(m$role, "assistant") || !m$text %in% lessons,
    messages
  )
}

inquiry_turns <- function(messages, record = NULL) {
  messages <- inquiry_visible_messages(messages, record)
  replies <- Filter(
    function(m) !isTRUE(m[["status"]] %in% interrupted_response_statuses),
    messages
  )
  lapply(replies, function(m) ellmer::Turn(m[["role"]], m[["text"]]))
}

# Runtime tools belong to the receiving agent. Deputy transfers conversational
# state and integrity-checked result archives through its public session API.
transfer_inquiry_session <- function(from, to) {
  path <- tempfile("suppose-session-", fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  from$save_session(path)
  to$load_session(path)
  invisible(to)
}

inquiry_context_summary <- function(request) {
  x <- request$base
  e <- utils::tail(x$revisions, 1)[[1]]
  collections <- c(
    "observations",
    "predictors",
    "updates",
    "commitments",
    "assessments",
    "sensitivities",
    "model_extensions",
    "regressions",
    "research_designs",
    "batch_reviews",
    "review_evidence",
    "migration_reviews",
    "projections",
    "projection_choices",
    "cohorts",
    "rates",
    "forecasts",
    "forecast_assessments",
    "artifacts"
  )
  compact <- function(z) {
    text <- as.character(json_data(plain(z)))
    if (nchar(text) <= 5000L) {
      z
    } else {
      list(
        preview = substr(text, 1L, 4500L),
        truncated = TRUE,
        details = "Use read_inquiry for the full current record."
      )
    }
  }
  list(
    record_id = x$record_id,
    revision = length(x$revisions),
    claim = compact(e$claim),
    applied_review = if (is.null(e$acceptance)) {
      "unreviewed"
    } else {
      e$acceptance$kind %||% "numerical candidate"
    },
    pending_interpretation = compact(request$changes$claim),
    pending_status = "Suggestions are not applied revisions or reviewed commitments.",
    observations = lapply(utils::tail(x$observations, 5), function(a) {
      list(
        id = a$id,
        source = a$data$source,
        rows = length(a$data$rows),
        role = a$data$role,
        exposure = a$data$exposure,
        revision = a$revision,
        units = a$data$target_units
      )
    }),
    predictor_datasets = lapply(utils::tail(x$predictors, 5), function(d) {
      list(
        id = d$id,
        evidence_id = d$evidence_id,
        units = d$units,
        rows = length(d$rows),
        revision = d$revision
      )
    }),
    # A named vector loses its labels when serialized into the agent prompt.
    retained_counts = stats::setNames(
      lapply(collections, function(name) length(x[[name]])),
      collections
    ),
    summary_scope = "Latest five evidence and predictor attachments, latest regression and latest review of each kind. read_inquiry includes all decision reviews in save order.",
    latest_measurement = compact(inquiry_measurements(x, latest = TRUE)),
    latest_regression = compact(utils::tail(regression_inventory(x), 1)),
    latest_research_design = inquiry_reviews(
      x,
      "research_designs",
      latest = TRUE
    ),
    latest_batch_review = inquiry_reviews(x, "batch_reviews", latest = TRUE),
    latest_migration_review = inquiry_reviews(
      x,
      "migration_reviews",
      latest = TRUE
    ),
    latest_regression_tests = compact(utils::tail(
      regression_test_inventory(x),
      2
    )),
    latest_regression_sensitivity = compact(utils::tail(
      x$regression_sensitivities,
      1
    )),
    model_worlds = lapply(x$model_worlds, function(w) {
      list(
        id = w$id,
        title = w$title,
        scope = w$scope,
        structure = w$structure,
        capabilities = w$capabilities,
        limitations = w$limitations
      )
    }),
    model_implications = compact(x$model_implications),
    latest_projections = compact(utils::tail(projection_inventory(x), 1)),
    cohorts = compact(utils::tail(cohort_inventory(x), 5)),
    latest_rates = compact(utils::tail(rate_inventory(x), 3)),
    latest_forecasts = compact(utils::tail(forecast_inventory(x), 2)),
    workbench_forms = lapply(request$form_state, function(f) {
      if (is.null(f)) {
        return(NULL)
      }
      values <- f$values
      if (!is.null(values$csv_text)) {
        values$csv_text <- "Table already staged; do not resend unless correcting it."
      }
      compact(list(values = values, version = f$version))
    }),
    methods = c(
      "For external-model summaries, expected/future/change triplets are 5th percentile, median, 95th percentile. Explain them as pointwise central 90% intervals in outcome units, distinguishing an average from an individual future observation; use ordinary language rather than internal field names.",
      "Model worlds are external simulation snapshots: brms fits, or smaller versions of one that projpred projected onto selected_terms. Model implications are human-reviewed interpretations, not evidence or numerical test commitments. Use read_inquiry for scenario predictions. External-model refitting and experiment design are not available; do not route these snapshots to built-in regression tools.",
      "projections compare smaller versions of a brms model. compare_submodels() and project_submodel() run in R, or in the sandbox when it is on; no tool here runs them. In the workbench, /submodels opens a comparison from the record, where the person reviews it and records a decision; you cannot. suggested_size is a rule of thumb, and only decisions says what a person decided. A selected predictor is not shown to be a cause, and predictors in correlated pairs can stand in for each other.",
      "Unknown-noise regression supports one to five numeric predictors and reviewed derived features (interaction, log, quadratic, Arrhenius, sqrt, reciprocal; up to 8 terms); no known batch SD is required.",
      "draft_measurements prepares pasted CSV outcomes and predictors for one human-reviewed import.",
      "draft_regression prepares priors only; the human fits and retains in Fit and compare models.",
      "draft_research_design can prepare a planning review from a retained regression. It cannot freeze or execute a test.",
      "draft_regression_test prepares joint unknown-noise future-test reviews; only the human freezes and assesses. Use the regression-specific form for retained regressions.",
      "draft_regression_sensitivity compares exact prior/likelihood perturbations and optional plan rankings; utility changes are separate.",
      "A rate, such as the share of accounts that buy, has its own exact model in R: rate_prior(), predict_rate(), rate_scenario(), update_rate() and record_rate(). commit_forecast() freezes a forecast of a future cohort and assess_forecast() judges it after its deadline; only the human does either. In the workbench, /forecast opens forms for beliefs, scenarios, cohort results, updates, and freezing and assessing a forecast; the human previews and keeps each one. draft_forecast fills in the forms for a belief, a scenario, and a forecast to freeze; the human attaches results, learns from them, and assesses. Do not route a rate to the normal models. A rate scenario is not a forecast, and interview or survey answers never update a rate or test a forecast.",
      "read_inquiry retrieves details omitted here; no routine read is necessary."
    )
  )
}

inquiry_context_json <- function(summary) {
  state <- jsonlite::toJSON(
    plain(summary),
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  )
  # Record text can quote the delimiters themselves. Escape them inside the
  # JSON so that recovering the original value only requires a JSON parse.
  gsub("<", "\\u003c", state, fixed = TRUE)
}

inquiry_context_prompt <- function(prompt, summary) {
  # JSON is one line, so user text cannot terminate this delimited section.
  prompt <- gsub(
    "\n<suppose-current-state>\n[^\n]*\n</suppose-current-state>\n",
    "",
    prompt,
    perl = TRUE
  )
  paste0(
    prompt,
    "\n<suppose-current-state>\n",
    inquiry_context_json(summary),
    "\n</suppose-current-state>\n"
  )
}

# Validation failures need a useful short message, not captured Shiny closures
# or rlang stack frames that force a second tool call just to read an error.
compact_inquiry_tool <- function(tool) {
  original <- tool
  fun <- function() {
    args <- as.list(environment())
    tryCatch(do.call(original, args), error = function(e) {
      stop(structure(
        list(message = cli::ansi_strip(conditionMessage(e)), call = NULL),
        class = unique(c(
          setdiff(class(e), "rlang_error"),
          "error",
          "condition"
        ))
      ))
    })
  }
  formals(fun) <- formals(original)
  ellmer::tool(
    fun,
    tool@description,
    arguments = tool@arguments@properties,
    name = tool@name,
    convert = tool@convert,
    annotations = tool@annotations
  )
}
