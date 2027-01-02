# Read the saved results, never rerun a comparison against today's record.
# Each collection is append-only. Only a plan reference establishes lineage:
# a later choice in another collection need not replace this one.
inquiry_reviews <- function(x, collection, latest = FALSE) {
  entries <- x[[collection]]
  n <- length(entries)
  if (!n) {
    return(list())
  }
  lapply(if (latest) n else seq_len(n), function(i) {
    entry <- entries[[i]]
    review <- entry[c("id", "created_at", "author", "choice", "reason")]
    if (collection == "migration_reviews") {
      review["action"] <- entry["action"]
    }
    review$review_number <- i
    review$latest_in_history <- i == n
    if (latest) {
      review$author <- host_cut(review$author, 80L)
      review$choice <- host_cut(review$choice, 120L)
      review$reason <- host_cut(review$reason, 300L)
    }
    details <- switch(
      collection,
      migration_reviews = inquiry_migration_review(x, entry, latest),
      batch_reviews = inquiry_batch_review(x, entry, latest),
      research_designs = inquiry_design_review(x, entry, latest)
    )
    # Even one plan can contain 100 tied candidates with user-defined IDs.
    # Omit oversized details as a unit rather than cutting a tie or JSON row.
    if (latest && nchar(inquiry_context_json(details)) > 4000L) {
      decision <- entry$comparison %||% entry$design
      return(c(
        review,
        list(
          decision_id = decision$id,
          recommendation_count = length(decision$recommended),
          details_omitted = TRUE
        )
      ))
    }
    c(review, details)
  })
}

inquiry_migration_review <- function(x, entry, latest) {
  d <- entry$comparison
  m <- d$model
  # Later forecast assessments can refer to the same offer. Only the linked
  # cohort supplied the orders used by this decision.
  pilot <- Filter(function(a) identical(a$data$id, m$cohort_id), x$cohorts)[[1]]
  if (latest) {
    # Keep the baseline, the two adoption cases and staffing signals. The
    # full read also has the prediction for every possible order count.
    if (!is.null(d$information)) {
      d$information$orders <- NULL
    }
    d$preference$author <- host_cut(d$preference$author, 80L)
    d$preference$reason <- host_cut(d$preference$reason, 200L)
    d$model$capacity <- m$capacity[c(
      "id",
      "wording",
      "scope",
      "author",
      "assumptions"
    )]
  }
  list(
    score_units = "utility points",
    budget_units = "staff hours for one check",
    matches_current_claim = identical(
      m$claim_id,
      utils::tail(x$revisions, 1)[[1]]$claim$id
    ),
    adoption_evidence = pilot$data[c(
      "id",
      "source",
      "protocol",
      "evidence_kind",
      "totals"
    )],
    comparison = d
  )
}

inquiry_batch_review <- function(x, entry, latest) {
  d <- entry$comparison
  plan <- research_plan(x, d$plan_id)
  if (latest) {
    d$rows <- lapply(d$rows, function(row) {
      row[intersect(
        c("id", "temperature", "repeats", "cost", "benefit", "net", "tied"),
        names(row)
      )]
    })
    d$separate <- NULL
  }
  list(
    score_units = d$cost_units,
    budget_units = "independent preparations",
    source_plan = list(
      id = plan$id,
      latest_in_history = identical(plan$id, host_last_id(x$research_designs)),
      regression_id = plan$design$regression_id,
      threshold = plan$design$threshold,
      units = plan$design$units,
      target = plan$design$target,
      predictor_units = plan$design$predictor_units,
      max_units = plan$design$max_units,
      recommended = plan$design$recommended,
      choice = plan$choice
    ),
    comparison = d
  )
}

inquiry_design_review <- function(x, entry, latest) {
  d <- entry$design
  spec <- research_regression(x, d$regression_id)$result$spec
  if (latest) {
    d <- d[intersect(
      names(d),
      c(
        "id",
        "regression_id",
        "fit_id",
        "source_plan_id",
        "model",
        "purpose",
        "target",
        "predictor_units",
        "threshold",
        "preference",
        "rationale",
        "max_units",
        "units",
        "loss_units",
        "current",
        "current_loss",
        "recommended",
        "no_design_reason"
      )
    )]
    d$preference <- host_cut(d$preference, 160L)
    d$rationale <- host_cut(d$rationale, 200L)
    candidates <- entry$design$candidates
    d$candidate_count <- length(candidates)
    if (length(candidates) > 5L) {
      candidates <- Filter(
        function(row) {
          row$candidate_id %in% c(entry$choice, d$recommended)
        },
        candidates
      )
    }
    d$candidates <- lapply(candidates, function(row) {
      row[c(
        "candidate_id",
        "predictors",
        "repeats",
        "feasible",
        "eligible",
        "benefit",
        "cost",
        "net_benefit"
      )]
    })
  }
  list(
    claim_id = spec$claim_id,
    claim_revision = spec$revision,
    matches_current_claim = spec$revision == length(x$revisions),
    evidence_id = spec$evidence_id,
    design = d
  )
}
