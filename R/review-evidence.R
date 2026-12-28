# This exchange is deliberately limited to the synthetic coating exercise.
# The packet checksum detects edits. It cannot authenticate a laboratory.
evidence_hash <- function(text) {
  digest::digest(enc2utf8(text), algo = "sha256", serialize = FALSE)
}

evidence_json <- function(text) {
  check_text(text, "evidence JSON")
  tryCatch(
    jsonlite::parse_json(text, simplifyVector = FALSE),
    error = function(e) {
      abort_suppose("Cannot read this evidence report.", "record")
    }
  )
}

evidence_packet <- function(packet) {
  if (!is.list(packet) || !identical(packet$version, "coating-evidence/1")) {
    abort_suppose(
      "Select the synthetic measured table. Simulations and predictions are for inspection only.",
      "source"
    )
  }
  members <- packet$members
  if (!is.list(members) || !length(members) || length(members) > 50L) {
    abort_suppose("Expected 1 to 50 ordered observations.")
  }
  ids <- vapply(
    members,
    function(m) {
      check_text(m$json, "member")
      if (!identical(evidence_hash(m$json), m$sha256)) {
        abort_suppose("The measurement digest changed.", "integrity")
      }
      m$sha256
    },
    ""
  )
  if (
    anyDuplicated(ids) ||
      !identical(evidence_hash(paste0(ids, collapse = "")), packet$snapshot_id)
  ) {
    abort_suppose("Snapshot members or their order changed.", "integrity")
  }
  lapply(members, function(m) {
    row <- evidence_json(m$json)
    if (!is.list(row) || !is.list(row$scope)) {
      abort_suppose("Missing review or result.", "reference")
    }
    row
  })
}

evidence_review <- function(x, id, current = TRUE) {
  plan <- research_plan(x, id)
  fit <- research_regression(x, plan$design$regression_id)
  if (current) {
    research_current_model(x, fit)
    if (
      !identical(utils::tail(x$research_designs, 1)[[1]]$id, id) ||
        !identical(utils::tail(x$regressions, 1)[[1]]$id, fit$id)
    ) {
      abort_suppose(
        "The review or model changed. Check the new decision first.",
        "stale"
      )
    }
  }
  candidate <- Filter(
    function(c) identical(c$candidate_id, plan$choice),
    plan$design$candidates
  )
  if (
    !length(candidate) ||
      !identical(plan$choice, "low-6") ||
      !identical(plan$design$units, "MPa") ||
      !identical(
        plan$design$predictor_units,
        list(temperature = "degC", duration = "minutes")
      ) ||
      !identical(
        json_data(candidate[[1]]$predictors),
        json_data(list(temperature = 140, duration = 60))
      ) ||
      candidate[[1]]$repeats != 6 ||
      !identical(x$observations[[1]]$data$source, "synthetic:worked-example")
  ) {
    abort_suppose(
      "Open the synthetic coating review for six preparations at 140 \u00b0C.",
      "source"
    )
  }
  list(
    review_id = id,
    record_id = x$record_id,
    claim_id = fit$result$spec$claim_id,
    claim_revision = fit$result$spec$revision,
    regression_id = fit$id,
    fit_id = fit$result$id,
    choice = plan$choice
  )
}

evidence_check_row <- function(r, scope) {
  if (
    !is.list(r) ||
      !is.list(r$scope) ||
      !setequal(names(r$scope), names(scope)) ||
      !identical(json_data(r$scope[names(scope)]), json_data(scope))
  ) {
    abort_suppose(
      "The report belongs to another claim, model or review.",
      "stale"
    )
  }
  if (
    !identical(r$source, "synthetic:coating-lab") ||
      !identical(r$origin, "manual") ||
      !identical(r$protocol, "Synthetic coating strength / 1") ||
      !identical(r$metric, "strength") ||
      !identical(r$unit, "kPa")
  ) {
    abort_suppose(
      "Only the synthetic manual strength table in kPa is eligible. Refuse predictions and simulator output.",
      "source"
    )
  }
  check_text(r$status, "result status")
  if (
    !r$status %in% c("observed", "missing") ||
      !is.null(r$lower_bound) ||
      !is.null(r$upper_bound)
  ) {
    limit <- if (is.numeric(r$upper_bound) && length(r$upper_bound) == 1) {
      paste("Upper bound", r$upper_bound, "kPa.")
    } else {
      ""
    }
    abort_suppose(
      "Cannot preserve {r$status} in a numeric import. {limit} Nothing attached. Keep this report and preview an eligible selection separately.",
      "lossy"
    )
  }
  if (r$status == "observed") {
    check_number(r$value, "strength")
  } else if (!is.null(r$value)) {
    abort_suppose("A missing result cannot contain a value.", "lossy")
  }
  for (field in c(
    "attempt_id",
    "experiment_id",
    "preparation",
    "specimen",
    "measurement_id",
    "observation_id",
    "result_id",
    "processing_revision",
    "observed_at",
    "raw_sha256",
    "result_sha256"
  )) {
    check_text(r[[field]], field)
  }
  check_count(r$attempt_revision, "attempt revision")
  check_count(r$reading, "reading")
  if (
    !identical(
      r$measurement_id,
      paste(r$specimen, r$reading, r$metric, sep = "/")
    ) ||
      !identical(r$observation_id, paste0("obs-", r$result_id)) ||
      !identical(r$processing_revision, r$result_id) ||
      !grepl("^S[0-9]{2}$", r$specimen) ||
      !identical(r$preparation, sub("^S", "P", r$specimen)) ||
      !all(grepl("^[a-f0-9]{64}$", c(r$raw_sha256, r$result_sha256)))
  ) {
    abort_suppose(
      "Unverified specimen, acquisition or result reference.",
      "reference"
    )
  }
  if (!is.null(r$supersedes)) {
    check_text(r$supersedes, "previous result")
    check_text(r$explanation, "correction reason")
  }
  settings <- list(
    list(name = "temperature", unit = "degC", value = 140),
    list(name = "duration", unit = "minutes", value = 60)
  )
  if (
    !identical(json_data(r$planned), json_data(settings)) ||
      !identical(json_data(r$actual), json_data(settings))
  ) {
    abort_suppose(
      "Actual or planned settings differ or are unavailable. Review the report before reassessment. No planned value was substituted.",
      "settings"
    )
  }
  u <- r$uncertainty
  if (!is.null(u)) {
    check_number(u$standard, "standard uncertainty", lower = 0)
    check_text(u$method, "uncertainty method")
    check_text(u$assumptions, "uncertainty assumptions")
    if (!identical(u$unit, r$unit)) {
      abort_suppose("Uncertainty units do not match.", "units")
    }
  }
}

# Specimen numbers and reading numbers restart in each experiment.
measurement_key <- function(row) {
  list(row$experiment_id, row$measurement_id)
}

# Resolve every correction against the one active version, including on reopen.
evidence_extend <- function(history, rows, scope) {
  # Refuse a lossy table as a whole, even when an earlier row is a retry.
  for (r in rows) {
    evidence_check_row(r, scope)
  }
  for (r in rows) {
    key <- measurement_key(r)
    for (old in history) {
      if (
        identical(old$result_id, r$result_id) ||
          ((identical(old$attempt_id, r$attempt_id) ||
            identical(old$raw_sha256, r$raw_sha256)) &&
            !identical(measurement_key(old), key)) ||
          (identical(old$scope$review_id, scope$review_id) &&
            !identical(old$experiment_id, r$experiment_id))
      ) {
        abort_suppose(
          "Conflicting result, acquisition or experiment. Check the original report.",
          "duplicate"
        )
      }
    }
    same <- Filter(function(a) identical(measurement_key(a), key), history)
    prior <- if (length(same)) utils::tail(same, 1)[[1]]
    fixed <- c(
      "scope",
      "experiment_id",
      "attempt_id",
      "attempt_revision",
      "raw_sha256",
      "preparation",
      "specimen",
      "observed_at"
    )
    if (
      !identical(r$supersedes, prior$result_id) ||
        (length(same) &&
          !identical(json_data(prior[fixed]), json_data(r[fixed])))
    ) {
      abort_suppose(
        "A correction must replace the active result for the same measurement.",
        "stale"
      )
    }
    history <- c(history, list(r))
  }
  history
}

evidence_import <- function(rows, author, role, exposure) {
  if (identical(role, "assessment")) {
    abort_suppose(
      "This design review froze no prediction or rule. Use the frozen regression test for prospective assessment.",
      "exposure"
    )
  }
  get <- function(field) vapply(rows, `[[`, "", field)
  values <- vapply(rows, function(r) r$value %||% NA_real_, numeric(1))
  import_observations(
    data.frame(
      observation_id = get("observation_id"),
      condition = "140",
      outcome = values,
      batch = get("preparation"),
      specimen = get("specimen"),
      observed_at = get("observed_at")
    ),
    source = rows[[1]]$source,
    protocol = rows[[1]]$protocol,
    author = author,
    units = "kPa",
    target_units = "MPa",
    scale = 0.001,
    role = role,
    exposure = exposure
  )
}

evidence_rows <- function(x) {
  unlist(
    lapply(x$review_evidence, function(e) evidence_packet(e$packet)),
    recursive = FALSE
  )
}

active_readings <- function(rows) {
  rows[!duplicated(lapply(rows, measurement_key), fromLast = TRUE)]
}

validate_review_evidence <- function(x) {
  if (is.null(x$review_evidence)) {
    return(invisible(x))
  }
  if (x$schema_version < 20 || !is.list(x$review_evidence)) {
    abort_suppose("Invalid review evidence.", "record")
  }
  history <- list()
  for (e in x$review_evidence) {
    check_seal(e, "suppose_review_evidence")
    a <- e$attachment
    check_seal(a, "suppose_evidence")
    check_text(a$reason, "attachment reason")
    scope <- evidence_review(x, e$review_id, current = FALSE)
    rows <- evidence_packet(e$packet)
    history <- evidence_extend(history, rows, scope)
    d <- a$data
    expected <- evidence_import(rows, d$author, d$role, d$exposure)
    check_seal(d, "suppose_observations")
    check_text(d$created_at, "import time")
    check_text(a$created_at, "attachment time")
    comparable <- function(data) {
      data$created_at <- data$id <- NULL
      json_data(data)
    }
    if (
      !identical(a$claim_id, scope$claim_id) ||
        a$revision != scope$claim_revision ||
        !identical(
          a$prior_id,
          x$revisions[[scope$claim_revision]]$candidate$id
        ) ||
        !identical(comparable(d), comparable(expected))
    ) {
      abort_suppose(
        "The attachment disagrees with its claim or saved report.",
        "integrity"
      )
    }
  }
  invisible(x)
}

#' Review incoming evidence for the synthetic coating decision
#'
#' Preview one ordered coating-evidence/1 snapshot from the synthetic registry
#' example. Use trusted local input only. Content checks establish consistency,
#' not identity or permission. No change is made by previewing. Attachments stay
#' separate from fitting inputs so repeats and obsolete versions cannot silently
#' be used as independent observations. The decision is historical after import.
#' Reassess separately. For frozen tests use [record_regression_test_data()].
#'
#' @param x Record containing the reviewed six-preparation cooler choice.
#' @param packet A named list read with `jsonlite::read_json()`.
#' @param author,reason Reviewer and reason for attaching the measurements.
#' @param role,exposure Intended use and prior exposure as in [import_observations()].
#' @param preview Result from `preview_review_evidence()`.
#' @param reviewed Explicit approval after inspecting this preview.
#' @return A preview with current readings and proposed observations, or the
#'   updated record from `attach_review_evidence()`. An exact retry is a no-op.
#' @export
preview_review_evidence <- function(
  x,
  packet,
  author,
  reason,
  role = "exploration",
  exposure = "unknown"
) {
  validate_record(x)
  rows <- evidence_packet(packet)
  id <- rows[[1]]$scope$review_id
  check_text(id, "review ID")
  scope <- evidence_review(x, id)
  history <- evidence_rows(x)
  retry <- any(vapply(
    x$review_evidence,
    function(e) identical(e$packet$snapshot_id, packet$snapshot_id),
    logical(1)
  ))
  if (!retry) {
    history <- evidence_extend(history, rows, scope)
  }
  check_text(reason, "reason")
  data <- evidence_import(rows, author, role, exposure)
  seal(
    list(
      basis = proposal_basis_id(x),
      review_id = id,
      packet = packet,
      reason = reason,
      data = data,
      retry = retry,
      active = active_readings(Filter(
        function(r) identical(r$scope$review_id, id),
        history
      ))
    ),
    "suppose_review_preview"
  )
}

#' @rdname preview_review_evidence
#' @export
attach_review_evidence <- function(x, preview, reviewed = FALSE) {
  check_seal(preview, "suppose_review_preview")
  if (!isTRUE(reviewed)) {
    abort_suppose("Review the measurements before attaching.", "review")
  }
  if (!identical(preview$basis, proposal_basis_id(x))) {
    abort_suppose("The record changed. Preview the evidence again.", "stale")
  }
  if (preview$retry) {
    return(x)
  }
  # Let the standard recorder enforce claim, units and provenance. Keep its
  # sealed attachment with the snapshot, outside automatic fitting inputs.
  recorded <- record_observations(x, preview$data, preview$reason)
  entry <- seal(
    list(
      review_id = preview$review_id,
      packet = preview$packet,
      attachment = utils::tail(recorded$observations, 1)[[1]]
    ),
    "suppose_review_evidence"
  )
  x$review_evidence <- c(x$review_evidence, list(entry))
  x$schema_version <- max(x$schema_version, 20L)
  validate_record(x)
  x
}
