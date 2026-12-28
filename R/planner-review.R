#' Prepare a reviewed design for an external planner
#'
#' Use a campaign ID, specification digest and current intent version from an
#' authorized planner read. The result contains the claim wording, alternatives,
#' settings, preferences, reviewer and rationale. Inspect these before sharing.
#' Only the chosen alternative is a request for consideration. No operation
#' here sends data, allocates resources or authorizes an experiment.
#'
#' @param x A record containing a reviewed research design.
#' @param plan_id ID of the review from [record_research_design()].
#' @param campaign_id Canonical lowercase UUID of the destination campaign.
#' @param spec_sha256 Lowercase SHA-256 of the planner's campaign specification.
#' @param base_intent_version Positive integer version of the campaign intent.
#' @param receipt A named list from an independently authorized planner read.
#'   Supply the `reviewed-design-receipt/2` object for the reviewed intent.
#'   Legacy version 1 receipts identify the incremented intent instead.
#' @return `planner_review()` returns a list with the exact UTF-8 string
#'   `review_json` and its `review_sha256`, or `NULL` for a choice of `none`.
#'   Retain those bytes. Reformatting the JSON changes its digest.
#'   `inspect_planner_receipt()` returns a matched receipt, including for a
#'   historical review. It checks consistency with the record and supplied
#'   destination. It cannot authenticate a planner or establish execution,
#'   evidence delivery or consumption.
#' @export
planner_review <- function(
  x,
  plan_id,
  campaign_id,
  spec_sha256,
  base_intent_version
) {
  validate_record(x)
  entry <- research_plan(x, plan_id)
  if (entry$choice == "none") {
    return(NULL)
  }
  research_current_model(x, research_regression(x, entry$design$regression_id))
  # Reconstruct the basis just before this review. The first review can
  # promote a schema 10 regression record to schema 11.
  n <- length(x$research_designs)
  if (!identical(x$research_designs[[n]]$id, plan_id)) {
    abort_suppose(
      "A newer design review exists. Review the current choice.",
      "stale"
    )
  }
  prior <- x
  prior$research_designs <- if (n > 1L) x$research_designs[-n]
  if (n == 1L && prior$schema_version == 11L) {
    prior$schema_version <- 10L
  }
  if (!identical(proposal_basis_id(prior), entry$design$basis_id)) {
    abort_suppose(
      "The record changed. Recompute the design and review it again.",
      "stale"
    )
  }
  review <- review_payload(
    x,
    entry,
    campaign_id,
    spec_sha256,
    base_intent_version
  )
  list(review_json = review$json, review_sha256 = review$digest)
}

review_payload <- function(
  x,
  entry,
  campaign_id,
  spec_sha256,
  base_intent_version
) {
  check_text(campaign_id, "campaign_id")
  check_text(spec_sha256, "spec_sha256")
  check_count(base_intent_version, "base_intent_version", upper = 2^31 - 1)
  if (
    !grepl("^[a-f0-9]{8}(-[a-f0-9]{4}){3}-[a-f0-9]{12}$", campaign_id) ||
      !grepl("^[a-f0-9]{64}$", spec_sha256)
  ) {
    abort_suppose(
      "Supply a campaign UUID and a lowercase SHA-256 specification digest."
    )
  }
  d <- entry$design
  spec <- research_regression(x, d$regression_id)$result$spec
  claim <- x$revisions[[spec$revision]]$claim
  candidates <- lapply(d$candidates, function(r) {
    r[c("candidate_id", "predictors", "repeats", "feasible", "cost", "benefit")]
  })
  payload <- list(
    version = "reviewed-design/1",
    campaign_id = campaign_id,
    spec_sha256 = spec_sha256,
    base_intent_version = base_intent_version,
    record_id = x$record_id,
    basis_id = d$basis_id,
    claim_id = claim$id,
    claim_revision = spec$revision,
    question = claim$wording,
    regression_id = d$regression_id,
    fit_id = d$fit_id,
    model = d$model,
    review_id = entry$id,
    design_id = d$id,
    purpose = d$purpose,
    contrast = d$target,
    predictor_units = d$predictor_units,
    outcome_unit = d$units,
    threshold = d$threshold,
    preference = d$preference,
    rationale = d$rationale,
    max_units = d$max_units,
    loss_unit = d$loss_units,
    candidates = candidates,
    recommended = as.list(unname(d$recommended)),
    choice = entry$choice,
    reviewer = entry$author,
    reason = entry$reason
  )
  json <- enc2utf8(as.character(jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    digits = NA
  )))
  if (nchar(json, type = "bytes") > 64000L) {
    abort_suppose("The reviewed design exceeds the 64,000-byte planner limit.")
  }
  list(
    json = json,
    digest = digest::digest(json, algo = "sha256", serialize = FALSE)
  )
}

#' @rdname planner_review
#' @export
inspect_planner_receipt <- function(
  x,
  plan_id,
  campaign_id,
  spec_sha256,
  base_intent_version,
  receipt
) {
  validate_record(x)
  entry <- research_plan(x, plan_id)
  if (entry$choice == "none") {
    abort_suppose(
      "A choice of none cannot have a planner receipt.",
      "reference"
    )
  }
  review <- review_payload(
    x,
    entry,
    campaign_id,
    spec_sha256,
    base_intent_version
  )
  legacy <- is.list(receipt) &&
    identical(receipt[["version"]], "reviewed-design-receipt/1")
  expected <- list(
    version = if (legacy) {
      "reviewed-design-receipt/1"
    } else {
      "reviewed-design-receipt/2"
    },
    operation = "link_review",
    campaign_id = campaign_id,
    spec_sha256 = spec_sha256,
    review_id = plan_id,
    review_sha256 = review$digest
  )
  if (
    !is.list(receipt) ||
      anyDuplicated(names(receipt)) ||
      !setequal(
        names(receipt),
        c(names(expected), "receipt_id", "intent_version", "campaign_version")
      ) ||
      !identical(receipt[names(expected)], expected)
  ) {
    abort_suppose(
      "The planner receipt does not match this review and campaign.",
      "reference"
    )
  }
  check_text(receipt$receipt_id, "receipt_id")
  check_count(receipt$intent_version, "intent_version", upper = 2^31 - 1)
  check_count(receipt$campaign_version, "campaign_version", upper = 2^53 - 1)
  if (
    receipt$intent_version !=
      as.numeric(base_intent_version) + as.integer(legacy)
  ) {
    abort_suppose("The receipt names a different intent version.", "reference")
  }
  receipt
}
