# Construct the only successor that could match the review. The service
# supplies the current campaign and intent revisions. The planner checks
# both again when recording. Keep the returned bytes untouched for that call.
check_reassessment <- function(reply, result, choice, reason) {
  decision_fields(reply, c("version", "decision_json", "decision_sha256"))
  bytes <- reply$decision_json
  stopifnot(
    identical(reply$version, "measurement-decision-draft/1"),
    rlang::is_string(bytes),
    nchar(bytes, type = "bytes") <= 64000L,
    identical(result$status, "verified")
  )
  draft <- jsonlite::parse_json(bytes, simplifyVector = FALSE)
  expected <- result$original$decision
  for (field in c("campaign_revision", "intent_revision")) {
    revision <- draft$scope[[field]]
    decision_revision(revision)
    stopifnot(revision >= expected$scope[[field]])
    expected$scope[[field]] <- revision
  }
  expected$scope$decision_revision <- expected$scope$decision_revision + 1L
  expected$choice <- choice
  expected$reason <- reason
  expected["remaining_min"] <- list(NULL)
  expected$evidence <- result$correction$correction
  member <- expected$evidence$members[[1]]
  expected$inputs[[1]]$observation_id <- member$observation_id
  stopifnot(identical(bytes, decision_bytes(expected)))
  receipt <- list(
    scope = expected$scope,
    decision_sha256 = reply$decision_sha256
  )
  check_history_decision(draft, receipt, reply$decision_sha256)
  list(decision = draft, receipt = receipt, bytes = bytes)
}

# A positive response must identify exactly the decision that was previewed.
# A timeout or an unreadable response after submission leaves the outcome open.
recorded_status <- function(reply, expected, retained) {
  decision_fields(reply, c("version", "status", "receipt"))
  stopifnot(
    identical(reply$version, "measurement-decision-recorded/1"),
    rlang::is_string(reply$status)
  )
  if (reply$status %in% c("conflict", "unknown")) {
    stopifnot(is.null(reply$receipt))
    return(reply$status)
  }
  stopifnot(reply$status %in% c("recorded", "already_recorded"))
  receipt <- reply$receipt
  check_decision_receipt(receipt)
  stopifnot(
    identical(receipt$scope[names(expected$scope)], expected$scope),
    identical(receipt$decision_sha256, expected$decision_sha256)
  )
  retained$pins <- history_pin(
    retained$pins,
    receipt,
    expected$scope$campaign_id
  )
  reply$status
}

history_recording <- function(state, connection, exchange, retained, load) {
  preview <- shiny::reactiveVal(NULL)
  cancel <- function() preview(NULL)
  act <- function(a) {
    force(a)
    view <- state()
    pending <- preview()
    # Consume the confirmation before any I/O. A second click cannot submit it.
    cancel()
    if (!isTRUE(view$can_record)) {
      return(NULL)
    }
    if (a$action == "cancel-decision") {
      return("")
    }
    confirm <- identical(a$action, "record-decision")
    if (confirm) {
      if (is.null(pending) || !identical(a$key, pending$key)) {
        return(NULL)
      }
      if (
        !identical(a$choice, pending$decision$choice) ||
          !identical(a$reason, pending$decision$reason)
      ) {
        return("Your decision changed. Preview it again before recording.")
      }
    } else {
      if (
        !identical(a$action, "preview-decision") || !identical(a$key, view$key)
      ) {
        return(NULL)
      }
      if (
        !rlang::is_string(a$choice) ||
          !a$choice %in% view$result$original$decision$alternatives ||
          !rlang::is_string(a$reason) ||
          !nzchar(trimws(a$reason)) ||
          nchar(a$reason) > 2000L
      ) {
        return("Choose an option and give a reason of up to 2,000 characters.")
      }
    }

    config <- tryCatch(connection(), error = function(e) NULL)
    if (
      !is.list(config) ||
        !identical(config$binding, view$binding) ||
        !identical(config$history[["allow_record"]], TRUE)
    ) {
      state(list(status = "unavailable"))
      return("The connection or recording permission changed. Reopen History.")
    }
    request <- if (confirm) {
      list(
        op = "record",
        campaign_id = config$campaign_id,
        decision_json = pending$bytes,
        decision_sha256 = pending$receipt$decision_sha256
      )
    } else {
      list(
        op = "prepare",
        campaign_id = config$campaign_id,
        receipt = view$result$receipt,
        choice = a$choice,
        reason = a$reason
      )
    }
    reply <- tryCatch(exchange(config, request), error = function(e) NULL)
    if (
      is.list(reply) &&
        identical(names(reply), "error") &&
        rlang::is_string(reply$error) &&
        reply$error %in% c("mismatch", "unavailable")
    ) {
      state(list(status = reply$error))
      return(
        if (reply$error == "mismatch") {
          "The decision or evidence no longer matches. Check History before trying again."
        } else {
          "Recording is unavailable. Only the campaign owner can record a decision."
        }
      )
    }
    if (!confirm) {
      draft <- tryCatch(
        check_reassessment(reply, view$result, a$choice, a$reason),
        error = function(e) NULL
      )
      if (is.null(draft)) {
        state(list(status = if (is.null(reply)) "unavailable" else "mismatch"))
        return("The preview could not be verified. No decision was submitted.")
      }
      retained$generation <- retained$generation + 1L
      draft$key <- as.character(retained$generation)
      preview(draft)
      return("")
    }

    status <- tryCatch(
      recorded_status(reply, pending$receipt, retained),
      error = function(e) "unknown"
    )
    if (status == "unknown") {
      state(list(status = "unknown"))
      return(
        "We could not confirm whether the decision was recorded. Check History before trying again."
      )
    }
    load()
    switch(
      status,
      recorded = "Decision recorded. Campaign members can read the new revision.",
      already_recorded = "This decision was already recorded. No duplicate was added.",
      conflict = "The campaign or decision changed first. Your choice was not recorded. Check the latest History."
    )
  }
  list(preview = preview, cancel = cancel, act = act)
}
