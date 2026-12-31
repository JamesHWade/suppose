# Offline, single-attempt profile of measure-service's decision-history.json.
# Read only the selected files. Never resolve paths or URLs in their contents.
decision_file <- function(path) {
  stopifnot(rlang::is_string(path), file.exists(path))
  bytes <- readBin(path, "raw", n = 128001L)
  stopifnot(length(bytes) <= 128000L)
  text <- rawToChar(bytes)
  stopifnot(
    validUTF8(text),
    !grepl("\\u0000", text, fixed = TRUE),
    jsonlite::validate(text)
  )
  jsonlite::parse_json(text, simplifyVector = FALSE)
}

# The service hashes compact UTF-8 JSON with sorted object keys. Keep arrays
# in planner order and preserve the distinction between 0, 0.0 and null.
decision_bytes <- function(decision) {
  ordered <- function(x) {
    if (!is.list(x)) {
      return(x)
    }
    if (!is.null(names(x))) {
      x <- x[order(names(x), method = "radix")]
    }
    lapply(x, ordered)
  }
  value <- ordered(decision)
  json <- jsonlite::toJSON(
    value,
    auto_unbox = TRUE,
    null = "null",
    digits = NA,
    always_decimal = TRUE
  )
  # jsonlite escapes closing HTML tags. The service leaves slashes alone.
  json <- gsub("<\\/", "</", json, fixed = TRUE)
  stopifnot(
    nchar(json, type = "bytes") <= 64000L,
    identical(jsonlite::parse_json(json), value)
  )
  as.character(json)
}

decision_digest <- function(decision) {
  evidence_hash(decision_bytes(decision))
}

# Reject duplicate keys, partial names and JSON objects masquerading as arrays.
decision_fields <- function(x, fields) {
  stopifnot(is.list(x), !anyDuplicated(names(x)), setequal(names(x), fields))
}

decision_id <- function(x, max_chars = 256L) {
  check_text(x, "identifier")
  stopifnot(nchar(x) <= max_chars)
}

decision_sha <- function(x) {
  stopifnot(rlang::is_string(x), nchar(x) == 64L, !grepl("[^a-f0-9]", x))
}

decision_revision <- function(x) {
  stopifnot(is.integer(x), length(x) == 1L, x > 0L)
}

decision_single <- function(x) {
  stopifnot(is.list(x), is.null(names(x)), length(x) == 1L)
  x[[1]]
}

decision_snapshot <- function(x) {
  decision_fields(
    x,
    c("snapshot_id", "snapshot_sha256", "contract_id", "members")
  )
  decision_id(x$snapshot_id, 100L)
  decision_id(x$contract_id, 100L)
  decision_sha(x$snapshot_sha256)
  m <- decision_single(x$members)
  decision_fields(
    m,
    c(
      "observation_id",
      "attempt_id",
      "attempt_revision",
      "input_sha256",
      "evidence_sha256",
      "assessment_sha256"
    )
  )
  decision_id(m$observation_id, 100L)
  decision_id(m$attempt_id, 100L)
  decision_revision(m$attempt_revision)
  decision_sha(m$input_sha256)
  decision_sha(m$evidence_sha256)
  decision_sha(m$assessment_sha256)
  m
}

decision_duration <- function(conditions) {
  stopifnot(is.list(conditions), is.null(names(conditions)))
  durations <- Filter(
    function(x) {
      is.list(x) && identical(x[["name"]], "acquisition_duration")
    },
    conditions
  )
  duration <- decision_single(durations)
  decision_fields(duration, c("name", "unit", "value"))
  stopifnot(identical(duration$unit, "min"))
  check_number(duration$value, "duration", lower = 0)
  duration$value
}

decision_acceptance <- c(
  accepted = "Accepted",
  unknown = "Unknown",
  not_accepted = "Not accepted"
)

decision_reading <- function(result, resolution, acceptance) {
  decision_id(result)
  check_number(resolution, "resolution", lower = 0)
  stopifnot(
    rlang::is_string(acceptance),
    acceptance %in% names(decision_acceptance)
  )
}

check_decision_receipt <- function(receipt) {
  decision_fields(receipt, c("scope", "decision_sha256"))
  ids <- c("planner", "campaign_id", "action_id", "decision_id")
  revisions <- c("campaign_revision", "intent_revision", "decision_revision")
  decision_fields(receipt$scope, c(ids, revisions))
  for (key in ids) {
    decision_id(receipt$scope[[key]])
  }
  for (key in revisions) {
    decision_revision(receipt$scope[[key]])
  }
  decision_sha(receipt$decision_sha256)
}

check_history_decision <- function(d, receipt, sha) {
  check_decision_receipt(receipt)
  decision_fields(
    d,
    c(
      "version",
      "scope",
      "policy",
      "origin",
      "evidence",
      "inputs",
      "alternatives",
      "choice",
      "reason",
      "remaining_min"
    )
  )
  stopifnot(
    identical(d$version, "measurement-decision/2"),
    identical(d$origin, "simulator_latent")
  )
  decision_fields(d$scope, names(receipt$scope))
  stopifnot(
    identical(d$scope, receipt$scope[names(d$scope)]),
    identical(sha, receipt$decision_sha256)
  )

  decision_id(d$policy)
  decision_id(d$reason, 2000L)
  decision_id(d$choice)
  options <- d$alternatives
  stopifnot(
    is.list(options),
    is.null(names(options)),
    length(options) <= 100L,
    !anyDuplicated(options),
    d$choice %in% options
  )
  for (option in options) {
    decision_id(option)
  }
  if (!is.null(d$remaining_min)) {
    check_number(d$remaining_min, "remaining_min", lower = 0)
  }
  member <- decision_snapshot(d$evidence)
  input <- decision_single(d$inputs)
  decision_fields(
    input,
    c(
      "observation_id",
      "experiment_id",
      "experiment_input_sha256",
      "attempt_input_sha256"
    )
  )
  decision_id(input$experiment_id)
  decision_sha(input$experiment_input_sha256)
  decision_sha(input$attempt_input_sha256)
  stopifnot(
    identical(input$observation_id, member$observation_id),
    identical(decision_digest(d), sha)
  )
}

# Freeze the parsed pair for this view. Only the decision (including the
# original references) is covered by the receipt. Check the later part separately.
decision_report_reader <- function(report_path, receipt_path) {
  decision_report_parts(decision_file(report_path), decision_file(receipt_path))
}

decision_report_parts <- function(report, receipt) {
  fields <- c(
    "decision",
    "decision_sha256",
    "original_acceptance",
    "original_resolution_b",
    "original_result",
    "intended",
    "actual"
  )
  original <- report[names(report) %in% fields]
  decision_fields(original, fields)
  check_history_decision(original$decision, receipt, original$decision_sha256)
  decision_reading(
    original$original_result,
    original$original_resolution_b,
    original$original_acceptance
  )
  decision_duration(original$intended)
  decision_duration(original$actual)
  correction <- report[!names(report) %in% fields]
  function(part) switch(part, original = original, correction = correction)
}

check_history_correction <- function(old, new) {
  decision_fields(
    new,
    c(
      "correction",
      "corrected_acceptance",
      "corrected_result",
      "corrected_resolution_b",
      "supersedes_result"
    )
  )
  decision_reading(
    new$corrected_result,
    new$corrected_resolution_b,
    new$corrected_acceptance
  )
  before <- old$decision$evidence
  after <- new$correction
  member <- before$members[[1]]
  replacement <- decision_snapshot(after)
  stopifnot(
    identical(before$contract_id, after$contract_id),
    identical(member$attempt_id, replacement$attempt_id),
    identical(member$attempt_revision, replacement$attempt_revision),
    identical(old$original_result, new$supersedes_result),
    !identical(old$original_result, new$corrected_result),
    !identical(before$snapshot_id, after$snapshot_id),
    !identical(before$snapshot_sha256, after$snapshot_sha256),
    !identical(member$observation_id, replacement$observation_id),
    !identical(member$input_sha256, replacement$input_sha256),
    !identical(member$evidence_sha256, replacement$evidence_sha256)
  )
  new
}
