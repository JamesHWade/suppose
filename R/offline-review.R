# The sealed copy travels with the investigation, outside its evidence and
# conversation. Keep planner JSON types intact through Suppose's array codec.
write_offline_review <- function(record, result, path) {
  validate_record(record)
  report <- c(result$original, result$correction)
  duration <- function(x) {
    list(list(
      name = "acquisition_duration",
      unit = "min",
      value = decision_duration(x)
    ))
  }
  report$intended <- duration(report$intended)
  report$actual <- duration(report$actual)
  payload <- list(
    receipt = result$receipt,
    response = list(
      version = "measurement-history/1",
      report = report,
      original_missing_analytes = if (!is.null(result$missing)) {
        as.list(result$missing)
      },
      corrected_missing_analytes = if (!is.null(result$corrected)) {
        as.list(result$corrected)
      },
      correction_status = result$status
    )
  )
  review <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null",
    digits = NA,
    always_decimal = TRUE
  )
  bundle <- seal(
    list(record = record, review = as.character(review)),
    "suppose_investigation"
  )
  writeLines(json_data(bundle), path, useBytes = TRUE)
  read_investigation(path)
  invisible(path)
}

read_offline_review <- function(bundle) {
  check_seal(bundle, "suppose_investigation")
  tryCatch(
    {
      decision_fields(bundle, c("record", "review", "type", "id"))
      stopifnot(
        rlang::is_string(bundle$review),
        nchar(bundle$review, type = "bytes") <= 256000L
      )
      payload <- jsonlite::parse_json(bundle$review, simplifyVector = FALSE)
      decision_fields(payload, c("receipt", "response"))
      list(
        identity = history_identity(bundle$record),
        result = history_result(payload$response, payload$receipt)
      )
    },
    error = function(e) {
      abort_suppose("The saved decision could not be verified.", "integrity")
    }
  )
}
