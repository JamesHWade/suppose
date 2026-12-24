# A file in a working folder, written the way the assistant is told to.
artifact_file <- function(folder, x, path = "made.json") {
  target <- file.path(folder, path)
  if (is.character(x)) {
    writeLines(x, target)
  } else {
    jsonlite::write_json(x, target, digits = NA, null = "null", na = "null")
  }
  path
}

# What chat stages for a file, without going through chat.
fixture_artifact <- function(kind, ...) {
  utils::modifyList(
    list(
      kind = kind,
      path = ".suppose/console/results-1/made.json",
      bytes = 120L,
      sha256 = strrep("0f", 32),
      session_id = NULL,
      execution_id = NULL
    ),
    list(...)
  )
}
