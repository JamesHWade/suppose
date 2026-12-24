# One execution as Console's journal describes it.
fixture_execution <- function(language = "r", ...) {
  execution <- list(
    schema_version = 2L,
    runtime = "mcp-console",
    runtime_version = "0.4.0",
    language = language,
    sandboxed = TRUE,
    code = switch(language, r = "1 + 1", python = "print(2)", sql = "select 2"),
    session_id = "console_1",
    execution_id = paste0("cell-", language),
    generation = 1L,
    fresh = TRUE,
    reset_reason = NULL,
    outcome = "finished",
    segments = list(
      list(type = "output", text = "before\n"),
      list(type = "plot", data = fixture_png()),
      list(type = "output", text = "after\n")
    )
  )
  changes <- list(...)
  execution[names(changes)] <- changes
  execution
}

# The signature of a PNG file, which is all that a record checks.
fixture_png <- function() {
  as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a))
}

fixture_deputy_execution <- function() {
  list(
    schema_version = 1L,
    code = "x <- 1",
    session_id = "r_1",
    execution_id = "e_1",
    generation = 2L,
    fresh = TRUE,
    reset_reason = "worker stopped",
    outcome = "complete",
    segments = list(list(type = "message", text = "hello"))
  )
}

keep_analysis <- function(x, execution, request_id = "request1") {
  record_analysis(x, execution, "Please check", "fixture", request_id)
}
