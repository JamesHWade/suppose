# One session per process for the disposable browser tests only.
pkgload::load_all(quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
record_path <- args[[1]]
planner <- NULL
if (args[[2]] != "offline") {
  if (!file.exists(record_path)) {
    record <- elicitation_record(
      claim("Does the separation resolve every analyte?", "Scientist"),
      "Separation study"
    )
    write_record(record, record_path)
    saveRDS(history_identity(record), paste0(record_path, ".link"))
  }
  link <- readRDS(paste0(record_path, ".link"))
  link$python <- Sys.getenv("MEASURE_HISTORY_PYTHON")
  link$data_dir <- Sys.getenv("MEASURE_MCP_DATA_DIR")
  link$allow_record <- args[[2]] %in%
    c("record", "viewer", "race", "lost", "reopen")
  link$receipts <- list(jsonlite::parse_json(Sys.getenv(
    "MEASURE_HISTORY_RECEIPT"
  )))
  planner <- function(session) {
    list(
      endpoint = Sys.getenv("MEASURE_BO_API_ROOT"),
      campaign_id = Sys.getenv("MEASURE_BO_CAMPAIGN_ID"),
      api_key = Sys.getenv("MEASURE_BO_API_KEY"),
      history = link
    )
  }
}
local({
  if (args[[2]] == "lost") {
    # Drop the reply only after the real command returns. No automatic retry.
    adapter <- history_exchange
    testthat::local_mocked_bindings(
      history_exchange = function(config, request) {
        reply <- adapter(config, request)
        if (request$op == "record") {
          message("Dropped reply: ", reply$status)
          stop("Simulated transport loss")
        }
        reply
      },
      .package = "suppose"
    )
  }
  shiny::runApp(
    suppose_app(record_path, planner = planner),
    port = httpuv::randomPort(),
    host = "127.0.0.1",
    launch.browser = FALSE
  )
})
