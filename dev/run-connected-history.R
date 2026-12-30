# Host for the disposable, single-member browser test only.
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
shiny::runApp(
  suppose_app(record_path, planner = planner),
  port = httpuv::randomPort(),
  host = "127.0.0.1",
  launch.browser = FALSE
)
