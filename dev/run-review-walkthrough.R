# Single-user, synthetic loopback demo. Without a test planner it stays local.
pkgload::load_all(quiet = TRUE)
args <- commandArgs(trailingOnly = TRUE)
record <- if (length(args)) {
  read_record(args[[1]])
} else {
  suppose_worked_example("regression", seed = 1)
}
provider <- NULL
if (nzchar(Sys.getenv("REVIEW_TEST_PORT"))) {
  provider <- function(session) {
    list(
      endpoint = sprintf(
        "http://127.0.0.1:%d/api/v1/",
        as.integer(Sys.getenv("REVIEW_TEST_PORT"))
      ),
      campaign_id = Sys.getenv("REVIEW_TEST_CAMPAIGN"),
      api_key = Sys.getenv("REVIEW_TEST_KEY")
    )
  }
}
shiny::runApp(
  suppose_app(record, planner = provider),
  port = httpuv::randomPort(),
  host = "127.0.0.1",
  launch.browser = FALSE
)
