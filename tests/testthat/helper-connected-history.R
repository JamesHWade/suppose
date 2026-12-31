linked_study <- function() {
  skip_if_not_installed("shiny")
  skip_if_not_installed("httr2")
  x <- new.env(parent = emptyenv())
  x$record <- elicitation_record(
    claim("Check the separation", "Scientist"),
    "Study"
  )
  campaign <- "12345678-4321-4321-4321-123456789abc"
  report <- c(
    decision_example_read("original"),
    decision_example_read("correction")
  )
  report$decision$scope$campaign_id <- campaign
  report$decision_sha256 <- decision_digest(report$decision)
  x$receipt <- list(
    scope = report$decision$scope,
    decision_sha256 = report$decision_sha256
  )
  x$config <- list(
    endpoint = "http://127.0.0.1:8888/api/v1/",
    campaign_id = campaign,
    api_key = "private-key",
    history = c(
      history_identity(x$record),
      list(
        python = "/private/python",
        data_dir = "/private/evidence",
        receipts = list(x$receipt)
      )
    )
  )
  x$index <- list(
    version = "measurement-decision-index/1",
    campaign_id = campaign,
    items = list(list(
      receipt = x$receipt,
      choice = report$decision$choice,
      reason = report$decision$reason
    )),
    next_cursor = NULL
  )
  x$response <- list(
    version = "measurement-history/1",
    report = report,
    correction_status = "verified",
    original_missing_analytes = list("C"),
    corrected_missing_analytes = list("C")
  )
  x$session <- list(userData = new.env(), rootScope = function() NULL)
  x$session$userData$suppose_planner <- function(session) x$config
  x$requests <- list()
  x$reader <- function() {
    connected_history(
      x$session,
      function() x$record,
      function(config, request) {
        x$requests <- c(x$requests, list(request))
        if (request$op == "list") x$index else x$response
      }
    )
  }
  x
}
