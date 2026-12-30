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

test_that("only the linked study can select a verified revision after restart", {
  x <- linked_study()
  before <- json_data(x$record)
  shiny::isolate({
    for (restart in 1:2) {
      h <- x$reader()
      h$load()
      expect_identical(h$state()$status, "index")
      preview <- as.character(history_workspace(h$state(), identity, FALSE))
      expect_match(preview, "Review the evidence")
      expect_false(grepl(
        "Original choice|<table|fileInput|private-key",
        preview
      ))
      h$load("select-history", "1", h$state()$key)
      expect_identical(h$state()$status, "live")
      expect_identical(
        tail(x$requests, 1)[[1]],
        list(
          op = "read",
          campaign_id = x$config$campaign_id,
          receipt = x$receipt
        )
      )
      result <- h$state()$result
      expect_identical(result$missing, "C")
      expect_identical(result$corrected, "C")
      expect_match(history_assessment(result), "Reassess")
      expect_identical(json_data(x$record), before)
    }
    h$load()
    x$record <- elicitation_record(
      claim("Different claim", "Scientist"),
      "Study"
    )
    h$load("select-history", "1", h$state()$key)
    expect_identical(h$state(), list(status = "mismatch"))
    h$load()
    expect_identical(h$state(), list(status = "mismatch"))
    expect_length(x$requests, 5)
  })
})

test_that("errors clear the live view and never substitute the bundled example", {
  x <- linked_study()
  h <- x$reader()
  shiny::isolate({
    h$load()
    h$load("select-history", "1", h$state()$key)
    expect_identical(h$state()$status, "live")
    x$response <- list(error = "unavailable")
    expect_error(h$download(), class = "shiny.silent.error")
    expect_identical(h$state(), list(status = "unavailable"))
    x$index <- list(error = "mismatch")
    h$load()
    expect_identical(h$state(), list(status = "mismatch"))
    x$config <- NULL
    h$load()
    expect_identical(h$state(), list(status = "offline"))
    for (status in c("offline", "index", "mismatch", "unavailable")) {
      html <- as.character(history_workspace(
        list(status = status),
        identity,
        FALSE
      ))
      expect_false(grepl(
        "B resolution|Review the evidence|minutes left|private-key",
        html
      ))
      expect_match(
        html,
        switch(
          status,
          index = "No decisions",
          mismatch = "mismatch",
          offline = "Offline",
          unavailable = "Access denied"
        )
      )
    }
  })
})

test_that("conflicting pins, pages, previews and exact reads fail closed", {
  x <- linked_study()
  h <- x$reader()
  index <- x$index
  shiny::isolate({
    x$index$campaign_id <- "another"
    h$load()
    expect_identical(h$state()$status, "mismatch")
    x$index <- index
    x$index$items[[1]]$receipt$scope$action_id <- "another"
    h$load()
    expect_identical(h$state()$status, "mismatch")
    x$index <- index
    x$index$items[[1]]$reason <- "Different preview"
    h$load()
    h$load("select-history", "1", h$state()$key)
    expect_identical(h$state(), list(status = "mismatch"))
    x$index <- index
    h$load()
    old <- h$state()$key
    h$load()
    h$load("select-history", "1", old)
    expect_identical(h$state(), list(status = "mismatch"))
    h$load()
    x$response$report$decision$remaining_min <- 99L
    h$load("select-history", "1", h$state()$key)
    expect_identical(h$state(), list(status = "mismatch"))
    x$config$history$receipts <- list()
    x$index$items[[1]]$receipt$decision_sha256 <- strrep("f", 64)
    h$load()
    expect_identical(h$state(), list(status = "mismatch"))
  })
})

test_that("only the service can supply a cursor or another decision", {
  x <- linked_study()
  x$index$next_cursor <- "opaque-token"
  h <- x$reader()
  shiny::isolate({
    h$load()
    expect_null(x$requests[[1]]$cursor)
    expect_false(grepl(
      "opaque-token",
      as.character(history_workspace(h$state(), identity, FALSE))
    ))
    x$index$items[[1]]$receipt$scope$decision_revision <- 2L
    x$index$items[[1]]$receipt$decision_sha256 <- strrep("a", 64)
    x$index$next_cursor <- "another-token"
    h$load("more-history", "browser value", h$state()$key)
    expect_length(h$state()$items, 2)
    expect_identical(x$requests[[2]]$cursor, "opaque-token")
    x$index$next_cursor <- "opaque-token"
    h$load("more-history", "", h$state()$key)
    expect_identical(h$state(), list(status = "mismatch"))
    x$index <- list(
      version = "measurement-decision-index/1",
      campaign_id = x$config$campaign_id,
      items = list(),
      next_cursor = NULL
    )
    h$load()
    expect_identical(h$state()$status, "index")
    expect_length(h$state()$items, 0)
  })
})

test_that("missing corrections and failed lineage preserve just the verified original", {
  x <- linked_study()
  response <- x$response
  response$report$supersedes_result <- "different"
  broken <- history_result(response, x$receipt)
  expect_identical(broken$status, "unavailable")
  expect_null(broken$correction)
  expect_null(broken$corrected)
  expect_match(history_assessment(broken), "could not be verified")
  response$report <- broken$original
  response$corrected_missing_analytes <- NULL
  for (status in c("unavailable", "none")) {
    response$correction_status <- status
    result <- history_result(response, x$receipt)
    expect_identical(result$original, broken$original)
    expect_null(result$correction)
    expect_identical(result$status, status)
  }
  x$response$report$corrected_resolution_b <- 1.6
  x$response$report$corrected_acceptance <- "unknown"
  x$response$corrected_missing_analytes <- list()
  result <- history_result(x$response, x$receipt)
  expect_match(history_assessment(result), "Reassess")
  x$response$original_missing_analytes <- list()
  expect_match(
    history_assessment(history_result(x$response, x$receipt)),
    "unchanged"
  )
})

test_that("one offline investigation reopens without access or a new evidence attachment", {
  x <- linked_study()
  result <- history_result(x$response, x$receipt)
  path <- withr::local_tempfile()
  write_offline_review(x$record, result, path)
  expect_false(grepl("private-key|127.0.0.1|/private/", readLines(path)))
  saved <- read_investigation(path)
  expect_identical(json_data(saved$record), json_data(x$record))
  expect_identical(saved$review$result, result)
  x$session$userData$suppose_planner <- NULL
  x$session$userData$offline_review <- saved$review
  shiny::isolate({
    h <- x$reader()
    h$load()
    expect_identical(h$state()$status, "saved")
    expect_length(x$requests, 0)
  })
  writeLines(sub("Check the separation", "Edited", readLines(path)), path)
  expect_error(read_investigation(path), class = "suppose_integrity")
})

test_that("the normal reopen control keeps an offline review out of the inquiry", {
  skip_if_not_installed("shinychat")
  x <- linked_study()
  path <- withr::local_tempfile()
  plain <- withr::local_tempfile()
  write_offline_review(x$record, history_result(x$response, x$receipt), path)
  write_record(x$record, plain)
  shiny::testServer(
    function(input, output, session) {
      inquiry <- inquiry_server(input, output, session)
    },
    {
      session$setInputs(reopen = list(datapath = path))
      before <- json_data(inquiry$record())
      session$setInputs(`study-history_open` = 1)
      html <- output[["study-history"]]$html
      expect_match(html, "Offline copy")
      expect_match(html, "After correction")
      expect_identical(json_data(inquiry$record()), before)
      expect_null(read_investigation(output$save)$review)
      session$setInputs(reopen = list(datapath = plain))
      session$setInputs(`study-history_open` = 2)
      expect_match(output[["study-history"]]$html, "no live history link")
      expect_false(grepl("After correction", output[["study-history"]]$html))
    }
  )
})
