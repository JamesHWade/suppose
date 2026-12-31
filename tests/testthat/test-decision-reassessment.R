# Stub the two installed commands at their JSON request/reply boundary.
reassessment_case <- function(enabled = TRUE) {
  x <- linked_study()
  x$config$history$allow_record <- enabled
  old <- x$response$report
  d <- old$decision
  d$scope$decision_revision <- 2L
  d$scope$campaign_revision <- 5L
  d$scope$intent_revision <- 2L
  d$evidence <- old$correction
  d$inputs[[1]]$observation_id <- d$evidence$members[[1]]$observation_id
  d["remaining_min"] <- list(NULL)
  d$choice <- "revise_method"
  d$reason <- "B is zero. C still has no assignment."
  x$decision <- d
  x$prepare <- function() {
    list(
      version = "measurement-decision-draft/1",
      decision_json = decision_bytes(x$decision),
      decision_sha256 = decision_digest(x$decision)
    )
  }
  x$reply <- list(
    version = "measurement-decision-recorded/1",
    status = "recorded",
    receipt = list(scope = d$scope, decision_sha256 = decision_digest(d))
  )
  x$ops <- function() vapply(x$requests, function(r) r$op, "")
  h <- connected_history(
    x$session,
    function() x$record,
    function(config, request) {
      x$requests <- c(x$requests, list(request))
      switch(
        request$op,
        list = x$index,
        read = x$response,
        prepare = x$prepare(),
        record = if (is.null(x$reply)) {
          stop("private transport details")
        } else {
          x$reply
        }
      )
    }
  )
  x$open <- function() {
    h$load()
    h$load("select-history", "1", h$state()$key)
  }
  shiny::isolate(x$open())
  x$history <- h
  x$preview <- function(choice = d$choice, reason = d$reason) {
    h$recording$act(list(
      action = "preview-decision",
      key = h$state()$key,
      choice = choice,
      reason = reason,
      campaign_id = "ignored",
      receipt = list()
    ))
  }
  x$pending <- h$recording$preview
  x$confirm <- function(key = x$pending()$key, reason = d$reason) {
    h$recording$act(list(
      action = "record-decision",
      key = key,
      choice = d$choice,
      reason = reason,
      decision_json = "ignored",
      decision_sha256 = "ignored"
    ))
  }
  x
}

test_that("only an enabled live review of a verified correction offers a decision", {
  x <- reassessment_case(NULL)
  shiny::isolate({
    html <- function() {
      as.character(history_workspace(x$history$state(), identity, FALSE))
    }
    expect_false(grepl("Preview decision", html()))
    x$preview()
    expect_identical(x$ops(), c("list", "read"))
    x$config$history$allow_record <- TRUE
    x$open()
    expect_match(html(), "Preview decision")
    expect_false(grepl("selected=", html()))
    x$session$userData$offline_review <- list(
      identity = history_identity(x$record),
      result = x$history$state()$result
    )
    x$history$load("offline-review")
    expect_false(grepl("Preview decision", html()))
    x$response$correction_status <- "unavailable"
    x$open()
    expect_false(grepl("Preview decision", html()))
    x$preview()
    expect_false("prepare" %in% x$ops())
  })
})

test_that("the preview binds every field to this decision, its correction and the user's input", {
  x <- reassessment_case()
  shiny::isolate({
    notice <- x$preview("", "Reason")
    expect_match(notice, "Choose")
    notice <- x$preview("another")
    expect_match(notice, "Choose")
    notice <- x$preview(reason = "  ")
    expect_match(notice, "Choose")
    expect_identical(x$ops(), c("list", "read"))
    expect_identical(x$preview(), "")
    expect_identical(
      x$requests[[3]],
      list(
        op = "prepare",
        campaign_id = x$config$campaign_id,
        receipt = x$receipt,
        choice = x$decision$choice,
        reason = x$decision$reason
      )
    )
    html <- as.character(reassessment_preview(x$pending()))
    for (field in c(
      "Every member",
      x$config$campaign_id,
      "Decision revision 2",
      "Revise the method",
      x$decision$reason,
      x$decision$evidence$snapshot_id,
      x$decision$inputs[[1]]$experiment_input_sha256,
      "Remaining time is unknown"
    )) {
      expect_match(html, field, fixed = TRUE)
    }
    expect_false(grepl("private-key|decision_json|127.0.0.1", html))
    d <- x$decision
    # Each draft carries a valid digest for its own (incorrect) contents.
    bad <- rep(list(d), 15)
    bad[[1]]$scope$campaign_id <- "another"
    bad[[2]]$scope$campaign_revision <- 1L
    bad[[3]]$scope$decision_id <- "another"
    bad[[4]]$scope$action_id <- "another"
    bad[[5]]$scope$decision_revision <- 3L
    bad[[6]]$evidence <- x$response$report$decision$evidence
    bad[[7]]$evidence$members[[1]]$assessment_sha256 <- strrep("b", 64)
    bad[[8]]$inputs[[1]]$experiment_id <- "another"
    bad[[9]]$policy <- "another"
    bad[[10]]$origin <- "manual"
    bad[[11]]$alternatives <- rev(d$alternatives)
    bad[[12]]$reason <- "another"
    bad[[13]]$choice <- "accept_method"
    bad[[14]]$remaining_min <- 12L
    bad[[15]]$inputs[[1]]$observation_id <- "another"
    for (draft in bad) {
      x$decision <- draft
      x$open()
      notice <- x$preview()
      expect_match(notice, "could not be verified")
      expect_null(x$pending())
      expect_identical(x$history$state()$status, "mismatch")
    }
    x$decision <- d
    reply <- x$prepare()
    reply$decision_json <- paste0(reply$decision_json, " ")
    x$prepare <- function() reply
    x$open()
    notice <- x$preview()
    expect_match(notice, "could not be verified")
    reply$decision_json <- decision_bytes(d)
    reply$decision_sha256 <- strrep("f", 64)
    x$open()
    notice <- x$preview()
    expect_match(notice, "could not be verified")
    expect_false("record" %in% x$ops())
  })
})

test_that("the reason remains plain text and the exact draft stays on the server", {
  x <- reassessment_case()
  reason <- "<script>doNothing()</script>\n\u03b1 < 1"
  x$decision$reason <- reason
  shiny::isolate({
    x$preview(reason = reason)
    html <- as.character(reassessment_preview(x$pending()))
    expect_match(html, "&lt;script&gt;")
    expect_false(grepl("<script>", html))
    expect_identical(x$pending()$decision$reason, reason)
    x$history$clear()
    expect_null(x$pending())
  })
})

test_that("cancel, edits, changed permissions and stale confirmations cannot submit", {
  x <- reassessment_case()
  shiny::isolate({
    x$preview()
    first <- x$pending()$key
    x$history$recording$act(list(action = "cancel-decision"))
    x$confirm(first)
    expect_null(x$pending())
    x$preview()
    x$confirm(first)
    expect_null(x$pending())
    x$preview()
    notice <- x$confirm(reason = "Edited")
    expect_match(notice, "changed")
    x$preview()
    x$config$history$allow_record <- FALSE
    notice <- x$confirm()
    expect_match(notice, "permission")
    x$config$history$allow_record <- TRUE
    x$open()
    x$preview()
    x$config$api_key <- "another-session"
    notice <- x$confirm()
    expect_match(notice, "permission")
    x$open()
    x$preview()
    x$config$endpoint <- "http://127.0.0.1:9999/api/v1/"
    notice <- x$confirm()
    expect_match(notice, "permission")
    expect_false("record" %in% x$ops())
  })
})

test_that("one confirmation sends exactly the reviewed bytes and pins the new receipt", {
  x <- reassessment_case()
  original <- json_data(x$record)
  shiny::isolate({
    x$preview()
    key <- x$pending()$key
    notice <- x$confirm(key)
    expect_match(notice, "Decision recorded")
    expect_null(x$confirm(key))
    expect_identical(x$ops(), c("list", "read", "prepare", "record", "list"))
    expect_identical(
      x$requests[[4]],
      list(
        op = "record",
        campaign_id = x$config$campaign_id,
        decision_json = x$prepare()$decision_json,
        decision_sha256 = x$prepare()$decision_sha256
      )
    )
    expect_identical(json_data(x$record), original)
    x$open()
    expect_true(x$history$state()$has_successor)
    expect_false(x$history$state()$can_record)
    x$index$items[[1]]$receipt <- x$reply$receipt
    x$index$items[[1]]$receipt$decision_sha256 <- strrep("c", 64)
    x$history$load()
    expect_identical(x$history$state(), list(status = "mismatch"))
  })
})

test_that("a conflict reloads, a refusal clears, and a lost or mismatched reply never retries", {
  for (case in c(
    "already_recorded",
    "conflict",
    "unknown",
    "lost",
    "digest",
    "scope",
    "denied"
  )) {
    x <- reassessment_case()
    shiny::isolate({
      x$preview()
      key <- x$pending()$key
      if (case %in% c("conflict", "unknown", "already_recorded")) {
        x$reply$status <- case
      }
      if (case %in% c("conflict", "unknown")) {
        x$reply["receipt"] <- list(NULL)
      }
      if (case == "lost") {
        x$reply <- NULL
      }
      if (case == "digest") {
        x$reply$receipt$decision_sha256 <- strrep("a", 64)
      }
      if (case == "scope") {
        x$reply$receipt$scope$decision_revision <- 4L
      }
      if (case == "denied") {
        x$reply <- list(error = "unavailable")
      }
      notice <- x$confirm(key)
      expect_match(
        notice,
        switch(
          case,
          already_recorded = "already recorded",
          conflict = "changed first",
          denied = "owner",
          "Check History before trying again"
        )
      )
      x$confirm(key)
      expect_equal(sum(x$ops() == "record"), 1)
      expect_null(x$pending())
      reload <- case %in% c("already_recorded", "conflict")
      expect_identical(tail(x$ops(), 1), if (reload) "list" else "record")
    })
  }
})
