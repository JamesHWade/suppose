test_that("the first view needs only the decision, even if the correction is lost", {
  log <- new.env(parent = emptyenv())
  log$calls <- character()
  read <- function(part) {
    log$calls <- c(log$calls, part)
    if (part == "correction") {
      stop("private path")
    }
    decision_example_read(part)
  }
  first <- decision_history_view("original", read)
  expect_identical(log$calls, "original")
  expect_null(first$correction)
  expect_identical(first$original$decision$origin, "simulator_latent")
  expect_identical(first$original$decision$choice, "review_evidence")
  compare <- decision_history_view("compare", read)
  expect_identical(compare$original, first$original)
  expect_null(compare$correction)
  expect_match(compare$error, "correction could not be verified")
  lost <- decision_history_view("compare", function(part) stop("secret"))
  expect_null(lost$original)
  expect_null(lost$correction)
  expect_match(lost$error, "original decision could not be verified")
})

test_that("a replacement must identify the same attempt and superseded result", {
  cases <- list(
    \(x) {
      x$correction$members <- list()
      x
    },
    \(x) {
      x$correction$contract_id <- "wrong"
      x
    },
    \(x) {
      x$correction$members[[1]]$attempt_id <- "wrong"
      x
    },
    \(x) {
      x$correction$members[[1]]$attempt_revision <- 2L
      x
    },
    \(x) {
      x$supersedes_result <- NULL
      x
    },
    \(x) {
      x$correction$snapshot_id <- NULL
      x
    },
    \(x) {
      x$corrected_result <- x$supersedes_result
      x
    }
  )
  for (change in cases) {
    view <- decision_history_view("compare", function(part) {
      data <- decision_example_read(part)
      if (part == "correction") change(data) else data
    })
    expect_type(view$error, "character")
    expect_null(view$correction)
    expect_identical(view$original, decision_example_read("original"))
  }
})

test_that("reopening a case restores the original and retry reads only on request", {
  skip_if_not_installed("shiny")
  log <- new.env(parent = emptyenv())
  log$calls <- character()
  read <- function(part) {
    log$calls <- c(log$calls, part)
    if (part == "correction" && sum(log$calls == part) == 1L) {
      stop("hidden details")
    }
    decision_example_read(part)
  }
  shiny::testServer(decision_history_server, args = list(read = read), {
    expect_match(output$case$html, "No decision to inspect")
    expect_length(log$calls, 0)
    session$setInputs(example = 1)
    expect_match(output$case$html, "Review the evidence")
    expect_false(grepl("After correction", output$case$html))
    session$setInputs(compare = 1)
    expect_match(output$case$html, "Try reading again")
    expect_false(grepl("hidden details", output$case$html))
    expect_identical(log$calls, c("original", "original", "correction"))
    session$setInputs(retry = 1)
    expect_match(output$case$html, "After correction")
    expect_match(output$case$html, "Not accepted")
    expect_identical(view()$correction$corrected_resolution_b, 0)
    expect_identical(view()$original$original_resolution_b, 1.6)
    session$setInputs(collapsed = TRUE)
    expect_false(grepl("After correction", output$case$html))
    session$setInputs(close = 1)
    expect_match(output$case$html, "No decision to inspect")
  })
})

test_that("plan, actual duration and historical resources stay distinct", {
  skip_if_not_installed("shiny")
  old <- decision_example_read("original")
  expect_identical(old$intended[[1]]$unit, "min")
  expect_identical(old$actual[[1]]$unit, "min")
  html <- as.character(decision_history_timing(old, example = TRUE))
  expect_match(html, "8 minutes planned .* 9 minutes simulated")
  expect_match(
    html,
    "met the 10-minute limit and missed the 5-minute preference"
  )
  expect_match(html, "12 minutes left at the decision")
  expect_match(html, "Spend unverified")
  expect_false(grepl("<button", html))
})
