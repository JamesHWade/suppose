# Synthetic variant. Independent digests below come from measure_service.storage.sha256.
history_files <- function(env = parent.frame()) {
  report <- c(
    decision_example_read("original"),
    decision_example_read("correction")
  )
  report$decision$scope$decision_id <- "later-7"
  report$decision$scope$campaign_revision <- 4L
  report$decision$policy <- "check-drift/2"
  report$decision$reason <- "Review \u0394 <b>drift</b>."
  report$decision$choice <- "revise_method"
  report$decision$remaining_min <- 0L
  report$decision_sha256 <- "e87a5885b0305bfb58eb524860ac04c54c1111e19651916778f433a8616c68f8"
  report$original_resolution_b <- 0
  report$original_acceptance <- "not_accepted"
  report$corrected_resolution_b <- 2.3
  report$corrected_acceptance <- "accepted"
  report$intended[[1]]$value <- 7
  report$actual[[1]]$value <- 5
  report$actual <- c(
    list(list(name = "temperature", unit = "C", value = 30)),
    report$actual
  )
  receipt <- list(
    scope = rev(report$decision$scope),
    decision_sha256 = report$decision_sha256
  )
  path <- withr::local_tempfile(.local_envir = env)
  proof <- withr::local_tempfile(.local_envir = env)
  write <- function(data = report, locator = receipt) {
    for (pair in list(list(data, path), list(locator, proof))) {
      jsonlite::write_json(
        pair[[1]],
        pair[[2]],
        auto_unbox = TRUE,
        null = "null",
        always_decimal = TRUE
      )
    }
  }
  write()
  list(
    report = report,
    receipt = receipt,
    path = path,
    proof = proof,
    write = write,
    read = function() decision_report_reader(path, proof)
  )
}

test_that("the v2 digest agrees with the service for typed minutes and UTF-8", {
  d <- history_files()$report$decision
  expect_identical(
    decision_digest(rev(d)),
    "e87a5885b0305bfb58eb524860ac04c54c1111e19651916778f433a8616c68f8"
  )
  d$remaining_min <- 0
  expect_identical(
    decision_digest(d),
    "9288ffa463ded767cd31875c240428ebe69b24cf0a29a0a097183dc4921364f8"
  )
  d$remaining_min <- 1.25
  expect_identical(
    decision_digest(d),
    "e11e6e6f41d2dd5e302cd0e145284f6e03244bbc9d5962e26bf6e230af58754d"
  )
  d["remaining_min"] <- list(NULL)
  expect_identical(
    decision_digest(d),
    "e115128de210bac9bc28c468681de676206a62ce887a48f99f756f91c78ecc9a"
  )
})

test_that("local reports reopen at the original and use only reported facts", {
  skip_if_not_installed("shiny")
  f <- history_files()
  shiny::testServer(decision_history_server, {
    session$setInputs(report = list(datapath = f$path), open = 1)
    expect_match(output$notice, "Select both")
    expect_null(view())
    session$setInputs(receipt = list(datapath = f$proof), open = 2)
    html <- output$case$html
    expect_match(html, "<h3>Revise the method</h3>")
    expect_match(html, "revise_method")
    expect_match(html, "Review \u0394 &lt;b&gt;drift&lt;/b&gt;")
    expect_match(html, "check-drift/2")
    expect_match(html, "later-7")
    expect_match(html, "0 minutes left")
    expect_match(html, "7 minutes planned .* 5 minutes simulated")
    expect_match(html, "2 minutes shorter")
    expect_match(html, "Spend unverified")
    expect_match(html, "Live access was not checked")
    expect_match(html, f$report$decision$inputs[[1]]$experiment_input_sha256)
    expect_false(grepl(
      "After correction|C assignment|minimum 1.5|10-minute|5-minute",
      html
    ))
    expect_null(view()$original$correction)
    session$setInputs(compare = 1)
    expect_match(output$case$html, "After correction")
    expect_match(output$case$html, "<strong>2.3</strong>")
    expect_match(output$case$html, "<td>Accepted</td>")
    expect_match(output$case$html, f$report$correction$snapshot_sha256)
    session$setInputs(collapsed = TRUE)
    expect_identical(output$case$html, html)
    session$setInputs(close = 1)
    expect_null(local_reader())
    session$setInputs(open = 3)
    expect_identical(output$case$html, html)
    session$setInputs(close = 2)
    session$setInputs(example = 1)
    expect_match(output$case$html, "C assignment")
    expect_false(grepl("later-7", output$case$html))
  })
})

test_that("a separately retained scope and recomputed decision are both required", {
  skip_if_not_installed("shiny")
  f <- history_files()
  shiny::testServer(decision_history_server, {
    session$setInputs(
      report = list(datapath = f$path),
      receipt = list(datapath = f$proof)
    )
    reject <- function() {
      session$setInputs(open = (input$open %||% 0) + 1)
      expect_match(output$notice, "original decision could not be verified")
      expect_null(view())
    }
    for (name in names(f$receipt$scope)) {
      receipt <- f$receipt
      value <- receipt$scope[[name]]
      receipt$scope[[name]] <- if (is.integer(value)) {
        value + 1L
      } else {
        "different"
      }
      f$write(locator = receipt)
      reject()
    }
    receipt <- f$receipt
    receipt$decision_sha256 <- strrep("a", 64)
    f$write(locator = receipt)
    reject()
    report <- f$report
    report$decision$reason <- "Altered after the decision"
    f$write(report)
    reject()
    report$decision_sha256 <- decision_digest(report$decision)
    f$write(report)
    reject()
    f$write()
    duplicate <- sub(
      '"choice":',
      '"choice":"revise_method","choice":',
      readLines(f$path),
      fixed = TRUE
    )
    writeLines(duplicate, f$path)
    reject()
    report <- f$report
    report$actual[[2]]$unit <- "s"
    f$write(report)
    reject()
    writeLines("{", f$path)
    reject()
    expect_false(grepl(f$path, output$notice, fixed = TRUE))
  })
})

test_that("even matching digests cannot admit an unsupported decision", {
  f <- history_files()
  d <- f$report$decision
  inputs <- d$inputs
  inputs[[1]]$observation_id <- "different"
  cases <- list(
    version = "measurement-decision/1",
    origin = "manual",
    inputs = inputs,
    choice = "unlisted",
    alternatives = rep(d$alternatives, 2),
    remaining_min = FALSE
  )
  for (key in names(cases)) {
    changed <- d
    changed[[key]] <- cases[[key]]
    sha <- decision_digest(changed)
    receipt <- list(scope = d$scope, decision_sha256 = sha)
    rejected <- tryCatch(
      {
        check_history_decision(changed, receipt, sha)
        FALSE
      },
      error = function(e) TRUE
    )
    expect_identical(rejected, TRUE, info = key)
  }
})

test_that("a missing or unrelated replacement never hides the verified original", {
  f <- history_files()
  old <- f$read()("original")
  before <- old$decision$evidence
  member <- before$members[[1]]
  cases <- rep(list(f$report), 9)
  cases[[1]]$correction <- NULL
  cases[[2]]$correction$snapshot_sha256 <- before$snapshot_sha256
  cases[[3]]$correction$members[[1]]$observation_id <- member$observation_id
  cases[[4]]$correction$members[[1]]$input_sha256 <- "bad"
  cases[[5]]$correction$members[[1]]$evidence_sha256 <- member$evidence_sha256
  cases[[6]]$correction$members[[1]]$attempt_revision <- TRUE
  cases[[7]]$corrected_resolution_b <- FALSE
  cases[[8]]$corrected_acceptance <- "invalid"
  cases[[9]]$supersedes_result <- "another"
  for (changed in cases) {
    f$write(changed)
    result <- decision_history_view("compare", f$read())
    expect_identical(result$original, old)
    expect_null(result$correction)
    expect_match(result$error, "correction could not be verified")
  }
})
