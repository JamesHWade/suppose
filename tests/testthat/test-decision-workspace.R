test_that("only a single exact non-stop match may be resumed", {
  reviews <- list(
    list(id = "a", choice = "split"),
    list(id = "b", choice = "low-6"),
    list(id = "s", choice = "stop")
  )
  request <- function(id) list(request = list(review_id = id))
  expect_null(simulation_match(reviews, list()))
  expect_null(simulation_match(reviews, list(request("s"), request("other"))))
  expect_identical(
    simulation_match(reviews, list(request("b"), request("other"))),
    "b"
  )
  expect_null(simulation_match(reviews, list(request("a"), request("b"))))
  expect_null(simulation_match(reviews, list(request("a"), request("a"))))
})

test_that("an unsupported inquiry has no quick comparisons or simulation actions", {
  expect_identical(workspace_sections(NULL, TRUE), "start")
  expect_identical(workspace_landing(suppose_example(1), TRUE), "start")
})

test_that("the workspace invalidates old buttons and saves only a confirmed current choice", {
  x <- shiny::reactiveVal(suppose_worked_example("regression", seed = 1))
  shiny::testServer(
    decision_workspace_server,
    args = list(current = x, guard = function() NULL, author = function() "A"),
    {
      press <- function(action, value = "", key = "") {
        session$setInputs(
          action = list(action = action, value = value, key = key)
        )
      }
      session$flushReact()
      expect_identical(pages(), "decision")
      first <- design()
      expect_length(first$recommended, 0)
      press("threshold", "8")
      press("choose", "low-6", first$id)
      expect_null(selected())
      expect_match(message(), "changed")
      second <- design()
      expect_setequal(second$recommended, c("low-6", "high-6"))
      press("choose", "low-6", second$id)
      press("review", key = second$id)
      press("commit", key = second$id)
      expect_length(x()$research_designs, 0)
      session$setInputs(reason = "Prefer cool", confirmed = TRUE)
      press("commit", key = second$id)
      expect_length(x()$research_designs, 1)
      expect_identical(pages(), c("decision", "evidence", "batches"))
      press("page", "batches")
      one <- batches()
      expect_identical(one$recommended, "split")
      press("choose", "split", one$id)
      press("review", key = one$id)
      press("setups", "2")
      expect_null(selected())
      expect_false(reviewing())
      press("commit", key = one$id)
      expect_length(x()$batch_reviews, 0)
      two <- batches()
      expect_setequal(two$recommended, c("low-6", "high-6"))
      press("choose", "split", two$id)
      press("review", key = two$id)
      session$setInputs(
        "batch-confirmed" = TRUE,
        "batch-reason" = "Compare ovens"
      )
      press("commit", key = two$id)
      expect_identical(x()$batch_reviews[[1]]$choice, "split")
      expect_identical(x()$research_designs[[1]]$design, second)
      expect_identical(workspace_landing(x(), TRUE), "simulation")
      expect_identical(workspace_landing(x(), FALSE), "decision")
      stopped <- record_batch_choice(
        x(),
        workspace_batches(x(), 1),
        "stop",
        "A",
        "No more",
        TRUE
      )
      expect_identical(workspace_landing(stopped, TRUE), "decision")
    }
  )
})

test_that("a status lookup never posts and access loss clears the previous receipt", {
  skip_if_not_installed("httr2")
  x <- suppose_worked_example("regression", seed = 1)
  x <- record_research_design(
    x,
    workspace_design(x, 8),
    "low-6",
    "A",
    "Tie",
    TRUE
  )
  x <- record_batch_choice(
    x,
    workspace_batches(x, 2),
    "split",
    "A",
    "Both ovens",
    TRUE
  )
  x <- record_batch_choice(
    x,
    workspace_batches(x, 1),
    "low-6",
    "A",
    "One oven",
    TRUE
  )
  review_id <- x$batch_reviews[[1]]$id
  audit <- new.env()
  audit$calls <- 0
  local_mocked_bindings(planner_exchange = function(
    config,
    action,
    body = NULL,
    query = NULL
  ) {
    expect_null(body)
    expect_identical(action, "simulation")
    audit$calls <- audit$calls + 1
    if (audit$calls > 1) {
      stop("Access expired")
    }
    list(
      profile = "coating",
      version = "simulation/1",
      available = 0,
      actions = list(list(
        status = "consumed",
        request = list(review_id = review_id),
        held = 0,
        spent = 6,
        units = 6,
        receipt = list(receipt_id = "previous-receipt")
      ))
    )
  })
  mock <- shiny::MockShinySession$new()
  mock$userData$suppose_planner <- function(session) {
    list(
      endpoint = "https://planner.example/api/v1/",
      campaign_id = "00000000-0000-4000-8000-000000000001",
      api_key = "test"
    )
  }
  shiny::testServer(
    decision_workspace_server,
    args = list(
      current = shiny::reactiveVal(x),
      guard = function() NULL,
      author = function() "A"
    ),
    session = mock,
    {
      session$flushReact()
      expect_equal(audit$calls, 0)
      session$setInputs(check_request = 1)
      expect_identical(follow(), review_id)
      expect_match(output$budget$html, "previous-receipt")
      session$setInputs(batch_decision = review_id)
      session$setInputs(open = 1)
      expect_null(follow())
      expect_match(output$simulation$html, 'value="" selected')
      expect_match(output$request_choice$html, "Find a matching request")
      expect_false(grepl("previous-receipt", output$budget$html %||% ""))
      expect_equal(audit$calls, 1)
      session$setInputs(batch_decision = review_id)
      session$setInputs(check_request = 2)
      expect_match(output$request_notice, "unavailable")
      expect_false(grepl("previous-receipt", output$budget$html))
      expect_false(grepl("prepare_request", output$request_choice$html))
      expect_equal(audit$calls, 2)
    }
  )
})
