test_that("the migration example has a local comparison and no planner action", {
  x <- suppose_worked_example("migration")
  expect_identical(workspace_sections(x, TRUE), "migration")
  expect_identical(workspace_landing(x, FALSE), "migration")
  skip_if_not_installed("shiny")
  record <- shiny::reactiveVal(x)
  shiny::testServer(
    migration_server,
    args = list(
      current = record,
      guard = function() NULL,
      author = function() "A",
      active = function() TRUE
    ),
    {
      session$setInputs(
        owner = "Lead",
        why = "Avoid overbooking",
        staffed = "0.9",
        penalty = 30,
        hours = 2,
        price = "0.25",
        accounts = "10"
      )
      session$setInputs(compare = 1)
      expect_identical(preview()$status, "tie")
      session$setInputs(accounts = "20")
      expect_null(preview())
      session$setInputs(compare = 2)
      expect_false(preview()$rows$orders$feasible)
      session$setInputs(price = "1")
      expect_null(preview())
      session$setInputs(compare = 3)
      expect_identical(preview()$status, "no_net_benefit")
      session$setInputs(penalty = 70)
      expect_null(preview())
      session$setInputs(compare = 4)
      expect_identical(preview()$information$current$best, "pilot")
      session$setInputs(staffed = "unknown")
      expect_null(preview())
      session$setInputs(compare = 5)
      expect_identical(preview()$status, "missing_model")
      review <- list(
        key = preview()$id,
        choice = "defer",
        reviewer = "Reviewer",
        confirmed = FALSE,
        reason = "Wait"
      )
      session$setInputs(submit = review)
      expect_null(record()$migration_reviews)
      review$confirmed <- TRUE
      session$setInputs(submit = review)
      expect_length(record()$migration_reviews, 1)
      expect_identical(record()$migration_reviews[[1]]$author, "Reviewer")
      expect_null(preview())
      expect_match(as.character(output$saved$html), "Wait")
      session$setInputs(compare = 6)
      expect_identical(preview()$status, "missing_model")
      record(x)
      session$flushReact()
      expect_null(preview())
      session$setInputs(submit = review)
      expect_null(record()$migration_reviews)
      session$setInputs(staffed = "0.9", penalty = 30)
      session$setInputs(compare = 7)
      expect_identical(preview()$status, "no_net_benefit")
      session$setInputs(submit = review)
      expect_null(record()$migration_reviews)
      expect_match(notice(), "comparison changed")
    }
  )
})
