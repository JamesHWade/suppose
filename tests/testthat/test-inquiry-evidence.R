reviewed_migration <- function(
  staffed = 0.9,
  reason = "Wait for the staffing review."
) {
  x <- suppose_worked_example("migration")
  d <- compare_migration(
    x,
    30,
    NULL,
    "Product lead",
    "Avoid an unstaffed launch.",
    staffed = staffed
  )
  record_migration_choice(
    x,
    d,
    "none",
    "Operations",
    reason,
    action = "defer",
    reviewed = TRUE
  )
}

test_that("chat distinguishes what a reviewer did from what a model favored", {
  skip_if_not_installed("shiny")
  x <- reviewed_migration(reason = "<img src=x onerror=alert(1)>")
  expect_identical(inquiry_opening(x), "migration")
  brief <- inquiry_evidence(x, "migration")
  expect_identical(brief$review$label, "Defer")
  expect_identical(brief$saved$current$best, "launch")
  html <- as.character(inquiry_evidence_ui(brief))
  expect_match(html, "&lt;img", fixed = TRUE)
  expect_false(grepl("<img", html, fixed = TRUE))
  expect_false(grepl("<svg", html, fixed = TRUE))
  expect_match(html, "14 paid orders from 60 accounts", fixed = TRUE)
  expect_null(inquiry_opening(suppose_worked_example("migration")))
  expect_null(inquiry_opening(NULL))
})

test_that("temporary comparisons retain the original case, preferences and budget", {
  x <- reviewed_migration()
  before <- json_data(x)
  result <- inquiry_evidence(x, "staffing", 0.75)
  expect_identical(result$saved$staffed, 0.9)
  expect_identical(result$preview$staffed, 0.75)
  expect_identical(result$preview$current$best, "pilot")
  expect_equal(round(result$preview$rows$roster$gross, 2), 3.7)
  expect_equal(round(result$saved$rows$roster$gross, 2), 1.56)
  expect_equal(result$preview$rows$call$hours, 2)
  expect_null(result$preview$rows$roster$net)
  expect_identical(result$preview$status, "missing_tradeoff")
  expect_identical(json_data(x), before)
  for (p in c(0, 0.37, 1)) {
    a <- inquiry_evidence(x, "checks", p)
    b <- compare_migration(
      x,
      30,
      NULL,
      "Product lead",
      "Avoid an unstaffed launch.",
      staffed = p
    )
    expect_identical(a$preview$rows, b$rows)
  }
  expect_error(inquiry_evidence(x, "checks", 2), class = "suppose_error")
  expect_error(inquiry_evidence(x, "claim", 0.3), class = "suppose_reference")
  expect_error(inquiry_evidence(x, "readings"), class = "suppose_reference")
  missing <- inquiry_evidence(reviewed_migration(NULL), "checks", 0.51)
  expect_null(missing$saved$current)
  expect_null(missing$saved$rows$roster$gross)
  expect_equal(missing$preview$staffed, 0.51)
})

test_that("the display tool is read-only, bound to one turn and never makes a proposal", {
  skip_if_not_installed("ellmer")
  x <- reviewed_migration()
  headless <- new_proposal_session(function() x, general = TRUE)
  expect_false(
    "show_evidence" %in% vapply(headless$tools(NULL), function(t) t@name, "")
  )
  s <- new_proposal_session(
    function() x,
    general = TRUE,
    result_display = function(name, args, result, id, value) value
  )
  id <- s$begin("Is it worth checking?")
  show <- Filter(function(t) t@name == "show_evidence", s$tools(id))[[1]]
  result <- jsonlite::parse_json(show("checks", 0.75))
  expect_null(result$basis)
  expect_equal(result$preview$staffed, 0.75)
  expect_true(show@annotations$read_only_hint)
  expect_false(s$request$changed)
  expect_identical(s$request$receipts[[1]]$arguments$view, "checks")
  expect_null(s$finish(id, "This is a comparison only."))
  expect_error(show("claim"), class = "suppose_cancelled")
  s$begin("Another turn")
  expect_error(show("claim"), class = "suppose_cancelled")
})

test_that("follow-up context tracks only a person's current exploration", {
  skip_if_not_installed("shinychat")
  x <- reviewed_migration()
  initial <- proposal_basis_id(x)
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(x)
      failure <- shiny::reactiveVal(NULL)
      controls <- inquiry_evidence_binding(
        input,
        output,
        session,
        current,
        function() NULL,
        function(code) tryCatch(force(code), error = function(e) failure(e))
      )
      context <- function() controls$context(list(base = current()))
    },
    {
      session$flushReact()
      expect_null(context()$exploration)
      session$setInputs(
        inquiry_evidence = list(
          view = "staffing",
          basis = initial,
          staffed = 0.75
        )
      )
      earlier <- context()
      expect_equal(earlier$exploration$temporary$staffed, 0.75)
      expect_equal(earlier$exploration$saved$staffed, 0.9)
      expect_identical(current(), x)
      session$setInputs(
        inquiry_evidence = list(view = "migration", basis = initial)
      )
      expect_equal(context()$exploration$temporary$staffed, 0.75)
      session$setInputs(inquiry_evidence = list(view = "clear"))
      expect_null(context()$exploration)
      session$setInputs(
        inquiry_evidence = list(
          view = "checks",
          basis = initial,
          staffed = 0.82
        )
      )
      expect_equal(context()$exploration$temporary$staffed, 0.82)
      expect_equal(earlier$exploration$temporary$staffed, 0.75)
      controls$restore()
      expect_null(context()$exploration)
      session$setInputs(
        inquiry_evidence = list(
          view = "staffing",
          basis = initial,
          staffed = 0.6
        )
      )
      current(reviewed_migration(0.77))
      session$flushReact()
      expect_null(context()$exploration)
      expect_null(failure())
      session$setInputs(
        inquiry_evidence = list(
          view = "staffing",
          basis = initial,
          staffed = 0.4
        )
      )
      expect_s3_class(failure(), "suppose_stale")
      expect_null(context()$exploration)
    }
  )
})

test_that("a team stopping after a split retains both reasons and the earlier plan", {
  skip_if_not_installed("shiny")
  x <- suppose_worked_example("regression", seed = 1)
  x <- record_research_design(
    x,
    workspace_design(x, 8),
    "low-6",
    "A",
    "Cooler if tied",
    TRUE
  )
  x <- record_batch_choice(
    x,
    workspace_batches(x, 2),
    "split",
    "A",
    "Both ovens were ready.",
    TRUE
  )
  x <- record_batch_choice(
    x,
    workspace_batches(x, 2),
    "stop",
    "A",
    "The oven window closed.",
    TRUE
  )
  expect_identical(inquiry_opening(x), "batch")
  z <- inquiry_evidence(x, "batch")
  expect_identical(z$review$label, "Stop")
  expect_identical(z$previous$choice, "split")
  expect_identical(z$previous$reason, "Both ovens were ready.")
  expect_identical(inquiry_evidence(x, "plan")$review$reason, "Cooler if tied")
  for (view in names(inquiry_views(x))) {
    expect_match(
      as.character(inquiry_evidence_ui(inquiry_evidence(x, view))),
      x$record_id,
      fixed = TRUE
    )
  }
})

test_that("the immediate action and value of another check are different questions", {
  skip_if_not_installed("shiny")
  for (price in c(0.25, 1)) {
    x <- suppose_worked_example("migration")
    d <- compare_migration(x, 30, price, "Product", "Protect capacity")
    x <- record_migration_choice(
      x,
      d,
      "roster",
      "Team",
      "Check first",
      reviewed = TRUE
    )
    show <- function(view) {
      as.character(inquiry_evidence_ui(inquiry_evidence(x, view)))
    }
    expect_match(show("migration"), "without another check")
    expect_match(
      show("migration"),
      if (price == 1) "No feasible check" else "Tied checks"
    )
    expect_match(
      show("checks"),
      if (price == 1) "-0.44" else "1.06",
      fixed = TRUE
    )
    expect_match(show("checks"), "Net")
    expect_length(inquiry_visible_messages(x$conversation, x), 0)
  }
})
