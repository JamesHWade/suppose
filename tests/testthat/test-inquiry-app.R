test_that("local chat starts empty and saves a non-laboratory interpretation", {
  skip_if_not_installed("shinychat")
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session)
    },
    {
      expect_null(state$record())
      words <- "Fewer meetings might help our team finish work sooner."
      session$setInputs(author = "You", inquiry_user_input = words)
      expect_identical(state$record()$revisions[[1]]$claim$wording, words)
      expect_null(state$record()$revisions[[1]]$candidate)
      expect_length(state$transcript(), 2)
      session$setInputs(
        wording = words,
        target = "Time to finish work",
        scope = "Our team",
        horizon = "Next quarter",
        expectations = "Less coordination overhead",
        assumptions = "Coordination stays effective",
        unresolved = "Which meetings help?",
        edit_reason = "Define the question",
        retain = 1
      )
      expect_length(state$record()$revisions, 2)
      session$setInputs(
        revision = "2",
        reviewed = TRUE,
        review_reason = "This expresses my question",
        challenge = "Work takes longer",
        accept = 1
      )
      e <- tail(state$record()$revisions, 1)[[1]]
      expect_identical(e$acceptance$kind, "interpretation")
      path <- output$save
      saved <- read_record(path)
      expect_length(saved$conversation, 2)
      expect_identical(saved$revisions[[2]]$claim$target, "Time to finish work")
      session$setInputs(reopen = list(datapath = path))
      expect_identical(json_data(state$record()), json_data(saved))
      expect_length(state$transcript(), 2)
      expect_match(state$status(), "reopened")
      expect_match(output$reopen_status, "reopened")
    }
  )
})

test_that("unsaved editor changes cannot be mistaken for accepted meaning", {
  skip_if_not_installed("shinychat")
  x <- elicitation_record(claim("A service might help", "You"))
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(
        author = "You",
        wording = "A different service",
        reviewed = TRUE,
        review_reason = "Useful",
        challenge = "No demand",
        accept = 1
      )
      expect_null(state$record()$revisions[[1]]$acceptance)
      expect_match(state$status(), "Retain your editor changes")
    }
  )
})

test_that("pending suggestions require resolution and corrected application retains provenance", {
  skip_if_not_installed("shinychat")
  skip_if_not_installed("ellmer")
  words <- "If three teams say yes, would that establish demand?"
  x <- elicitation_record(claim(words, "Reviewer"))
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(
        author = "Reviewer",
        wording = words,
        reviewed = TRUE,
        review_reason = "I reviewed it",
        challenge = "No one pays"
      )
      id <- state$assistant$begin(words)
      state$assistant$tools(id)[[2]](
        words,
        words,
        "Keep the open question",
        unresolved = words,
        ideas = "Offer a paid review as a small trial."
      )
      original <- state$assistant$finish(
        id,
        "An interview yes is not a purchase."
      )
      session$flushReact()
      session$setInputs(accept = 1)
      expect_null(state$record()$revisions[[1]]$acceptance)
      expect_match(state$status(), "pending suggestion")
      session$setInputs(edit_proposal = 1)
      session$setInputs(
        correct_wording = "Would an interview yes predict a paid review?",
        correct_target = "Paid review commitment",
        correct_scope = "Three fictional teams",
        correct_horizon = "Next week",
        correct_units = "",
        correct_expectations = "",
        correct_assumptions = "",
        correct_unresolved = words,
        correction_reason = "Narrow the target to a paid review",
        apply_correction = 1
      )
      expect_null(state$proposal())
      e <- tail(state$record()$revisions, 1)[[1]]
      expect_identical(e$claim$target, "Paid review commitment")
      expect_null(e$acceptance)
      expect_identical(e$assistance$proposal, original)
      expect_identical(
        e$assistance$correction_reason,
        "Narrow the target to a paid review"
      )
      session$setInputs(
        wording = e$claim$wording,
        target = e$claim$target,
        scope = e$claim$scope,
        horizon = e$claim$horizon,
        unresolved = words,
        revision = "2",
        reviewed = TRUE,
        accept = 2
      )
      expect_identical(
        tail(state$record()$revisions, 1)[[1]]$acceptance$kind,
        "interpretation"
      )
      saved <- read_record(output$save)
      expect_identical(saved$revisions[[2]]$assistance$proposal$id, original$id)
      expect_identical(
        saved$revisions[[2]]$assistance$corrections$target,
        "Paid review commitment"
      )
    }
  )
})

test_that("a correction editor cannot apply a replaced or declined suggestion", {
  skip_if_not_installed("shinychat")
  skip_if_not_installed("ellmer")
  words <- "Would a review help?"
  x <- elicitation_record(claim(words, "Reviewer"))
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(author = "Reviewer", wording = words)
      id <- state$assistant$begin(words)
      state$assistant$tools(id)[[2]](words, words, "Clarify")
      state$assistant$finish(id, "Consider a small review.")
      session$flushReact()
      session$setInputs(edit_proposal = 1)
      state$assistant$clear_proposal()
      session$setInputs(apply_correction = 1)
      expect_match(state$status(), "suggestion changed")
      expect_identical(state$record(), x)
    }
  )
})

test_that("the inquiry host binds expectation projections and model relationships", {
  skip_if_no_app()
  x <- suppose_example(accept = TRUE)
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(`expectation_check-linear` = TRUE)
      expect_match(
        output[["expectation_check-comparison"]]$html,
        "assumed extrapolation"
      )
      session$setInputs(
        author = "Reviewer",
        `model_reference-model` = x$revisions[[2]]$candidate$id,
        `model_reference-claim` = "new",
        `model_reference-wording` = "A separate claim",
        `model_reference-reason` = "Implications only",
        `model_reference-retain` = 1
      )
      expect_length(state$record()$model_references, 1)
      expect_identical(state$record()$revisions, x$revisions)
      session$setInputs(`model_reference-retain` = 2)
      expect_length(state$record()$model_references, 1)
      expect_match(output[["model_reference-status"]]$html, "just retained")
    }
  )
})

test_that("failed uploads explain recovery beside the upload without losing the record", {
  skip_if_no_app()
  x <- elicitation_record(claim("A draft", "You"))
  bad <- withr::local_tempfile(fileext = ".json")
  writeLines("not JSON", bad)
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(reopen = list(datapath = bad))
      expect_identical(state$record(), x)
      expect_identical(output$reopen_status, state$status())
      expect_gt(nchar(output$reopen_status), 0)
    }
  )
})

test_that("drawer status strip, badges, button labels and export filenames reflect record state", {
  skip_if_not_installed("shiny")
  expect_identical(inquiry_record_button_label(NULL, list()), "Record")
  expect_identical(
    inquiry_record_button_label(list(id = "p1"), list()),
    "Record \u00b7 suggestion ready"
  )
  expect_identical(
    inquiry_record_button_label(
      NULL,
      list(regression = list(form = "regression"))
    ),
    "Record \u00b7 1 waiting"
  )
  expect_identical(
    inquiry_record_button_label(
      list(id = "p1"),
      list(regression = list(form = "regression"))
    ),
    "Record \u00b7 2 waiting"
  )

  x <- suppose_worked_example("migration")
  expect_identical(
    inquiry_export_filename(x, as.Date("2026-12-24")),
    "migration-service-2026-12-24.json"
  )
  expect_identical(
    inquiry_export_filename(NULL, as.Date("2026-12-24")),
    "suppose-conversation-2026-12-24.json"
  )

  badges <- inquiry_section_badges(
    x,
    forms = list(import = list(form = "import"))
  )
  expect_identical(
    badges$`import-panel`,
    list(badge = "draft", attention = TRUE)
  )
  expect_identical(badges$`forecast-panel`$badge, "6")

  strip <- as.character(inquiry_record_strip_ui(x, proposal = list(id = "p1")))
  expect_match(strip, "Revision 1", fixed = TRUE)
  expect_match(strip, "Suggestion waiting", fixed = TRUE)
  expect_match(strip, "3 forecasts", fixed = TRUE)
})

test_that("table import detects CSV column names and types before preview", {
  skip_if_not_installed("shiny")
  x <- elicitation_record(claim("Heat raises strength", "You"))
  shiny::testServer(
    measurement_import_server,
    args = list(current = shiny::reactiveVal(x), guard = function() NULL),
    {
      session$setInputs(
        csv_text = "observation_id,outcome,temperature\np1,52.1,140\np2,58.4,160"
      )
      html <- output$detected_columns$html
      expect_match(html, "Detected 3 columns (2 rows)", fixed = TRUE)
      expect_match(html, "temperature", fixed = TRUE)
      expect_match(html, "num", fixed = TRUE)
    }
  )
})

test_that("welcome banner, active drawer panels, and system prompt reflect current session state", {
  skip_if_not_installed("shiny")
  expect_null(inquiry_welcome_banner_ui(list(model = "connected")))
  no_keys <- as.character(inquiry_welcome_banner_ui(
    NULL,
    providers = list(),
    can_connect = TRUE
  ))
  expect_match(no_keys, "Local guide mode", fixed = TRUE)
  expect_match(no_keys, "chat_openai", fixed = TRUE)

  with_keys <- as.character(inquiry_welcome_banner_ui(
    NULL,
    providers = list(openai = list(id = "openai", label = "OpenAI")),
    can_connect = TRUE
  ))
  expect_match(with_keys, "OpenAI", fixed = TRUE)
  expect_match(with_keys, "Connect a model", fixed = TRUE)

  empty_panels <- inquiry_active_panels(NULL)
  expect_length(empty_panels$active, 0)
  expect_true("regression-panel" %in% unlist(empty_panels$optional))

  reg_record <- suppose_worked_example("regression")
  reg_panels <- unlist(inquiry_active_panels(reg_record)$active)
  expect_true(all(
    c(
      "measurements-panel",
      "regression-panel",
      "design-panel",
      "regression_test-panel",
      "regression_sensitivity-panel"
    ) %in%
      reg_panels
  ))

  prompt <- inquiry_prompt()
  expect_no_match(prompt, "remain unimplemented", fixed = TRUE)
  expect_match(prompt, "history_dir", fixed = TRUE)
})

test_that("runtime badge reflects sandboxed console alongside unsandboxed R and shell bundles", {
  skip_if_not_installed("shiny")
  fake_agent <- function(bundles) {
    list(inquiry_config = function() list(bundles = bundles))
  }
  expect_null(inquiry_runtime_badge(fake_agent(character())))
  sandbox_only <- as.character(inquiry_runtime_badge(fake_agent("console")))
  expect_match(sandbox_only, "runtime-badge-sandbox", fixed = TRUE)
  expect_match(sandbox_only, "Sandbox on", fixed = TRUE)

  console_shell <- as.character(inquiry_runtime_badge(fake_agent(c(
    "console",
    "shell"
  ))))
  expect_match(console_shell, "runtime-badge-open", fixed = TRUE)
  expect_match(console_shell, "Sandbox + Shell", fixed = TRUE)
  expect_match(console_shell, "outside the sandbox", fixed = TRUE)

  console_both <- as.character(inquiry_runtime_badge(fake_agent(c(
    "console",
    "r",
    "shell"
  ))))
  expect_match(console_both, "runtime-badge-open", fixed = TRUE)
  expect_match(console_both, "Sandbox + R + Shell", fixed = TRUE)

  r_shell <- as.character(inquiry_runtime_badge(fake_agent(c("r", "shell"))))
  expect_match(r_shell, "runtime-badge-open", fixed = TRUE)
  expect_match(r_shell, "R + Shell on", fixed = TRUE)
})
