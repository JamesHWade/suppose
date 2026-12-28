# Two independent parts of the pinned measure-service example. Read and check
# the same bytes. An unavailable correction must not hide the earlier decision.
decision_example_read <- function(part) {
  expected <- c(
    original = "087f9725eecd4041607999defe81275b6739ba0a02422b3f2212d93d701f547b",
    correction = "d8c2630327fb06c9cababf1d393637b67fc4e0f2d1f86be9d2d231a9fb3f3182"
  )
  file <- system.file(
    "decision-history",
    paste0(part, ".json"),
    package = "suppose",
    mustWork = TRUE
  )
  bytes <- readBin(file, "raw", n = file.size(file))
  hash <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
  if (!identical(hash, expected[[part]])) {
    stop("The saved example has changed.")
  }
  jsonlite::parse_json(rawToChar(bytes))
}

# Only this simulation is supported. No values from a local record, uploads
# or untrusted callbacks are eligible for the example.
decision_history_view <- function(page, read = decision_example_read) {
  unavailable <- function(message, original = NULL) {
    list(error = message, original = original)
  }
  old <- tryCatch(read("original"), error = function(e) NULL)
  if (is.null(old)) {
    return(unavailable("The original decision could not be verified."))
  }
  if (page != "compare") {
    return(list(original = old))
  }
  new <- tryCatch(read("correction"), error = function(e) NULL)
  if (is.null(new)) {
    return(unavailable("The correction could not be verified.", old))
  }
  before <- old$decision$evidence
  after <- new$correction
  if (length(after$members) != 1L || length(before$members) != 1L) {
    return(unavailable(
      "The observation reference is missing or ambiguous.",
      old
    ))
  }
  member <- before$members[[1]]
  replacement <- after$members[[1]]
  if (
    !identical(before$contract_id, after$contract_id) ||
      !identical(member$attempt_id, replacement$attempt_id) ||
      !identical(member$attempt_revision, replacement$attempt_revision)
  ) {
    return(unavailable(
      "The correction does not match this attempt and contract.",
      old
    ))
  }
  if (
    !identical(old$original_result, new$supersedes_result) ||
      !nzchar(new$corrected_result %||% "") ||
      identical(old$original_result, new$corrected_result) ||
      !nzchar(after$snapshot_id %||% "") ||
      identical(before$snapshot_id, after$snapshot_id) ||
      !nzchar(replacement$observation_id %||% "") ||
      identical(member$observation_id, replacement$observation_id)
  ) {
    return(unavailable(
      "The correction cannot be traced to the original result.",
      old
    ))
  }
  list(original = old, correction = new)
}

decision_history_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(
    id = ns("panel"),
    class = "decision-history",
    shiny::tags$summary("Decision history"),
    shiny::uiOutput(ns("case"))
  )
}

decision_history_server <- function(id, read = decision_example_read) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    view <- shiny::reactiveVal(NULL)
    load <- function(page) {
      view(c(list(page = page), decision_history_view(page, read)))
    }
    shiny::observeEvent(input$example, load("original"))
    shiny::observeEvent(input$close, view(NULL))
    shiny::observeEvent(input$back, load("original"))
    shiny::observeEvent(input$compare, load("compare"))
    shiny::observeEvent(input$retry, load(shiny::req(view()$page)))
    shiny::observeEvent(input$collapsed, {
      if (identical(view()$page, "compare")) load("original")
    })
    button <- function(id, label) {
      shiny::actionButton(ns(id), label, class = "btn-sm btn-outline-primary")
    }
    output$case <- shiny::renderUI({
      if (is.null(view())) {
        return(shiny::tagList(
          shiny::tags$p(
            "No decision to inspect. The example stays separate from your record."
          ),
          button("example", "Try the simulated chromatography case")
        ))
      }
      result <- view()
      shiny::tagList(
        shiny::tags$p(
          class = "decision-kicker",
          "Simulated chromatography \u00b7 One attempt"
        ),
        if (!is.null(result$original)) {
          decision_history_summary(result$original, result$correction)
        },
        if (!is.null(result$error)) {
          shiny::tagList(
            shiny::tags$p(role = "alert", result$error),
            button("retry", "Try reading again")
          )
        },
        if (!is.null(result$original)) {
          if (result$page == "compare") {
            button("back", "At the decision")
          } else {
            button("compare", "Compare correction")
          }
        },
        button("close", "Close example")
      )
    })
  })
}

decision_history_summary <- function(old, new) {
  tag <- shiny::tags
  decision <- old$decision
  original <- decision$evidence
  comparing <- !is.null(new)
  row <- function(label, value, corrected) {
    tag$tr(
      tag$th(scope = "row", label),
      tag$td(value),
      if (comparing) tag$td(corrected)
    )
  }
  acceptance <- c(unknown = "Unknown", not_accepted = "Not accepted")
  reference <- function(label, id) {
    tag$div(tag$dt(label), tag$dd(tag$code(id)))
  }
  shiny::tagList(
    tag$h3("Review the evidence"),
    tag$p(decision$reason),
    tag$table(
      class = "decision-readings",
      tag$thead(tag$tr(
        tag$th(scope = "col", "Criterion"),
        tag$th(scope = "col", "At the decision"),
        if (comparing) tag$th(scope = "col", "After correction")
      )),
      tag$tbody(
        row(
          "B resolution (minimum 1.5)",
          old$original_resolution_b,
          tag$strong(new$corrected_resolution_b)
        ),
        row("C assignment", "Missing", "Missing"),
        row(
          "Method acceptance",
          acceptance[[old$original_acceptance]],
          acceptance[[new$corrected_acceptance]]
        )
      )
    ),
    if (comparing) {
      tag$p(
        "The corrected resolution falls below 1.5. C still has no assignment."
      )
    },
    decision_history_timing(old),
    tag$details(
      tag$summary("Evidence references"),
      tag$dl(
        reference("Decision digest", old$decision_sha256),
        reference("Attempt", original$members[[1]]$attempt_id),
        reference("Original snapshot", original$snapshot_id),
        reference("Original result", old$original_result),
        if (comparing) {
          shiny::tagList(
            reference("Corrected snapshot", new$correction$snapshot_id),
            reference("Corrected result", new$corrected_result),
            reference("Replaces", new$supersedes_result)
          )
        }
      )
    )
  )
}

# The pinned three-analyte example specifies a limit and a preference.
# Neither is an exact-duration test or a receipt for time consumed.
decision_history_timing <- function(old) {
  tag <- shiny::tags
  planned <- old$intended[[1]]
  actual <- old$actual[[1]]
  tag$details(
    tag$summary("Planned and actual"),
    tag$p(tag$strong(sprintf(
      "%s minutes planned \u00b7 %s minutes simulated",
      planned$value,
      actual$value
    ))),
    tag$p(
      "The run met the 10-minute limit and missed the 5-minute preference. ",
      "It ran one minute longer than planned. Reassess any test that required exactly eight minutes."
    ),
    tag$p(
      tag$strong(sprintf(
        "%s minutes left at the decision",
        old$decision$remaining_min
      )),
      tag$br(),
      "Spend unverified. This example has no receipt for time used."
    )
  )
}
