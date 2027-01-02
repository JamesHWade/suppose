# Keep explorations out of the transcript, proposal, and the portable record.
# The agent receives a fresh projection at the start of each turn.
inquiry_evidence_binding <- function(
  input,
  output,
  session,
  current,
  busy,
  safely
) {
  focus <- shiny::reactiveVal(NULL)
  active <- shiny::reactive({
    z <- focus()
    if (
      !is.null(z) &&
        !is.null(current()) &&
        identical(z$basis, proposal_basis_id(current()))
    ) {
      z
    }
  })
  shiny::observeEvent(
    current(),
    {
      if (is.null(active())) focus(NULL)
    },
    ignoreNULL = FALSE
  )

  append <- function(z) {
    shinychat::chat_append_message(
      "inquiry",
      list(role = "assistant", content = inquiry_evidence_ui(z)),
      chunk = FALSE,
      session = session
    )
  }
  restore <- function() {
    focus(NULL)
    x <- shiny::isolate(current())
    view <- inquiry_opening(x)
    if (!is.null(view)) append(inquiry_evidence(x, view))
  }
  context <- function(request) {
    summary <- inquiry_context_summary(request)
    summary$inline_views <- as.list(inquiry_views(request$base))
    z <- shiny::isolate(active())
    if (length(request$base$review_evidence)) {
      summary$measurement_history <- "Use the readings view for current and superseded versions. Repeated readings from one preparation are not independent."
    }
    if (!is.null(z)) {
      summary$exploration <- list(
        view = z$view,
        review_id = z$review$id,
        selected_by = "person",
        temporary = z$preview,
        saved = z$saved,
        scope = "Current exploration only. Saved reviews and prior answers have not changed."
      )
    }
    summary
  }
  decorate <- function(result, value) {
    ellmer::ContentToolResult(
      value = value,
      extra = list(
        display = shinychat::tool_result_display(
          title = unname(inquiry_views(shiny::isolate(current()))[result$view]),
          html = inquiry_evidence_ui(result),
          open = TRUE,
          show_request = FALSE
        )
      )
    )
  }
  output$study_brief <- shiny::renderUI({
    view <- inquiry_opening(current())
    if (!is.null(view)) {
      shiny::tags$span(
        class = "inquiry-evidence-link",
        'data-basis' = proposal_basis_id(current()),
        evidence_button(view, "Saved decision")
      )
    }
  })
  output$evidence_focus <- shiny::renderUI({
    z <- active()
    if (is.null(z)) {
      return(NULL)
    }
    shiny::tags$div(
      class = "evidence-focus",
      role = "status",
      if (!is.null(z$preview)) {
        paste0(
          "Exploring ",
          staffing_pct(z$preview$staffed),
          " staffing \u00b7 Saved ",
          staffing_pct(z$saved$staffed)
        )
      } else {
        paste("Viewing", tolower(inquiry_views(current())[[z$view]]))
      },
      evidence_button("clear", "Clear")
    )
  })
  shiny::observeEvent(
    input$inquiry_evidence,
    safely({
      busy()
      action <- input$inquiry_evidence
      if (identical(action$view, "clear")) {
        focus(NULL)
      } else {
        x <- current()
        if (is.null(x) || !identical(action$basis, proposal_basis_id(x))) {
          abort_suppose(
            "The record changed. Open the current comparison before exploring it.",
            "stale"
          )
        }
        z <- inquiry_evidence(x, action$view, action$staffed)
        focus(z)
        append(z)
      }
    })
  )
  list(restore = restore, context = context, decorate = decorate)
}
