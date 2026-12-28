review_report_fields <- function(ns) {
  shiny::tagList(
    shiny::tags$p(
      "Synthetic exercise only. Use a trusted coating report. The file cannot verify the laboratory's identity."
    ),
    shiny::fileInput(ns("report"), "Measurement report", accept = ".json"),
    shiny::textInput(ns("reviewer"), "Reviewed by"),
    shiny::selectInput(
      ns("use"),
      "Intended use of this report",
      c(
        "Exploration" = "exploration",
        "Model update" = "update",
        "Assessment" = "assessment"
      )
    ),
    shiny::selectInput(
      ns("seen"),
      "When forming this claim, these outcomes were",
      c(
        "Unknown" = "unknown",
        "Unseen" = "unseen",
        "Already explored" = "explored",
        "Used in the prior" = "prior"
      )
    ),
    shiny::textInput(ns("why"), "Why attach this evidence?"),
    shiny::actionButton(ns("inspect"), "Preview import"),
    shiny::uiOutput(ns("evidence_preview"))
  )
}

review_evidence_ui <- function(ns) {
  shiny::conditionalPanel(
    "output.has_review",
    ns = ns,
    shiny::uiOutput(ns("evidence_history")),
    shiny::tags$details(
      id = ns("incoming"),
      shiny::tags$summary("Review incoming measurements"),
      review_report_fields(ns)
    ),
    shiny::div(role = "status", shiny::textOutput(ns("evidence_status"))),
    shiny::tags$hr(),
    shiny::tags$h3("Other observations")
  )
}

reading_summary <- function(rows) {
  active <- active_readings(rows)
  n <- length(active)
  count <- length(unique(vapply(active, `[[`, "", "preparation")))
  sprintf(
    "%d active %s \u00b7 %d of 6 independent preparations",
    n,
    if (n == 1L) "reading" else "readings",
    count
  )
}

strength_value <- function(r) {
  if (is.null(r$value)) {
    return("Missing")
  }
  sprintf("%g kPa = %g MPa", r$value, r$value * 0.001)
}

reading_card <- function(r, snapshot, label) {
  u <- r$uncertainty
  shiny::tags$div(
    class = "border rounded p-2 my-2",
    shiny::tags$strong(sprintf(
      "%s \u00b7 %s \u00b7 reading %s",
      label,
      r$preparation,
      r$reading
    )),
    shiny::tags$p(strength_value(r)),
    shiny::tags$details(
      shiny::tags$summary("Inspect provenance"),
      inquiry_field("Specimen", r$specimen),
      inquiry_field("Source", r$source),
      inquiry_field("Protocol", r$protocol),
      inquiry_field("Planned and confirmed", "140 \u00b0C for 60 minutes"),
      inquiry_field(
        "Standard uncertainty",
        if (is.null(u)) {
          "Unavailable"
        } else {
          sprintf(
            "%g kPa = %g MPa. %s. %s.",
            u$standard,
            u$standard * 0.001,
            u$method,
            u$assumptions
          )
        }
      ),
      inquiry_field(
        "Attempt",
        paste(r$attempt_id, "revision", r$attempt_revision)
      ),
      inquiry_field("Measurement", r$measurement_id),
      inquiry_field("Result", r$result_id),
      inquiry_field("Previous result", r$supersedes %||% "None"),
      inquiry_field("Observation", r$observation_id),
      inquiry_field("Snapshot", snapshot),
      inquiry_field("Raw input digest", r$raw_sha256),
      inquiry_field("Processing revision", r$processing_revision)
    )
  )
}

review_evidence_server <- function(
  input,
  output,
  session,
  current,
  guard,
  compact = FALSE
) {
  ns <- session$ns
  staged <- shiny::reactiveVal(NULL)
  status <- shiny::reactiveVal("")
  review <- shiny::reactive({
    x <- current()
    if (
      !length(x$research_designs) ||
        !length(x$observations) ||
        !identical(x$observations[[1]]$data$source, "synthetic:worked-example")
    ) {
      return(NULL)
    }
    plans <- Filter(
      function(p) identical(p$choice, "low-6"),
      x$research_designs
    )
    if (length(plans)) utils::tail(plans, 1)[[1]]
  })
  if (compact) {
    # Keep the review context across reports from this plan only.
    context <- shiny::reactiveVal(NULL)
    shiny::observeEvent(
      review()$id,
      {
        if (!identical(context(), review()$id)) {
          context(review()$id)
          status("")
          staged(NULL)
        }
      },
      ignoreNULL = FALSE,
      priority = 10
    )
    output$report_form <- shiny::renderUI({
      shiny::req(context())
      review_report_fields(ns)
    })
  }
  history <- shiny::reactive({
    if (is.null(review())) {
      return(list())
    }
    Filter(
      function(e) identical(e$review_id, review()$id),
      current()$review_evidence
    )
  })
  readings <- shiny::reactive(evidence_rows(list(review_evidence = history())))
  output$has_review <- shiny::reactive(!is.null(review()))
  shiny::outputOptions(output, "has_review", suspendWhenHidden = FALSE)
  output$evidence_status <- shiny::renderText(status())
  output$evidence_history <- shiny::renderUI({
    shiny::req(review())
    active <- active_readings(readings())
    ids <- vapply(active, `[[`, "", "result_id")
    d <- review()$design
    preparations <- length(unique(vapply(active, `[[`, "", "preparation")))
    t <- shiny::tags
    reports <- function(items) {
      if (compact) {
        t$details(t$summary("All reports and corrections"), items)
      } else {
        items
      }
    }
    shiny::tagList(
      if (compact) {
        shiny::tagList(
          t$div(
            class = "spread",
            t$h2("Evidence since the decision"),
            t$span(class = "badge-study", "Original fit retained")
          ),
          t$div(
            class = "budget",
            t$span("Active readings", t$b(length(active))),
            t$span("Preparations", t$b(preparations))
          ),
          lapply(active, function(r) {
            t$div(
              class = "reading",
              t$b(r$preparation),
              t$span(paste("Reading", r$reading)),
              t$strong(strength_value(r))
            )
          }),
          t$hr()
        )
      },
      shiny::tags$h3("At the decision"),
      shiny::tags$p(
        "Synthetic coating \u00b7 Six at 140 \u00b0C for 60 minutes."
      ),
      if (d$purpose == "decide") {
        shiny::tags$p(sprintf(
          "Estimated difference %.2f MPa. Required advantage %g MPa.",
          d$current$contrast_mean,
          d$threshold
        ))
      },
      shiny::tags$p(review()$reason),
      if (!compact) shiny::tags$h3("Evidence since then"),
      shiny::tags$progress(
        max = 6,
        value = min(6, preparations),
        `aria-label` = "Preparations reported"
      ),
      shiny::tags$strong(reading_summary(readings())),
      if (!length(history())) {
        shiny::tags$p("No results attached to this review.")
      } else {
        shiny::tagList(
          shiny::tags$p(
            "Original recommendation is historical. Your fit and choice are unchanged."
          ),
          reports(lapply(history(), function(e) {
            a <- e$attachment
            shiny::tagList(
              lapply(evidence_packet(e$packet), function(r) {
                reading_card(
                  r,
                  e$packet$snapshot_id,
                  if (r$result_id %in% ids) "Active" else "Superseded"
                )
              }),
              shiny::tags$small(paste(
                a$data$author,
                a$data$role,
                a$data$exposure,
                a$reason,
                sep = " \u00b7 "
              ))
            )
          })),
          shiny::actionButton(ns("reassess"), "Review for reassessment"),
          shiny::actionButton(ns("keep"), "Keep original decision"),
          shiny::uiOutput(ns("reassessment"))
        )
      }
    )
  })
  config <- shiny::reactive(list(
    input$report,
    input$reviewer,
    input$why,
    input$use,
    input$seen
  ))
  safely <- function(code) {
    tryCatch(force(code), error = function(e) {
      staged(NULL)
      status(cli::ansi_strip(conditionMessage(e)))
    })
  }
  shiny::observeEvent(
    input$inspect,
    safely({
      guard()
      staged(NULL)
      if (is.null(input$report) || input$report$size > 1e6) {
        abort_suppose("Choose one JSON report up to 1 MB.")
      }
      packet <- evidence_json(paste(
        readLines(input$report$datapath, warn = FALSE, encoding = "UTF-8"),
        collapse = "\n"
      ))
      p <- preview_review_evidence(
        current(),
        packet,
        input$reviewer,
        input$why,
        input$use,
        input$seen
      )
      if (p$retry) {
        status("Already attached. See the original snapshot above.")
      } else {
        staged(list(config = config(), preview = p))
        status("Review the actual conditions and evidence before attaching.")
      }
    })
  )
  output$evidence_preview <- shiny::renderUI({
    s <- shiny::req(staged())
    p <- s$preview
    if (
      !identical(s$config, config()) ||
        !identical(p$basis, proposal_basis_id(current()))
    ) {
      return(shiny::tags$p("Inputs changed. Preview the report again."))
    }
    rows <- evidence_packet(p$packet)
    prior <- readings()
    correction <- any(vapply(
      rows,
      function(r) !is.null(r$supersedes),
      logical(1)
    ))
    shiny::tagList(
      shiny::tags$h4(
        if (correction) "Review correction" else "Review measurements"
      ),
      shiny::tags$p("Planned and confirmed \u00b7 140 \u00b0C for 60 minutes"),
      lapply(rows, function(r) {
        old <- Filter(function(a) identical(a$result_id, r$supersedes), prior)
        repeat_read <- any(vapply(
          prior,
          function(a) identical(a$specimen, r$specimen),
          logical(1)
        ))
        shiny::tagList(
          if (length(old)) {
            shiny::tags$p(paste(
              "Replaces",
              strength_value(old[[1]]),
              r$explanation,
              sep = " \u00b7 "
            ))
          } else if (repeat_read) {
            shiny::tags$p(
              "Same specimen. A further reading adds no independent preparation."
            )
          },
          reading_card(r, p$packet$snapshot_id, "Incoming")
        )
      }),
      shiny::tags$strong(paste(
        "After attachment",
        reading_summary(p$active),
        sep = " \u00b7 "
      )),
      shiny::tags$p(
        "Saves evidence in this inquiry only. No refit, reassessment, planner action or charge."
      ),
      shiny::actionButton(
        ns("accept_report"),
        if (correction) "Accept correction" else "Attach these measurements",
        class = "btn-primary"
      ),
      shiny::actionButton(
        ns("decline_report"),
        if (correction) "Keep original" else "Cancel"
      )
    )
  })
  shiny::observeEvent(input$decline_report, {
    staged(NULL)
    status("Report declined. The record is unchanged.")
  })
  shiny::observeEvent(
    input$accept_report,
    safely({
      guard()
      s <- staged()
      if (is.null(s) || !identical(s$config, config())) {
        abort_suppose("Preview the report again.", "stale")
      }
      updated <- attach_review_evidence(current(), s$preview, reviewed = TRUE)
      staged(NULL)
      current(updated)
      status("Evidence attached. The original decision is unchanged.")
    })
  )
  assessing <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$keep, {
    assessing(NULL)
    status("Original decision retained. The evidence remains attached.")
  })
  shiny::observeEvent(input$reassess, assessing(proposal_basis_id(current())))
  output$reassessment <- shiny::renderUI({
    shiny::req(
      length(history()),
      identical(assessing(), proposal_basis_id(current()))
    )
    active <- active_readings(readings())
    preparations <- vapply(active, `[[`, "", "preparation")
    shiny::tagList(
      shiny::tags$h4("Before reassessment"),
      lapply(active, function(r) {
        entry <- Filter(
          function(e) {
            any(vapply(
              e$attachment$data$rows,
              function(row) identical(row$observation_id, r$observation_id),
              logical(1)
            ))
          },
          history()
        )[[1]]
        why <- if (is.null(r$value)) {
          "Missing outcome"
        } else if (entry$attachment$data$role != "update") {
          "Exploration only"
        } else if (sum(preparations == r$preparation) > 1) {
          "Resolve repeated readings before fitting"
        } else {
          "Candidate for model update"
        }
        shiny::tags$p(paste(
          r$preparation,
          strength_value(r),
          why,
          sep = " \u00b7 "
        ))
      }),
      shiny::tags$p(
        "Superseded results are excluded. No prospective rule was frozen by this review. No model was fitted."
      )
    )
  })
}
