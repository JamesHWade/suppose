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

decision_history_view <- function(page, read = decision_example_read) {
  old <- tryCatch(read("original"), error = function(e) NULL)
  if (is.null(old)) {
    return(list(error = "The original decision could not be verified."))
  }
  if (page != "compare") {
    return(list(original = old))
  }
  new <- tryCatch(
    check_history_correction(old, read("correction")),
    error = function(e) NULL
  )
  if (is.null(new)) {
    return(list(
      original = old,
      error = paste(
        "The correction could not be verified.",
        "Check the snapshot, attempt and result it replaces."
      )
    ))
  }
  list(original = old, correction = new)
}

decision_history_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(
    id = ns("panel"),
    class = "decision-history",
    shiny::tags$summary("Inspect a local decision report"),
    shiny::conditionalPanel(
      "!output.loaded",
      ns = ns,
      shiny::tags$p(
        "Open one synthetic chromatography run. Use the receipt saved at decision time, before the correction."
      ),
      shiny::fileInput(
        ns("report"),
        "Decision history (.json)",
        accept = ".json"
      ),
      shiny::fileInput(
        ns("receipt"),
        "Separate decision receipt (.json)",
        accept = ".json"
      ),
      shiny::actionButton(
        ns("open"),
        "Open report",
        class = "btn-sm btn-primary"
      ),
      shiny::tags$p(
        role = "alert",
        shiny::textOutput(ns("notice"), inline = TRUE)
      )
    ),
    shiny::uiOutput(ns("case"))
  )
}

decision_history_server <- function(id, read = decision_example_read) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    view <- shiny::reactiveVal(NULL)
    local_reader <- shiny::reactiveVal(NULL)
    notice <- shiny::reactiveVal("")
    output$notice <- shiny::renderText(notice())
    output$loaded <- shiny::reactive(!is.null(view()))
    shiny::outputOptions(output, "loaded", suspendWhenHidden = FALSE)
    load <- function(page) {
      result <- decision_history_view(page, local_reader() %||% read)
      view(c(list(page = page), result))
    }
    shiny::observeEvent(input$open, {
      view(NULL)
      local_reader(NULL)
      if (is.null(input$report) || is.null(input$receipt)) {
        notice("Select both the report and its separate receipt.")
        return()
      }
      reader <- tryCatch(
        decision_report_reader(input$report$datapath, input$receipt$datapath),
        error = function(e) NULL
      )
      if (is.null(reader)) {
        notice(paste(
          "The original decision could not be verified.",
          "Check the report format, scope and decision digest against the separate receipt."
        ))
        return()
      }
      notice("")
      local_reader(reader)
      load("original")
    })
    shiny::observeEvent(input$example, {
      local_reader(NULL)
      load("original")
    })
    shiny::observeEvent(input$close, {
      view(NULL)
      local_reader(NULL)
      notice("")
    })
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
            "No decision to inspect yet. This view leaves your inquiry unchanged."
          ),
          button("example", "Try the simulated chromatography case")
        ))
      }
      result <- view()
      example <- is.null(local_reader())
      shiny::tagList(
        shiny::tags$p(
          class = "decision-kicker",
          if (example) {
            "Simulated chromatography \u00b7 Example"
          } else {
            "Simulated chromatography \u00b7 Local report"
          }
        ),
        if (!is.null(result$original)) {
          decision_history_summary(result$original, result$correction, example)
        },
        if (!is.null(result$error)) {
          shiny::tagList(
            shiny::tags$p(role = "alert", result$error),
            if (example) button("retry", "Try reading again")
          )
        },
        if (!is.null(result$original)) {
          if (result$page == "compare") {
            button("back", "At the decision")
          } else {
            button("compare", "Compare correction")
          }
        },
        button("close", if (example) "Close example" else "Close report")
      )
    })
  })
}

decision_option <- function(id) {
  switch(
    id,
    accept_method = "Accept the method",
    review_evidence = "Review the evidence",
    revise_method = "Revise the method",
    id
  )
}

decision_history_summary <- function(old, new, example = FALSE, review = NULL) {
  tag <- shiny::tags
  decision <- old$decision
  comparing <- !is.null(new)
  missing <- function(x) {
    if (is.null(x)) {
      return("Not reported")
    }
    if (!length(x)) {
      return("None")
    }
    paste(x, collapse = ", ")
  }
  row <- function(label, value, corrected) {
    tag$tr(
      tag$th(scope = "row", label),
      tag$td(value),
      if (comparing) tag$td(corrected)
    )
  }
  shiny::tagList(
    tag$h3(decision_option(decision$choice)),
    tag$p(decision$reason),
    if (!example) {
      shiny::tagList(
        tag$p(
          tag$strong("Options considered"),
          tag$br(),
          paste(
            vapply(decision$alternatives, decision_option, ""),
            collapse = " \u00b7 "
          )
        ),
        if (is.null(review)) {
          tag$p(
            "The decision and its evidence references match the receipt offline. Live access was not checked. ",
            "The receipt does not cover readings, run times or corrections."
          )
        }
      )
    },
    tag$table(
      class = "decision-readings",
      tag$thead(tag$tr(
        tag$th(scope = "col", "Criterion"),
        tag$th(scope = "col", "At the decision"),
        if (comparing) tag$th(scope = "col", "After correction")
      )),
      tag$tbody(
        row(
          if (example) "B resolution (minimum 1.5)" else "B resolution",
          old$original_resolution_b,
          tag$strong(new$corrected_resolution_b)
        ),
        if (example) row("C assignment", "Missing", "Missing"),
        if (!is.null(review)) {
          row(
            "Missing assignments",
            missing(review$missing),
            missing(review$corrected)
          )
        },
        row(
          "Method acceptance",
          decision_acceptance[[old$original_acceptance]],
          decision_acceptance[[new$corrected_acceptance]]
        )
      )
    ),
    if (example && comparing) {
      tag$p(
        "The corrected resolution falls below 1.5. C still has no assignment."
      )
    },
    if (!example && comparing) {
      tag$p(
        "The correction refers to the same attempt. The original choice used the earlier snapshot. ",
        if (is.null(review)) {
          "The report omits individual assignments after correction."
        }
      )
    },
    if (is.null(review)) decision_history_timing(old, example),
    decision_history_references(old, new)
  )
}

decision_history_references <- function(old, new, preview = FALSE) {
  tag <- shiny::tags
  d <- old$decision
  input <- d$inputs[[1]]
  member <- d$evidence$members[[1]]
  reference <- function(label, id) {
    tag$div(tag$dt(label), tag$dd(tag$code(id)))
  }
  snapshot <- function(label, x, result) {
    m <- x$members[[1]]
    shiny::tagList(
      reference(paste(label, "snapshot"), x$snapshot_id),
      reference("Snapshot digest", x$snapshot_sha256),
      reference("Observation", m$observation_id),
      reference("Observation input digest", m$input_sha256),
      reference("Evidence digest", m$evidence_sha256),
      reference("Assessment digest", m$assessment_sha256),
      if (!is.null(result)) reference(paste(label, "result"), result)
    )
  }
  tag$details(
    tag$summary(
      if (preview) {
        "All decision and evidence references"
      } else {
        "Evidence references"
      }
    ),
    tag$dl(
      if (preview) reference("Format", d$version),
      reference("Planner", d$scope$planner),
      reference("Campaign", d$scope$campaign_id),
      reference("Campaign revision", d$scope$campaign_revision),
      reference("Intent revision", d$scope$intent_revision),
      reference("Action", d$scope$action_id),
      reference("Decision", d$scope$decision_id),
      reference("Decision revision", d$scope$decision_revision),
      reference("Decision digest", old$decision_sha256),
      reference("Policy", d$policy),
      reference("Choice", d$choice),
      if (preview) {
        lapply(d$alternatives, function(x) reference("Alternative", x))
      },
      reference("Origin", d$origin),
      reference("Contract", d$evidence$contract_id),
      reference("Experiment", input$experiment_id),
      reference("Experiment input digest", input$experiment_input_sha256),
      reference("Attempt", member$attempt_id),
      reference("Attempt revision", member$attempt_revision),
      reference("Attempt input digest", input$attempt_input_sha256),
      snapshot(
        if (preview) "Corrected" else "Original",
        d$evidence,
        old$original_result
      ),
      if (!is.null(new)) {
        shiny::tagList(
          snapshot("Corrected", new$correction, new$corrected_result),
          reference("Replaces", new$supersedes_result)
        )
      }
    )
  )
}

decision_history_timing <- function(old, example = FALSE, expanded = FALSE) {
  tag <- shiny::tags
  planned <- decision_duration(old$intended)
  actual <- decision_duration(old$actual)
  remaining <- old$decision$remaining_min
  delta <- actual - planned
  tag$details(
    open = if (expanded) NA,
    tag$summary("Planned and actual"),
    tag$p(tag$strong(sprintf(
      "%s minutes planned \u00b7 %s minutes simulated",
      planned,
      actual
    ))),
    if (example) {
      tag$p(
        "The run met the 10-minute limit and missed the 5-minute preference."
      )
    },
    if (delta == 0) {
      tag$p("The duration matched the plan.")
    } else {
      tag$p(sprintf(
        "The run was %s %s %s than planned. Reassess any test that required exactly %s minutes.",
        abs(delta),
        if (abs(delta) == 1) "minute" else "minutes",
        if (delta > 0) "longer" else "shorter",
        planned
      ))
    },
    tag$p(
      tag$strong(
        if (is.null(remaining)) {
          "Remaining time unknown at the decision"
        } else {
          sprintf("%s minutes left at the decision", remaining)
        }
      ),
      tag$br(),
      "Spend unverified. There is no receipt for time used."
    )
  )
}
