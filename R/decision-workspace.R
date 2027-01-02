# The workspace and the advanced forms share one record and one write guard.
# Quick comparisons apply only to their respective worked examples.
workspace_example_link <- function() {
  shiny::tags$a(
    href = "?suppose_example=regression",
    target = "_blank",
    rel = "noopener",
    class = "btn btn-outline-primary",
    "Try the coating decision"
  )
}

workspace_button <- function(
  action,
  label,
  value = "",
  key = "",
  class = "",
  pressed = NULL
) {
  shiny::tags$button(
    type = "button",
    class = class,
    `data-study` = action,
    `data-value` = value,
    `data-key` = key,
    `aria-pressed` = if (!is.null(pressed)) tolower(as.character(pressed)),
    label
  )
}

workspace_latest <- function(entries) {
  if (length(entries)) entries[[length(entries)]]
}

workspace_sections <- function(x, connected) {
  if (migration_example(x)) {
    return("migration")
  }
  if (!coating_example(x)) {
    return("start")
  }
  plan <- workspace_latest(x$research_designs)
  c(
    "decision",
    if (
      any(vapply(
        x$research_designs,
        function(p) p$choice == "low-6",
        logical(1)
      ))
    ) {
      "evidence"
    },
    if (
      !is.null(plan) &&
        tryCatch(
          {
            batch_case(x, plan$id)
            TRUE
          },
          suppose_error = function(e) FALSE
        )
    ) {
      "batches"
    },
    if (
      connected &&
        any(vapply(x$batch_reviews, function(e) e$choice != "stop", logical(1)))
    ) {
      "simulation"
    }
  )
}

workspace_landing <- function(x, connected) {
  pages <- workspace_sections(x, connected)
  last <- workspace_latest(x$batch_reviews)
  if ("simulation" %in% pages && last$choice != "stop") {
    "simulation"
  } else {
    pages[1]
  }
}

decision_workspace_ui <- function(id) {
  ns <- shiny::NS(id)
  t <- shiny::tags
  panel <- function(page, ...) t$section(`data-page` = page, hidden = NA, ...)
  card <- function(...) t$div(class = "sheet", ...)
  side <- function(...) t$aside(class = "sheet next-step", ...)
  t$div(
    id = ns("workspace"),
    hidden = NA,
    t$header(t$div(
      class = "study-bar",
      t$strong(
        class = "brand",
        t$img(src = "suppose-brand/suppose-logo.png", alt = ""),
        "Suppose"
      ),
      t$span(
        class = "project",
        shiny::textOutput(ns("project"), inline = TRUE)
      ),
      workspace_button(
        "close",
        shiny::tagList(shiny::icon("comment"), "Conversation")
      ),
      workspace_button(
        "history",
        shiny::tagList(shiny::icon("clock-rotate-left"), "History")
      ),
      t$span(id = ns("record_slot")),
      shiny::conditionalPanel(
        "output.can_save",
        ns = ns,
        shiny::downloadButton(ns("save_file"), "Save file")
      )
    )),
    t$main(
      shiny::uiOutput(ns("heading")),
      t$div(role = "status", shiny::textOutput(ns("message"))),
      panel(
        "start",
        card(
          t$h2("Bring a question or try an example"),
          t$p(
            "Use the conversation for a new question. Open Record for your methods, history and files."
          ),
          workspace_button(
            "close",
            "Continue in conversation",
            class = "primary"
          ),
          workspace_example_link(),
          workspace_button("demo", "Explore a chromatography example")
        )
      ),
      panel(
        "decision",
        t$div(
          class = "study-grid",
          card(shiny::uiOutput(ns("decision"))),
          side(
            shiny::uiOutput(ns("next_decision")),
            shiny::uiOutput(ns("planner"))
          )
        )
      ),
      panel(
        "evidence",
        t$div(
          class = "study-grid",
          card(shiny::uiOutput(ns("evidence_history"))),
          side(
            t$h2("Review a report"),
            t$div(role = "status", shiny::textOutput(ns("evidence_status"))),
            shiny::conditionalPanel(
              "output.has_review",
              ns = ns,
              shiny::uiOutput(ns("report_form"))
            )
          )
        )
      ),
      panel(
        "batches",
        t$div(
          class = "study-grid",
          card(shiny::uiOutput(ns("scores"))),
          side(shiny::uiOutput(ns("cost")), shiny::uiOutput(ns("next_batch")))
        )
      ),
      panel(
        "simulation",
        t$div(
          class = "study-grid",
          card(shiny::uiOutput(ns("simulation"))),
          side(
            shiny::uiOutput(ns("request_choice")),
            t$div(role = "status", shiny::textOutput(ns("request_notice"))),
            shiny::uiOutput(ns("request_preview"))
          )
        )
      ),
      panel("migration", migration_ui(ns("migration"))),
      panel("history", shiny::uiOutput(ns("history")))
    )
  )
}

workspace_heading <- function(page, pages) {
  t <- shiny::tags
  titles <- c(
    migration = "Launch, pilot or defer?",
    start = "What do you want to find out?",
    decision = "Is the hotter cure worth it?",
    evidence = "What changed in the lab?",
    batches = "How should we use six preparations?",
    simulation = "Did the planner get my results?",
    history = "What changed after the decision?"
  )
  subtitles <- c(
    migration = "April decision \u00b7 80 eligible accounts \u00b7 $5,000 offer \u00b7 60 days",
    start = "Choose where to begin.",
    decision = "140 \u00b0C or 160 \u00b0C \u00b7 60 minutes per cure \u00b7 Six independent preparations",
    evidence = "Synthetic coating reports \u00b7 Strength in MPa",
    batches = "Original decision replay \u00b7 Later readings excluded",
    simulation = "Separate synthetic campaign \u00b7 Simulator only",
    history = "Simulated chromatography \u00b7 Decisions and evidence"
  )
  icons <- c(
    decision = "file-lines",
    evidence = "flask",
    batches = "chart-column",
    simulation = "wave-square"
  )
  shiny::tagList(
    t$span(
      class = "eyebrow",
      switch(
        page,
        start = "Suppose",
        history = "Decision history",
        migration = "Synthetic migration service",
        "Synthetic coating study"
      )
    ),
    t$h1(tabindex = "-1", titles[[page]]),
    t$p(subtitles[[page]]),
    t$nav(
      `aria-label` = "Study sections",
      if (page == "history") {
        workspace_button("back", "Back to inquiry")
      } else if (!page %in% c("start", "migration")) {
        lapply(pages, function(p) {
          workspace_button(
            "page",
            shiny::tagList(
              shiny::icon(icons[[p]]),
              paste0(toupper(substr(p, 1, 1)), substring(p, 2))
            ),
            p,
            pressed = page == p
          )
        })
      }
    )
  )
}

workspace_history <- function(compare, x) {
  v <- decision_history_view(if (compare) "compare" else "original")
  t <- shiny::tags
  old <- v$original
  if (is.null(old)) {
    return(t$p(role = "alert", v$error))
  }
  times <- c(
    Preferred = 5,
    Planned = old$intended[[1]]$value,
    Simulated = old$actual[[1]]$value,
    Limit = 10
  )
  t$div(
    class = "study-grid",
    t$div(
      class = "sheet",
      t$span(class = "eyebrow", "Bundled example"),
      if (!is.null(v$error)) t$p(role = "alert", v$error),
      decision_history_summary(old, v$correction, example = TRUE),
      workspace_button(
        "compare",
        if (compare) "At the decision" else "Compare correction",
        class = "primary"
      ),
      if (length(x$research_designs)) {
        t$details(
          t$summary("Saved choices in your inquiry"),
          lapply(rev(x$research_designs), function(p) {
            t$p(paste(workspace_label(p$choice), p$reason, sep = " \u00b7 "))
          }),
          lapply(rev(x$batch_reviews), function(e) {
            t$p(paste(
              batch_label(selected_batch(e)),
              e$reason,
              sep = " \u00b7 "
            ))
          }),
          t$p("Open Record for assumptions and the full revision history.")
        )
      }
    ),
    t$aside(
      class = "sheet next-step",
      t$span(class = "eyebrow", "Time per run"),
      t$h2("Did we meet the limit?"),
      lapply(names(times), function(label) {
        t$div(
          class = "duration",
          label,
          t$span(t$i(style = sprintf("width:%g%%", 10 * times[[label]]))),
          t$b(paste(times[[label]], "min"))
        )
      }),
      t$p(
        "Within the limit. Four minutes above preference and one minute longer than planned."
      ),
      t$hr(),
      t$strong(sprintf(
        "%g minutes left at the decision",
        old$decision$remaining_min
      )),
      t$p("Spend unverified. There is no receipt for time used."),
      workspace_button("report", "Open a local report in Record")
    )
  )
}

decision_workspace_server <- function(id, current, guard, author) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- shiny::tags
    connected <- !is.null(session$userData$suppose_planner)
    pages <- shiny::reactive(workspace_sections(current(), connected))
    plan <- shiny::reactive(workspace_latest(current()$research_designs))
    page <- shiny::reactiveVal("start")
    prior_page <- shiny::reactiveVal(NULL)
    threshold <- shiny::reactiveVal(7)
    setups <- shiny::reactiveVal(1)
    selected <- shiny::reactiveVal(NULL)
    reviewing <- shiny::reactiveVal(FALSE)
    editing <- shiny::reactiveVal(FALSE)
    compare <- shiny::reactiveVal(FALSE)
    example <- shiny::reactiveVal(FALSE)
    history <- connected_history(session, current)
    session$userData$clear_history <- history$clear
    session$userData$review_for_download <- history$download
    message <- shiny::reactiveVal("")
    follow <- shiny::reactiveVal(NULL)
    reset <- function() {
      selected(NULL)
      reviewing(FALSE)
      message("")
    }
    show <- function(name, demo = FALSE) {
      shiny::req(name %in% c(pages(), "history"))
      reset()
      compare(FALSE)
      example(demo)
      history$clear()
      if (name == "history" && !demo) {
        history$load()
      }
      if (name == "history" && page() != "history") {
        prior_page(page())
      }
      page(name)
      session$sendCustomMessage("suppose-study", name)
    }
    # Reopening the same inquiry must also reset the picker and cached receipt.
    openings <- shiny::reactiveVal(0L)
    simulation_record <- shiny::reactive({
      openings()
      current()
    })
    open <- function(show_panel = TRUE) {
      entries <- current()$batch_reviews
      follow(if (length(entries) == 1) entries[[1]]$id)
      openings(shiny::isolate(openings()) + 1L)
      threshold(7)
      setups(1)
      editing(FALSE)
      if (show_panel) show(workspace_landing(current(), connected))
    }
    shiny::observeEvent(input$open, open())
    shiny::observeEvent(input$history_open, show("history"))
    shiny::observeEvent(input$chromatography, show("history", demo = TRUE))
    shiny::observeEvent(input$closed, history$clear())
    session$userData$workspace_restored <- function() {
      history$clear()
      if ("decision" %in% pages()) {
        shinychat::chat_drawer_hide("inquiry", session = session$rootScope())
        open(is.null(inquiry_opening(current())))
      }
    }
    shiny::observeEvent(
      current(),
      {
        history$clear()
        reset()
        if (!page() %in% c(pages(), "history")) {
          page(pages()[1])
          session$sendCustomMessage("suppose-study", "close")
        }
      },
      priority = 30,
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )
    if (coating_example(shiny::isolate(current()))) {
      shiny::isolate(open(is.null(inquiry_opening(current()))))
    }
    planner_review_server(input, output, session, current, guard, function() {
      if (!editing() && page() == "decision") plan()$id
    })
    review_evidence_server(
      input,
      output,
      session,
      current,
      guard,
      compact = TRUE
    )
    simulation_server(input, output, session, simulation_record, guard, follow)
    migration_server(
      "migration",
      current,
      guard,
      author,
      shiny::reactive({
        openings()
        page() == "migration"
      })
    )
    output$can_save <- shiny::reactive(!is.null(current()))
    shiny::outputOptions(output, "can_save", suspendWhenHidden = FALSE)
    output$project <- shiny::renderText(
      if (page() == "history" && example()) {
        "Chromatography example"
      } else {
        current()$record_id %||% "New inquiry"
      }
    )
    output$heading <- shiny::renderUI(workspace_heading(page(), pages()))
    output$message <- shiny::renderText(message())
    output$history <- shiny::renderUI({
      if (example()) {
        workspace_history(compare(), current())
      } else {
        history_workspace(
          history$state(),
          ns,
          !is.null(session$userData$offline_review)
        )
      }
    })
    shiny::outputOptions(output, "history", suspendWhenHidden = FALSE)
    output$decision_preview <- shiny::renderUI({
      reassessment_preview(history$recording$preview())
    })
    editable <- shiny::reactive(is.null(plan()) || editing())
    design <- shiny::reactive({
      shiny::req("decision" %in% pages())
      if (editable()) {
        workspace_design(current(), threshold())
      } else {
        shiny::req("batches" %in% pages())
        plan()$design
      }
    })
    batches <- shiny::reactive({
      shiny::req("batches" %in% pages())
      workspace_batches(current(), setups())
    })
    output$decision <- shiny::renderUI({
      if (!editable() && !"batches" %in% pages()) {
        return(t$p("See the original design and assumptions in Record."))
      }
      tryCatch(
        workspace_decision(design(), editable()),
        suppose_error = function(e) {
          t$p("Review the model and settings in Record.")
        }
      )
    })
    output$next_decision <- shiny::renderUI({
      shiny::req(page() == "decision")
      if (editable()) {
        return(tryCatch(
          shiny::tagList(
            workspace_review(ns, design(), selected(), reviewing(), FALSE),
            if (editing()) workspace_button("edit", "Return to saved decision")
          ),
          suppose_error = function(e) NULL
        ))
      }
      p <- plan()
      shiny::tagList(
        t$span(class = "eyebrow", "Saved decision"),
        t$h2(workspace_label(p$choice)),
        t$p(p$reason),
        t$p(paste("Reviewed by", p$author)),
        workspace_button("edit", "Try another threshold"),
        if ("batches" %in% pages()) {
          workspace_button(
            "page",
            "Compare batches",
            "batches",
            class = "primary"
          )
        },
        if (!connected) t$p("Local record only. Use Save file before closing.")
      )
    })
    output$scores <- shiny::renderUI({
      shiny::req(page() == "batches")
      workspace_scores(batches(), selected())
    })
    output$cost <- shiny::renderUI({
      t$div(
        t$div(
          class = "desktop-cost",
          t$span(class = "eyebrow", "Cost of the split"),
          t$h2("Include a second setup?"),
          workspace_switch(
            "setups",
            c("One setup", "Two setups"),
            1:2,
            setups()
          )
        ),
        t$div(class = "spread", "Single batch", t$b("0.01000")),
        t$div(
          class = "spread",
          "Split batch",
          t$b(sprintf("%.5f", 0.01 * setups()))
        ),
        t$p("Costs in MPa equivalent. Use Record for other settings."),
        t$hr()
      )
    })
    output$next_batch <- shiny::renderUI({
      shiny::req(page() == "batches")
      shiny::tagList(
        workspace_review(
          shiny::NS(ns("batch")),
          batches(),
          selected(),
          reviewing(),
          TRUE
        ),
        if (length(current()$batch_reviews)) {
          t$details(
            t$summary("Saved batch decisions"),
            lapply(rev(current()$batch_reviews), function(e) {
              t$p(paste(
                batch_label(selected_batch(e)),
                e$reason,
                sep = " \u00b7 "
              ))
            })
          )
        }
      )
    })

    # A button belongs to the exact calculation shown. Invalidate both the
    # choice and confirmation when the record or comparison changes.
    act <- function(a) {
      if (a$action == "page") {
        return(show(a$value))
      }
      if (a$action == "history") {
        return(show("history"))
      }
      if (a$action == "demo") {
        return(show("history", demo = TRUE))
      }
      if (a$action %in% c("select-history", "more-history", "offline-review")) {
        shiny::req(page() == "history", !example())
        message("")
        return(history$load(a$action, a$value, a$key))
      }
      if (
        a$action %in%
          c("preview-decision", "cancel-decision", "record-decision")
      ) {
        shiny::req(page() == "history", !example())
        notice <- history$recording$act(a)
        if (!is.null(notice)) {
          message(notice)
        }
        return()
      }
      if (a$action == "report") {
        session$sendCustomMessage("suppose-study", "close")
        shinychat::chat_drawer_show("inquiry", session = session$rootScope())
        return(session$sendCustomMessage(
          "suppose-open-section",
          "decision-panel"
        ))
      }
      if (a$action == "back") {
        return(show(
          if (isTRUE(prior_page() %in% pages())) prior_page() else pages()[1]
        ))
      }
      if (a$action == "compare") {
        return(compare(!compare()))
      }
      if (a$action == "edit") {
        reset()
        editing(!editing())
        return()
      }
      if (a$action == "threshold" && a$value %in% c("7", "8")) {
        reset()
        return(threshold(as.numeric(a$value)))
      }
      if (a$action == "setups" && a$value %in% c("1", "2")) {
        reset()
        return(setups(as.numeric(a$value)))
      }
      batch <- page() == "batches"
      shiny::req(batch || (page() == "decision" && editable()))
      d <- if (batch) batches() else design()
      if (a$action == "cancel") {
        return(reviewing(FALSE))
      }
      if (!identical(a$key, d$id)) {
        reset()
        return(message("The comparison changed. Choose again."))
      }
      if (a$action == "choose") {
        reset()
        options <- if (batch) {
          c("low-6", "high-6", "split", "stop")
        } else {
          c("low-6", "high-6", "none")
        }
        shiny::req(a$value %in% options)
        return(selected(a$value))
      }
      shiny::req(selected())
      if (a$action == "review") {
        return(reviewing(TRUE))
      }
      shiny::req(a$action == "commit", reviewing())
      confirmed <- if (batch) input[["batch-confirmed"]] else input$confirmed
      reason <- if (batch) input[["batch-reason"]] else input$reason
      if (!isTRUE(confirmed) || !nzchar(trimws(reason %||% ""))) {
        return(message("Enter a reason and confirm your review first."))
      }
      guard()
      if (batch) {
        x <- record_batch_choice(
          current(),
          d,
          selected(),
          author(),
          reason,
          confirmed
        )
        saved <- workspace_latest(x$batch_reviews)
        follow(saved$id)
        current(x)
        show(
          if (saved$choice != "stop" && connected) "simulation" else "batches"
        )
      } else {
        current(record_research_design(
          current(),
          d,
          selected(),
          author(),
          reason,
          confirmed
        ))
        editing(FALSE)
        show("decision")
      }
    }
    shiny::observeEvent(input$action, {
      tryCatch(act(input$action), suppose_error = function(e) {
        message(cli::ansi_strip(conditionMessage(e)))
      })
    })
  })
}
