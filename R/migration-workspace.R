migration_labels <- c(
  orders = "Order cohort",
  roster = "Roster audit",
  call = "Team call",
  launch = "Launch",
  pilot = "Pilot",
  defer = "Defer"
)

migration_ui <- function(id) {
  ns <- shiny::NS(id)
  t <- shiny::tags
  pick <- function(name, label, values) {
    shiny::selectInput(ns(name), label, values, selectize = FALSE)
  }
  t$div(
    class = "study-grid",
    t$section(
      class = "sheet",
      shiny::uiOutput(ns("context")),
      shiny::uiOutput(ns("results")),
      t$div(role = "status", shiny::textOutput(ns("status"))),
      shiny::uiOutput(ns("saved"))
    ),
    t$aside(
      class = "sheet next-step",
      t$h2("What would you check first?"),
      t$p(
        "Try a 30-point penalty and 0.25 points per hour. Then change one assumption and compare again."
      ),
      pick(
        "staffed",
        "Chance of staffing 20 slots",
        c(
          "90% (assumed)" = "0.9",
          "75% (assumed)" = "0.75",
          "No supported staffing model" = "unknown"
        )
      ),
      shiny::numericInput(
        ns("penalty"),
        "Penalty for launching short of staff (points)",
        30,
        min = 0
      ),
      pick(
        "price",
        "Cost of one staff hour",
        c(
          "No agreed tradeoff" = "unknown",
          "0.25 points" = "0.25",
          "1 point" = "1"
        )
      ),
      shiny::numericInput(
        ns("hours"),
        "Staff hours left for one check",
        2,
        min = 0
      ),
      pick("accounts", "Fresh accounts for an order check", c("10", "20")),
      shiny::textInput(
        ns("owner"),
        "Whose preferences?",
        "Tutorial product lead"
      ),
      shiny::textAreaInput(
        ns("why"),
        "Why these tradeoffs?",
        "Reward reach, cover pilot setup and protect against overbooking.",
        rows = 3
      ),
      shiny::actionButton(
        ns("compare"),
        "Compare with deciding now",
        class = "btn-primary full"
      )
    )
  )
}

migration_context <- function(x) {
  t <- shiny::tags
  rate <- x$rates[[2]]$result$offers[[1]]
  shiny::tagList(
    t$h2("Two claims about one offer"),
    t$p(
      t$strong("Adoption. "),
      sprintf(
        "%d of %d accounts paid. How likely is a purchase rate of at least 20%%?",
        rate$events,
        rate$trials
      )
    ),
    t$p(
      t$strong("Capacity. "),
      "Can the team staff 20 slots? The staffing estimate is an assumption. The order count tells us nothing about staff availability in this example."
    ),
    t$details(
      t$summary("How the team values the options"),
      t$p(
        "If adoption reaches the target, launch earns 12 points and a small pilot earns 6. Below target they earn 5 and \u22122. Defer earns zero either way."
      ),
      t$p(
        "Launching without enough staff incurs the penalty. A separate team can run the pilot. Points express the product lead's preferences."
      ),
      t$p(
        "Both claims concern the same offer. We assume independent staffing and demand. Only the paid pilot updates adoption. Interviews, price scenarios and later forecasts are excluded."
      ),
      t$p(
        "The order check takes 60 days. We assume waiting costs nothing. Revisit this comparison if timing matters or if demand affects staffing."
      )
    )
  )
}

migration_names <- function(ids) paste(migration_labels[ids], collapse = " or ")

migration_conclusion <- function(d) {
  switch(
    d$status,
    infeasible = "Decide now. No check fits the hours left.",
    missing_model = "No ranking. Supply a staffing probability and a model for how a warning relates to a shortage.",
    missing_tradeoff = "No net ranking. Agree on the cost of an hour in points.",
    no_net_benefit = "Decide now. No feasible check has a positive net benefit.",
    tie = paste(
      "Tied checks.",
      migration_names(d$recommended),
      "\u2014 choose only one."
    ),
    recommended = paste("Recommended check", migration_names(d$recommended))
  )
}

migration_results <- function(d) {
  t <- shiny::tags
  m <- d$model
  pref <- d$preference
  info <- d$information
  fmt <- function(x) if (is.null(x)) "\u2014" else sprintf("%.2f", x)
  pct <- function(p) if (is.null(p)) "unknown" else sprintf("%.1f%%", 100 * p)
  reference <- function(label, id) {
    shiny::tagList(t$dt(label), t$dd(t$code(id)))
  }
  shiny::tagList(
    t$h3("Decide without another measurement", tabindex = "-1"),
    t$p(sprintf(
      "Chance of meeting the adoption target %s \u00b7 Chance of staffing 20 slots %s",
      pct(m$adoption),
      pct(m$staffed)
    )),
    if (!is.null(info)) {
      t$div(
        class = "migration-points",
        lapply(names(info$current$points), function(id) {
          t$div(
            class = if (id %in% info$current$best) "takeaway",
            t$strong(migration_labels[[id]]),
            t$br(),
            fmt(info$current$points[[id]])
          )
        })
      )
    },
    if (!is.null(info)) {
      t$p(sprintf(
        "Highest expected points now \u00b7 %s",
        migration_names(info$current$best)
      ))
    },
    t$h3("Is another check worth it?"),
    t$p(class = "takeaway", migration_conclusion(d)),
    t$div(
      class = "table-study",
      t$table(
        t$thead(t$tr(lapply(
          c("Check", "Hours", "Gross", "Cost", "Net"),
          t$th
        ))),
        t$tbody(lapply(names(d$rows), function(id) {
          r <- d$rows[[id]]
          t$tr(
            t$th(
              scope = "row",
              migration_labels[[id]],
              if (!r$feasible) t$small("Over budget")
            ),
            t$td(r$hours),
            t$td(fmt(r$gross)),
            t$td(fmt(r$cost)),
            t$td(fmt(r$net))
          )
        }))
      )
    ),
    t$p(
      "Gross points measure the expected reduction in decision loss. Net subtracts the whole check's cost once. A dash means the value is unknown."
    ),
    t$h3("What would change the choice?"),
    if (is.null(info)) {
      t$p(
        "Check staffing before promising a full launch. A pilot limits exposure to shortages. Deferring leaves demand unresolved."
      )
    } else {
      shiny::tagList(
        t$p(sprintf(
          "If we knew adoption fell short, choose %s. If it met the target, choose %s.",
          migration_names(info$below),
          migration_names(info$meets)
        )),
        lapply(info$staffing, function(s) {
          t$p(
            t$strong(paste(s$label, sprintf("(%s)", pct(s$probability)))),
            sprintf(
              " \u00b7 Staffing chance %s. Choose %s.",
              pct(s$staffed),
              migration_names(s$best)
            )
          )
        }),
        t$p(
          "We assume each staffing check flags 90% of shortages and gives a false warning in 10% of cases with enough staff."
        ),
        t$details(
          t$summary("Responses to a fresh order count"),
          t$p(
            "Five fresh accounts per staff hour, observed for 60 days each."
          ),
          lapply(info$orders, function(o) {
            t$p(sprintf(
              "%s \u00b7 Adoption target chance %s \u00b7 %s",
              o$label,
              pct(o$adoption),
              migration_names(o$best)
            ))
          })
        )
      )
    },
    t$details(
      t$summary("Inputs and revision IDs"),
      t$p(pref$author, " \u00b7 ", pref$reason),
      t$p(sprintf(
        "Penalty %g points \u00b7 %s points per hour \u00b7 %g hours left \u00b7 %d fresh accounts",
        pref$penalty,
        fmt(pref$points_per_hour),
        d$design$hours,
        d$design$accounts
      )),
      t$p(m$capacity$author, " \u00b7 ", m$source),
      t$dl(
        reference("Adoption claim", m$claim_id),
        reference("Capacity claim", m$capacity$id),
        reference("Prior belief", m$prior_id),
        reference("Pilot orders", m$cohort_id),
        reference("Rate update", m$update_id),
        reference("Model", m$id),
        reference("Preferences", pref$id)
      )
    )
  )
}

migration_review_form <- function(ns, d, reviewer) {
  t <- shiny::tags
  ids <- names(Filter(\(r) r$feasible, d$rows))
  actions <- c("launch", "pilot", "defer")
  choices <- c(
    "Choose a course" = "",
    stats::setNames(ids, migration_labels[ids]),
    stats::setNames(
      actions,
      paste("No check", migration_labels[actions], sep = " \u00b7 ")
    )
  )
  shiny::tagList(
    t$h3("Your decision"),
    shiny::textInput(ns("reviewer"), "Reviewer", reviewer),
    shiny::selectInput(
      ns("choice"),
      "What will you do?",
      choices,
      selectize = FALSE
    ),
    shiny::textAreaInput(
      ns("reason"),
      "Reason, including any override",
      rows = 2
    ),
    shiny::checkboxInput(
      ns("confirmed"),
      "I reviewed the assumptions, constraints and costs."
    ),
    workspace_button(
      "keep-migration",
      "Keep decision",
      key = d$id,
      class = "primary"
    ),
    t$p("This saves your review in the inquiry. It starts no work.")
  )
}

migration_server <- function(id, current, guard, author, active) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    t <- shiny::tags
    preview <- shiny::reactiveVal(NULL)
    notice <- shiny::reactiveVal("")
    settings <- shiny::reactive({
      optional <- function(value) {
        if (!identical(value, "unknown")) as.numeric(value)
      }
      list(
        penalty = input$penalty,
        points_per_hour = optional(input$price),
        staffed = optional(input$staffed),
        hours = input$hours,
        accounts = as.numeric(input$accounts),
        author = input$owner,
        reason = input$why
      )
    })
    shiny::observeEvent(
      list(current(), active(), settings(), input$edited),
      {
        preview(NULL)
        notice("")
      },
      priority = 20
    )
    output$context <- shiny::renderUI({
      shiny::req(active(), migration_example(current()))
      migration_context(current())
    })
    output$status <- shiny::renderText(notice())
    output$results <- shiny::renderUI({
      d <- shiny::req(preview())
      shiny::tagList(
        migration_results(d),
        migration_review_form(ns, d, author())
      )
    })
    output$saved <- shiny::renderUI({
      shiny::req(active())
      lapply(rev(current()$migration_reviews), function(r) {
        label <- if (r$choice == "none") {
          paste("No check", migration_names(r$action), sep = " \u00b7 ")
        } else {
          migration_names(r$choice)
        }
        t$details(
          t$summary("Saved decision \u00b7 ", label),
          t$p(r$author, " \u00b7 ", r$reason),
          t$p(r$created_at),
          migration_results(r$comparison)
        )
      })
    })
    fail <- function(e) notice(cli::ansi_strip(conditionMessage(e)))
    compare <- function() {
      do.call(compare_migration, c(list(x = current()), settings()))
    }
    shiny::observeEvent(input$compare, {
      shiny::req(active())
      preview(NULL)
      notice("")
      tryCatch(preview(compare()), suppose_error = fail)
    })
    shiny::observeEvent(input$submit, {
      shiny::req(active(), preview())
      review <- input$submit
      tryCatch(
        {
          guard()
          if (
            !identical(preview()$id, review$key) ||
              !identical(preview()$id, compare()$id)
          ) {
            preview(NULL)
            abort_suppose("The comparison changed. Compare again.", "stale")
          }
          choice <- review$choice
          if (
            !rlang::is_string(choice) ||
              !nzchar(choice) ||
              !rlang::is_string(review$reason) ||
              !nzchar(trimws(review$reason))
          ) {
            abort_suppose(
              "Choose a course and explain your decision.",
              "review"
            )
          }
          action <- if (choice %in% c("launch", "pilot", "defer")) choice
          current(record_migration_choice(
            current(),
            preview(),
            if (is.null(action)) choice else "none",
            review$reviewer,
            review$reason,
            action,
            review$confirmed
          ))
        },
        suppose_error = fail
      )
    })
  })
}
