batch_comparison_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(
    id = ns("panel"),
    class = "batch-review",
    shiny::tags$summary("Compare complete batches"),
    shiny::uiOutput(ns("context")),
    shiny::uiOutput(ns("history")),
    shiny::uiOutput(ns("simulation")),
    shiny::uiOutput(ns("controls")),
    shiny::div(role = "status", shiny::textOutput(ns("status"))),
    shiny::uiOutput(ns("result"))
  )
}

batch_controls <- function(ns, threshold) {
  field <- function(id, label, value, minimum = 0, maximum = NA, step = NA) {
    shiny::numericInput(
      ns(id),
      label,
      value,
      min = minimum,
      max = maximum,
      step = step,
      width = "100%"
    )
  }
  pair <- function(...) shiny::div(class = "batch-pair", ...)
  cost <- function(split) {
    name <- if (split) "split_cost" else "cost"
    label <- if (split) "Total split cost" else "Total per single-setting batch"
    shiny::tagList(
      shiny::conditionalPanel(
        "input.loss == 'linear'",
        ns = ns,
        field(name, paste(label, "(MPa equivalent)"), 0.01, step = 0.0001)
      ),
      shiny::conditionalPanel(
        "input.loss == 'quadratic'",
        ns = ns,
        field(
          paste0(name, "_squared"),
          paste(label, "(squared MPa equivalent)"),
          NA_real_,
          step = 0.0001
        )
      )
    )
  }
  shiny::tagList(
    shiny::radioButtons(
      ns("loss"),
      "Loss from choosing the wrong cure",
      c("Missed advantage" = "linear", "Squared missed advantage" = "quadratic")
    ),
    shiny::conditionalPanel(
      "input.loss == 'quadratic'",
      ns = ns,
      shiny::tags$p(
        "Larger mistakes carry more weight. Review costs on the squared scale."
      )
    ),
    field(
      "threshold",
      "Required advantage for 160 \u00b0C (MPa)",
      threshold,
      step = 0.1
    ),
    cost(FALSE),
    shiny::checkboxInput(ns("add"), "Add a two-temperature batch"),
    shiny::conditionalPanel(
      "input.add",
      ns = ns,
      pair(
        field("first", "First (\u00b0C)", 140, 140, 160),
        field("n_first", "Preparations", 3, 1, 6, 1)
      ),
      pair(
        field("second", "Second (\u00b0C)", 160, 140, 160),
        field("n_second", "Preparations", 3, 1, 6, 1)
      ),
      shiny::textOutput(ns("count")),
      cost(TRUE)
    ),
    shiny::selectInput(
      ns("cases"),
      "Paired simulations",
      choices = c("1,000" = 1000, "100,000" = 100000, "400,000" = 400000),
      selected = 100000,
      selectize = FALSE
    ),
    shiny::actionButton(
      ns("compare"),
      "Compare with stopping",
      class = "btn-primary"
    )
  )
}

batch_label <- function(r) {
  if (r$id == "stop") {
    return("Stop")
  }
  paste(sprintf("%g at %g \u00b0C", r$repeats, r$temperature), collapse = " + ")
}

batch_table <- function(d, precision = FALSE) {
  tags <- shiny::tags
  labels <- if (precision) {
    c("Batch", "Net vs stop", "Lead over batch")
  } else {
    c("Batch", "Benefit", "Cost", "Net")
  }
  cell <- function(i, text) {
    tags$td(
      tags$span(class = "batch-column", `aria-hidden` = "true", labels[i]),
      tags$span(class = "batch-number", text)
    )
  }
  tags$table(
    class = "decision-readings",
    tags$thead(tags$tr(lapply(labels, function(col) {
      tags$th(scope = "col", col)
    }))),
    tags$tbody(lapply(d$rows, function(r) {
      tags$tr(
        class = if (r$id %in% d$recommended) "batch-best",
        tags$th(scope = "row", batch_label(r)),
        if (precision) {
          shiny::tagList(
            cell(2, sprintf("%.5f \u00b1 %.5f", r$mc_net, r$mc_se)),
            cell(
              3,
              if (r$tied) {
                "Leader"
              } else {
                sprintf("%.5f \u00b1 %.5f", r$gap, r$gap_se)
              }
            )
          )
        } else {
          shiny::tagList(
            cell(2, sprintf("%.5f", r$benefit)),
            cell(3, sprintf("%.5f", r$cost)),
            cell(4, sprintf("%+.5f", r$net))
          )
        }
      )
    }))
  )
}

batch_summary <- function(d) {
  tags <- shiny::tags
  names <- vapply(d$rows, batch_label, "")
  ids <- vapply(d$rows, function(r) r$id, "")
  advice <- if (d$uncertain) {
    "Too close to rank by simulation"
  } else if (identical(d$recommended, "stop")) {
    "Stop for now"
  } else {
    paste("Choose", paste(names[ids %in% d$recommended], collapse = " or "))
  }
  linear <- d$loss == "linear"
  shiny::tagList(
    tags$div(
      class = "decision-trial",
      tags$strong(
        class = "decision-label",
        sprintf("Required advantage \u00b7 %g MPa", d$threshold)
      ),
      tags$h4(advice),
      if (d$uncertain) {
        tags$p(
          "The paired differences do not resolve the lead. Increase simulations or leave the comparison undecided."
        )
      } else if (length(d$recommended) > 1L) {
        tags$p("These batches tie. Choose only one.")
      } else if (d$recommended == "stop") {
        tags$p(
          "No batch improves the expected decision enough to cover its cost."
        )
      }
    ),
    tags$p(
      if (linear) "Exact linear benefit" else "Simulated quadratic benefit",
      sprintf(
        " in %s equivalents. Net is the value of a better decision after cost.",
        d$cost_units
      )
    ),
    batch_table(d),
    if (!is.null(d$separate)) {
      tags$details(
        tags$summary("Why compare them together?"),
        tags$p(sprintf(
          "Scored separately, the groups are worth %.5f and %.5f before cost. Adding them gives %.5f. Their joint benefit is %.5f because both inform one choice.",
          d$separate[1],
          d$separate[2],
          sum(d$separate),
          d$rows[[5]]$benefit
        ))
      )
    },
    tags$details(
      tags$summary("How certain is the ranking?"),
      tags$p(sprintf(
        "%s shared cases, seed %d. Each estimate shows its Monte Carlo standard error after \u00b1. This measures simulation precision. The preparation noise SD is %.3f MPa.",
        format(d$simulations, big.mark = ",", scientific = FALSE),
        d$seed,
        d$noise_sd
      )),
      tags$p(
        "Compare each batch with stopping and the leader. We pool equivalent designs. A lead within 1.96 standard errors of zero leaves the ranking unresolved."
      ),
      batch_table(d, TRUE)
    )
  )
}

batch_comparison_server <- function(id, current, guard, author) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    tags <- shiny::tags
    preview <- shiny::reactiveVal(NULL)
    status <- shiny::reactiveVal("")
    plan <- shiny::reactive({
      entries <- current()$research_designs
      for (entry in rev(entries)) {
        supported <- tryCatch(
          batch_case(current(), entry$id),
          suppose_error = function(e) NULL
        )
        if (!is.null(supported)) return(supported$plan)
      }
      NULL
    })
    output$context <- shiny::renderUI({
      p <- plan()
      if (is.null(p)) {
        return(tags$p(
          "Comparison unavailable. Try the synthetic coating decision below and retain a reviewed choice with a model, noise assumptions and six preparations."
        ))
      }
      d <- p$design
      shiny::tagList(
        tags$strong(
          class = "decision-label",
          "Replay the original coating decision"
        ),
        tags$h4("How should I use six preparations?"),
        tags$p(sprintf(
          "The fitted advantage of 160 over 140 \u00b0C was %.3f MPa. Each cure takes 60 minutes. Compare batches by how much they improve the choice of cure.",
          d$current$contrast_mean
        )),
        tags$details(
          tags$summary("Original review and assumptions"),
          tags$p(sprintf("Original choice %s. %s", p$choice, p$reason)),
          tags$p(d$preference),
          tags$p(sprintf(
            "Model %s (%s). Independent preparations share a fitted response and noise scale. Check feasibility before saving.",
            d$model,
            substr(d$fit_id, 1, 8)
          )),
          tags$p(d$rationale),
          tags$p(
            "The two temperatures share model uncertainty. A repeat reading on the same specimen is not another independent preparation."
          )
        ),
        if (length(current()$review_evidence)) {
          tags$p(
            "Later readings stay in history. Review repeats, the fit and remaining resources before planning today."
          )
        }
      )
    })
    output$controls <- shiny::renderUI({
      p <- plan()
      if (!is.null(p)) batch_controls(ns, p$design$threshold)
    })
    output$count <- shiny::renderText({
      n <- input$n_first + input$n_second
      if (isTRUE(n > 6)) {
        sprintf("%g requested, 6 available", n)
      } else if (length(n)) {
        sprintf("%g of 6 independent preparations", n)
      }
    })
    settings <- shiny::reactive({
      linear <- identical(input$loss, "linear")
      list(
        plan_id = plan()$id,
        threshold = input$threshold,
        loss = input$loss,
        simulations = as.numeric(input$cases),
        cost = if (linear) input$cost else input$cost_squared,
        cost_units = if (linear) "MPa" else "MPa^2",
        split = if (isTRUE(input$add)) {
          list(
            temperature = c(input$first, input$second),
            repeats = c(input$n_first, input$n_second),
            cost = if (linear) input$split_cost else input$split_cost_squared
          )
        }
      )
    })
    clear <- function(text) {
      preview(NULL)
      status(text)
    }
    shiny::observeEvent(
      list(settings(), current()),
      {
        if (!is.null(preview())) {
          clear("Comparison changed. Compare again before saving.")
        }
      },
      ignoreInit = TRUE,
      priority = 10
    )
    shiny::observeEvent(input$compare, {
      clear("")
      tryCatch(
        {
          guard()
          values <- settings()
          d <- do.call(compare_batches, c(list(x = current()), values))
          preview(list(d = d, values = values))
        },
        error = function(e) {
          clear(paste(
            "Comparison unavailable.",
            cli::ansi_strip(conditionMessage(e))
          ))
        }
      )
    })
    output$status <- shiny::renderText(status())
    output$result <- shiny::renderUI({
      d <- shiny::req(preview())$d
      choices <- stats::setNames(
        vapply(d$rows, function(r) r$id, ""),
        vapply(d$rows, batch_label, "")
      )
      shiny::tagList(
        batch_summary(d),
        shiny::selectInput(
          ns("choice"),
          "My choice",
          c("Choose one" = "", choices),
          selectize = FALSE
        ),
        shiny::uiOutput(ns("tradeoff")),
        shiny::textAreaInput(
          ns("reason"),
          "Why choose this option?",
          width = "100%"
        ),
        shiny::checkboxInput(
          ns("confirmed"),
          "I reviewed costs, feasibility, simulation precision and independent preparations."
        ),
        shiny::actionButton(
          ns("save"),
          "Save batch review",
          class = "btn-primary"
        ),
        shiny::actionButton(ns("cancel"), "Cancel"),
        tags$p(
          "Saving records the choice here. It sends nothing to the planner or lab."
        )
      )
    })
    output$tradeoff <- shiny::renderUI({
      d <- shiny::req(preview())$d
      idx <- match(
        shiny::req(input$choice),
        vapply(d$rows, function(r) r$id, "")
      )
      if (!is.na(idx) && !d$uncertain && !d$rows[[idx]]$tied) {
        top <- max(vapply(d$rows, function(r) r$net, 0))
        tags$p(sprintf(
          "This choice gives up %.5f %s equivalent compared with the recommendation.",
          top - d$rows[[idx]]$net,
          d$cost_units
        ))
      }
    })
    shiny::observeEvent(
      input$cancel,
      clear("Comparison canceled. No choice saved.")
    )
    shiny::observeEvent(input$save, {
      p <- shiny::req(preview())
      tryCatch(
        {
          guard()
          if (!identical(settings(), p$values)) {
            abort_suppose("Compare again before saving.", "stale")
          }
          current(record_batch_choice(
            current(),
            p$d,
            input$choice,
            author(),
            input$reason,
            input$confirmed
          ))
          clear("Batch review saved. No experiment scheduled.")
        },
        error = function(e) status(cli::ansi_strip(conditionMessage(e)))
      )
    })
    simulation_server(input, output, session, current, guard)
    output$history <- shiny::renderUI(lapply(
      rev(current()$batch_reviews),
      function(e) {
        d <- e$comparison
        r <- Filter(function(r) r$id == e$choice, d$rows)[[1]]
        tags$details(
          tags$summary(paste("Saved choice", batch_label(r))),
          tags$p(sprintf("%s \u00b7 %s", e$author, e$reason)),
          tags$p(sprintf(
            "Original review %s \u00b7 %s",
            substr(d$plan_id, 1, 8),
            e$created_at
          )),
          batch_summary(d)
        )
      }
    ))
  })
}
