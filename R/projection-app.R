# The drawer panel for comparisons of submodels. The comparison itself runs in R,
# with compare_submodels(). Here a person reads it and records what they decide.
projection_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(
    id = ns("panel"),
    shiny::tags$summary("Smaller versions of a model"),
    shiny::tags$p(
      "See how well a model predicts with fewer predictors, and record what you decide."
    ),
    shiny::uiOutput(ns("body")),
    shiny::tags$div(
      role = "status",
      `aria-live` = "polite",
      shiny::textOutput(ns("status"))
    ),
    shiny::uiOutput(ns("kept"))
  )
}

# A record change invalidates everything read from it, even what stays the same.
# This passes on only a new value, so a form keeps what was typed.
distinct_reactive <- function(read) {
  value <- shiny::reactiveVal(shiny::isolate(read()))
  shiny::observe(value(read()), priority = 10)
  value
}

projection_server <- function(
  id,
  current,
  guard,
  author = function() "You",
  open_worlds = function(model, comparison) NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    status <- shiny::reactiveVal("")
    reviewed <- shiny::reactiveVal(NULL)
    # A comparison that something else in the drawer asked to open.
    asked <- shiny::reactiveVal(NULL)
    # Another conversation starts over, even if it holds the same comparisons.
    shown <- distinct_reactive(function() {
      x <- current()
      list(
        x$revisions[[1]]$claim$id,
        vapply(x$projections, `[[`, character(1), "id")
      )
    })
    shiny::observeEvent(
      shown(),
      {
        status("")
        reviewed(NULL)
        asked(NULL)
      },
      ignoreInit = TRUE
    )
    chosen <- shiny::reactive({
      found <- current()$projections
      shiny::req(length(found) > 0)
      ids <- vapply(found, `[[`, character(1), "id")
      at <- match(input$comparison %||% "", ids)
      found[[if (is.na(at)) length(found) else at]]
    })
    decisions <- shiny::reactive(projection_options(current(), chosen()))
    option <- shiny::reactive(decisions()[[input$decision %||% ""]])

    output$body <- shiny::renderUI({
      shown()
      found <- shiny::isolate(current())$projections
      if (!length(found)) {
        return(shiny::tags$p(
          class = "hint",
          "This record holds no comparison yet. Make one in R with compare_submodels(), and add it with record_projection()."
        ))
      }
      ids <- vapply(found, `[[`, character(1), "id")
      at <- match(shiny::isolate(asked()) %||% "", ids)
      first <- found[[if (is.na(at)) length(found) else at]]
      shiny::tagList(
        if (length(found) > 1L) {
          shiny::selectInput(
            ns("comparison"),
            "Comparison",
            stats::setNames(
              ids,
              vapply(found, projection_title, character(1))
            ),
            selected = first$id,
            selectize = FALSE,
            width = "100%"
          )
        },
        shiny::uiOutput(ns("about")),
        shiny::radioButtons(
          ns("view"),
          "Show",
          projection_views(first),
          inline = TRUE
        ),
        shiny::tags$div(class = "hint", shiny::textOutput(ns("caption"))),
        shiny::plotOutput(ns("plot"), height = "auto"),
        shiny::uiOutput(ns("sizes")),
        shiny::uiOutput(ns("worlds")),
        shiny::tags$h4(class = "record-step-heading", "What do you decide?"),
        shiny::selectInput(
          ns("decision"),
          "Decision",
          projection_decision_choices(
            projection_options(shiny::isolate(current()), first)
          ),
          selectize = FALSE,
          width = "100%"
        ),
        shiny::uiOutput(ns("meaning")),
        shiny::textAreaInput(ns("reason"), "Why?", width = "100%", rows = 2),
        shiny::checkboxInput(
          ns("reviewed"),
          "I reviewed the scores, the predictors that move together, the concerns and the limitations.",
          FALSE,
          width = "100%"
        ),
        shiny::actionButton(ns("keep"), "Keep this decision")
      )
    })
    # The choices depend on the comparison, and on the snapshots in the record.
    # The panel is first drawn with the right ones, because an update that comes
    # before the browser has the controls is lost.
    shiny::observe({
      choices <- projection_decision_choices(decisions())
      selected <- shiny::isolate(input$decision)
      shiny::updateSelectInput(
        session,
        "decision",
        choices = choices,
        selected = if (isTRUE(selected %in% choices)) selected else ""
      )
    })
    shiny::observe({
      views <- projection_views(chosen())
      selected <- shiny::isolate(input$view)
      shiny::updateRadioButtons(
        session,
        "view",
        choices = views,
        selected = if (isTRUE(selected %in% views)) selected else "loss",
        inline = TRUE
      )
    })

    output$about <- shiny::renderUI(projection_about_ui(chosen()))
    plotted <- shiny::reactive({
      p <- chosen()
      view <- input$view %||% "loss"
      if (view == "cost" && is.null(p$costs)) {
        view <- "loss"
      }
      list(plot = plot_projection(p, view), view = view, projection = p)
    })
    output$caption <- shiny::renderText({
      gsub("\n", " ", plotted()$plot$labels$subtitle, fixed = TRUE)
    })
    output$plot <- shiny::renderPlot(
      print(projection_drawer_plot(plotted()$plot, plotted()$view)),
      height = function() {
        projection_plot_height(plotted()$projection, plotted()$view)
      },
      res = 90,
      alt = shiny::reactive(ggplot2::get_alt_text(plotted()$plot))
    )
    output$sizes <- shiny::renderUI(projection_findings_ui(chosen()))
    output$worlds <- shiny::renderUI({
      p <- chosen()
      submodels <- submodels_of(current(), p)
      if (!length(submodels)) {
        return(shiny::tags$p(
          class = "hint",
          "To see what a smaller model predicts, make its snapshot in R with project_submodel(), and add it with record_model_world()."
        ))
      }
      shiny::tagList(
        shiny::tags$h4(
          class = "record-step-heading",
          "See what a smaller model predicts"
        ),
        lapply(submodels, function(w) {
          # The ID is a digest that the seal has checked.
          shiny::tags$button(
            type = "button",
            class = "btn btn-default",
            onclick = sprintf(
              "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
              ns("compare"),
              w$id
            ),
            paste(
              "Compare",
              terms_text(w$selected_terms),
              "with the reference model"
            )
          )
        })
      )
    })
    shiny::observeEvent(input$compare, {
      p <- chosen()
      ids <- vapply(submodels_of(current(), p), `[[`, character(1), "id")
      if (isTRUE(input$compare %in% ids)) {
        open_worlds(p$reference$model_id, input$compare)
      }
    })

    output$meaning <- shiny::renderUI({
      shiny::req(option())
      lapply(
        projection_option_lines(chosen(), option()),
        shiny::tags$p
      )
    })
    # What the person ticked is what they saw then, and nothing typed since.
    payload <- function() {
      list(chosen()$id, input$decision, input$reason, author())
    }
    shiny::observeEvent(input$reviewed, {
      reviewed(if (isTRUE(input$reviewed)) payload())
    })
    shiny::observeEvent(
      list(input$comparison, input$decision, input$reason),
      {
        reviewed(NULL)
        shiny::updateCheckboxInput(session, "reviewed", value = FALSE)
      },
      priority = 100,
      ignoreInit = TRUE
    )
    shiny::observeEvent(input$keep, {
      tryCatch(
        {
          guard()
          form_need(option(), "Choose what you decide first.")
          form_need(input$reason, "Say why you decide this.")
          if (!isTRUE(input$reviewed) || !identical(reviewed(), payload())) {
            abort_suppose(
              "Review the comparison, then tick the box to confirm it.",
              "review"
            )
          }
          current(record_projection(
            current(),
            chosen(),
            selected_size = option()$size,
            reason = input$reason,
            author = author(),
            reviewed = TRUE,
            submodel = option()$submodel
          ))
          reviewed(NULL)
          shiny::updateCheckboxInput(session, "reviewed", value = FALSE)
          status("Decision kept. Earlier decisions stay in the record.")
        },
        error = function(e) status(cli::ansi_strip(conditionMessage(e)))
      )
    })
    output$status <- shiny::renderText(status())
    output$kept <- shiny::renderUI({
      x <- current()
      entries <- lapply(rev(x$projection_choices), function(choice) {
        about <- Find(
          function(p) identical(p$id, choice$projection_id),
          x$projections
        )
        shiny::tags$details(
          shiny::tags$summary(paste(
            choice$author,
            projection_choice_text(choice, about)
          )),
          inquiry_field("Reference model", about$reference$title),
          inquiry_field("Reason", choice$reason),
          inquiry_field("Kept", choice$created_at)
        )
      })
      if (length(entries)) {
        shiny::tagList(
          shiny::tags$h4(
            class = "record-step-heading",
            "Decisions, latest first"
          ),
          entries
        )
      }
    })
    # The panel is drawn when it first opens, and an update that comes before
    # that is lost. So the comparison is also kept until then.
    list(
      open = function(id) {
        asked(id)
        shiny::updateSelectInput(session, "comparison", selected = id)
      }
    )
  })
}

# What was compared, and how it was checked.
projection_about_ui <- function(p) {
  shiny::tagList(
    inquiry_field(
      "Reference model",
      c(
        p$reference$title,
        sprintf(
          "%s (%s), %s observations",
          p$reference$formula,
          p$reference$family,
          format_count(p$reference$rows)
        )
      )
    ),
    shiny::tags$p(projection_validation_text(p)),
    inquiry_field("Diagnostics", projection_diagnostic_lines(p)),
    lapply(p$concerns, function(concern) {
      shiny::tags$p(class = "record-alert", paste("Check:", concern))
    })
  )
}

# What each size loses, and what to keep in mind.
projection_findings_ui <- function(p) {
  shiny::tagList(
    projection_sizes_table(p),
    shiny::tags$p(projection_suggestion_text(p)),
    lapply(p$correlated$pairs, function(pair) {
      shiny::tags$p(
        class = "record-alert",
        sprintf(
          "%s and %s move together (%s %.2f). Either may stand in for the other, whichever the search found first.",
          pair$first,
          pair$second,
          pair$kind,
          pair$value
        )
      )
    }),
    shiny::tags$p(
      class = "hint",
      "Selecting a predictor does not show that it is a cause."
    ),
    shiny::tags$details(
      shiny::tags$summary("Limitations"),
      shiny::tags$ul(lapply(p$limitations, shiny::tags$li))
    )
  )
}

projection_title <- function(projection) {
  v <- projection$validation
  sprintf(
    "%s, leaving out %s (%s)",
    projection$reference$title,
    switch(
      v$fold_basis %||% "loo",
      loo = "one observation at a time",
      group = "whole groups",
      time = "blocks of time",
      folds = "chosen folds"
    ),
    substr(projection$provenance$created_at, 1, 10)
  )
}

projection_views <- function(projection) {
  c(
    "What is lost" = "loss",
    "Whether folds agree" = "ranking",
    if (!is.null(projection$costs)) c("What it costs" = "cost")
  )
}

# No option is selected for the person, not even the suggested one.
projection_decision_choices <- function(options) {
  c(
    "Choose\u2026" = "",
    stats::setNames(
      names(options),
      vapply(options, `[[`, character(1), "label")
    )
  )
}

projection_suggestion_text <- function(projection) {
  size <- projection$suggested_size
  if (is.null(size)) {
    return("projpred suggests no size.")
  }
  sprintf(
    "projpred suggests size %d: %s. That is a rule of thumb, not a decision.",
    as.integer(size),
    terms_text(projection_terms(projection, size))
  )
}

projection_sizes_table <- function(projection) {
  rows <- projection_rows(projection)
  costs <- projection$costs
  head <- c(
    "Size",
    "Adds",
    "Difference (SE)",
    if (!is.null(costs)) "Cost",
    "Folds"
  )
  shiny::tags$table(
    class = "table table-sm projection-sizes",
    shiny::tags$caption(paste0(
      "Difference in expected log predictive density from the reference model",
      if (!is.null(costs)) paste0(", and total cost in ", costs$units),
      ". Folds is the share whose own search had found the term by that size."
    )),
    shiny::tags$thead(shiny::tags$tr(
      lapply(head, function(name) shiny::tags$th(scope = "col", name))
    )),
    shiny::tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      row <- rows[i, ]
      shiny::tags$tr(
        shiny::tags$th(scope = "row", row$size),
        shiny::tags$td(if (row$size == 0) "no predictors" else row$adds),
        shiny::tags$td(
          if (row$role == "reference") {
            "reference model"
          } else {
            sprintf("%.1f (%.1f)", row$difference, row$se)
          }
        ),
        if (!is.null(costs)) {
          shiny::tags$td(format_cost(row$cost))
        },
        shiny::tags$td(
          if (is.na(row$found_by)) "" else format_share(row$found_by)
        )
      )
    }))
  )
}

# The drawer is narrow, and its text says what a title and caption would.
projection_drawer_plot <- function(plot, view) {
  plot <- plot + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)
  if (view == "cost") {
    plot <- plot +
      ggplot2::facet_wrap(
        ggplot2::vars(.data$panel),
        scales = "free_x",
        ncol = 1
      )
  }
  plot
}

projection_plot_height <- function(projection, view) {
  rows <- if (view == "ranking") {
    length(projection$ranking$terms)
  } else {
    length(projection$path$size)
  }
  one <- 70 + 46 * rows
  if (view == "cost") 2 * one else one
}
