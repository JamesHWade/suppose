# The drawer for a rate, such as the share of accounts that buy. Each step has a
# form, a preview that changes nothing, and a button that keeps the result.
forecast_ui <- function(id) {
  ns <- shiny::NS(id)
  text <- function(name, label) {
    shiny::textInput(ns(name), label, width = "100%")
  }
  area <- function(name, label, rows = 2) {
    shiny::textAreaInput(ns(name), label, width = "100%", rows = rows)
  }
  number <- function(name, label, value = NA, ...) {
    shiny::numericInput(ns(name), label, value, ..., width = "100%")
  }
  choose <- function(name, label, choices = character()) {
    shiny::selectInput(
      ns(name),
      label,
      choices,
      selectize = FALSE,
      width = "100%"
    )
  }
  shiny::tags$details(
    id = ns("panel"),
    shiny::tags$summary("Rates and forecasts"),
    shiny::tags$p(
      "For the share of people or accounts that do something, such as buy. Every step shows a preview first. Only you can keep a result."
    ),
    shiny::uiOutput(ns("kept")),
    forecast_step_ui(
      ns,
      "belief",
      "What do you expect?",
      "Preview this belief",
      shiny::tags$p(
        "Give a range you find plausible and how sure you are of it. Without numbers, your answer is kept in words."
      ),
      text("belief_offer", "What are people offered?"),
      number(
        "belief_lower_percent",
        "Lowest plausible rate (%)",
        min = 0,
        max = 100
      ),
      number(
        "belief_upper_percent",
        "Highest plausible rate (%)",
        min = 0,
        max = 100
      ),
      number(
        "belief_probability_percent",
        "How sure are you that the rate is between them? (%)",
        90,
        min = 0,
        max = 100
      ),
      area("belief_answer", "Your answer, in your own words"),
      area(
        "belief_observed",
        "What have you already seen? (one per line; blank means unknown)"
      ),
      number(
        "belief_threshold_percent",
        "Which rate matters to you? (%)",
        min = 0,
        max = 100
      ),
      number("belief_cohort_size", "Show it for a cohort of", 100, min = 1),
      shiny::tags$details(
        shiny::tags$summary("Compare a second offer"),
        text("belief_second_offer", "Second offer"),
        number(
          "belief_second_lower_percent",
          "Lowest plausible rate (%)",
          min = 0,
          max = 100
        ),
        number(
          "belief_second_upper_percent",
          "Highest plausible rate (%)",
          min = 0,
          max = 100
        ),
        area("belief_second_answer", "Your answer about it, in your own words")
      ),
      text("belief_reason", "Why do you expect this?")
    ),
    forecast_step_ui(
      ns,
      "scenario",
      "What if things were different?",
      "Preview this scenario",
      shiny::tags$p(
        "A scenario is not a forecast. The model does not know what a new price or region would do to the rate, so state the rate you assume, or see the offer's rate unchanged."
      ),
      choose("scenario_basis_id", "Start from"),
      choose("scenario_offer", "Offer"),
      text("scenario_label", "Name of the scenario"),
      area(
        "scenario_conditions",
        "What differs? (one per line, as in: price = $6,500)"
      ),
      number(
        "scenario_assumed_percent",
        "Rate you assume under it (%, optional)",
        min = 0,
        max = 100
      ),
      number("scenario_cohort_size", "How many are offered it?", 100, min = 1),
      text("scenario_reason", "Why look at this scenario?")
    ),
    forecast_step_ui(
      ns,
      "results",
      "Attach what happened",
      "Preview these results",
      shiny::tags$p(
        "Use one row for each cohort (cohort_id, events, trials) or one for each person or account (unit_id, outcome as 1 or 0). Both also need eligible_population, offer and observed_at. Leave a result blank if it is not known yet."
      ),
      shiny::fileInput(ns("results_csv"), "Results CSV", accept = ".csv"),
      choose(
        "results_evidence_kind",
        "What does it hold?",
        c(
          "What people did" = "behavioral_observation",
          "What people said, in interviews or surveys" = "interview_or_survey"
        )
      ),
      choose(
        "results_role",
        "What will you use it for?",
        c(
          "Exploration" = "exploration",
          "Learning about the rate" = "update",
          "Testing a forecast" = "assessment"
        )
      ),
      choose(
        "results_exposure",
        "Had you seen these results when you formed the belief?",
        c(
          "Not sure" = "unknown",
          "No" = "unseen",
          "Yes, I had looked at them" = "explored",
          "Yes, the belief is based on them" = "prior"
        )
      ),
      text("results_source", "Where do they come from?"),
      text("results_protocol", "How were they collected?"),
      text("results_reason", "Why attach them?")
    ),
    forecast_step_ui(
      ns,
      "learn",
      "Learn from the results",
      "Preview what changes",
      shiny::tags$p(
        "The original belief is kept. All results go in together, so nothing is counted twice."
      ),
      choose("learn_basis_id", "Original belief"),
      shiny::checkboxGroupInput(
        ns("learn_cohort_ids"),
        "Results to learn from"
      ),
      shiny::checkboxInput(
        ns("learn_independent"),
        "People decided independently of each other",
        FALSE,
        width = "100%"
      ),
      text("learn_reason", "Why learn from these results?")
    ),
    forecast_step_ui(
      ns,
      "freeze",
      "Freeze a forecast",
      "Preview this forecast",
      shiny::tags$p(
        "Do this before anyone knows the outcomes. Later changes to the claim or the belief leave it as it was."
      ),
      choose("freeze_basis_id", "Forecast from"),
      choose("freeze_world_scenario", "Scenario, if it is a model"),
      shiny::tags$p(
        "Write the offer and the eligible group as they will appear in the results. Different wording counts as a different cohort."
      ),
      text("freeze_offer", "What will they be offered?"),
      text("freeze_eligible_population", "Who is eligible?"),
      number(
        "freeze_cohort_size",
        "How many people or accounts?",
        100,
        min = 1
      ),
      text("freeze_source", "Where will the results come from?"),
      text("freeze_protocol", "How will they be collected?"),
      shiny::dateInput(
        ns("freeze_deadline"),
        "Results settle by the end of this day (UTC)",
        value = Sys.Date() + 30,
        width = "100%"
      ),
      number(
        "freeze_threshold_percent",
        "Which rate matters to you? (%)",
        min = 0,
        max = 100
      ),
      number(
        "freeze_coverage_percent",
        "How sure should the interval be? (%)",
        90,
        min = 0,
        max = 100
      ),
      shiny::tags$details(
        shiny::tags$summary("Name who is in the cohort"),
        shiny::tags$p(
          "Do this if the source will also hold other people or cohorts."
        ),
        area("freeze_planned_ids", "IDs, one per line", 4),
        choose(
          "freeze_planned_ids_are",
          "These are",
          c("People or accounts" = "unit", "Whole cohorts" = "cohort")
        )
      ),
      choose("freeze_replaces", "Does it correct an earlier forecast?"),
      text("freeze_reason", "Why is this forecast worth testing?")
    ),
    forecast_step_ui(
      ns,
      "assess",
      "Assess a forecast",
      "Preview this assessment",
      shiny::tags$p(
        "Once the deadline has passed, attach the results with the use \u201cTesting a forecast\u201d. Unknown outcomes are never filled in."
      ),
      choose("assess_commitment_id", "Forecast"),
      shiny::tags$div(
        class = "record-step-actions",
        shiny::downloadButton(ns("template"), "Download a CSV to fill in"),
        shiny::actionButton(ns("prepare_results"), "Prepare the results form")
      ),
      text("assess_reason", "Why record this assessment?")
    )
  )
}

forecast_step_ui <- function(ns, step, title, preview, ...) {
  name <- function(part) ns(paste0(step, "_", part))
  shiny::tags$details(
    id = name("step"),
    class = "record-step",
    shiny::tags$summary(title),
    ...,
    shiny::actionButton(name("preview"), preview),
    shiny::tags$div(
      role = "status",
      `aria-live` = "polite",
      shiny::textOutput(name("status"))
    ),
    shiny::uiOutput(name("card"))
  )
}

forecast_server <- function(
  id,
  current,
  guard,
  author = function() "You",
  open_results = function() NULL,
  draft = function(step) function() NULL,
  retained = function(step) NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    # What a form holds now. A blank number or text is a field left alone.
    read_form <- function(step, fields) {
      stats::setNames(
        lapply(fields, function(name) {
          value <- input[[paste0(step, "_", name)]]
          if (inherits(value, "Date")) {
            value <- as.character(value)
          }
          if (length(value) == 1L && is.na(value)) NULL else value
        }),
        fields
      )
    }
    form <- function(step) {
      shiny::reactive({
        if (is.null(current())) {
          return(list())
        }
        read_form(step, names(forecast_form_defaults(current(), step)))
      })
    }
    show_plot <- function(name, plot) {
      output[[name]] <- shiny::renderPlot(
        print(forecast_drawer_plot(plot())),
        height = function() forecast_plot_height(plot()),
        res = 90,
        alt = shiny::reactive(ggplot2::get_alt_text(plot()))
      )
    }
    # `confirm` holds statements the person must tick beside the button.
    add_step <- function(step, values, keep, done, confirm = NULL) {
      name <- function(part) paste0(step, "_", part)
      staged <- shiny::reactiveVal(NULL)
      status <- shiny::reactiveVal("")
      # The chat draft that the form started from, and one that would replace
      # what the person typed while chat was working.
      source <- shiny::reactiveVal(NULL)
      incoming <- shiny::reactiveVal(NULL)
      clear <- function() {
        staged(NULL)
        source(NULL)
        incoming(NULL)
      }
      safely <- function(code) {
        tryCatch(force(code), error = function(e) {
          status(cli::ansi_strip(conditionMessage(e)))
        })
      }
      build <- function() {
        forecast_form_build(current(), step, values(), author(), source())
      }
      shiny::observeEvent(
        input[[name("preview")]],
        safely({
          staged(NULL)
          guard()
          if (
            !is.null(source()) &&
              !identical(source()$base_id, proposal_basis_id(current()))
          ) {
            source(NULL)
          }
          built <- build()
          staged(list(
            built = built,
            base = proposal_basis_id(current()),
            values = object_id(values())
          ))
          status("Review the preview. Nothing has been kept yet.")
        })
      )
      shiny::observeEvent(
        input[[name("keep")]],
        safely({
          guard()
          p <- staged()
          if (is.null(p)) {
            abort_suppose("Preview it first.")
          }
          if (
            !identical(p$base, proposal_basis_id(current())) ||
              !identical(p$values, object_id(values()))
          ) {
            staged(NULL)
            abort_suppose(
              "The record or the form changed. Preview again before keeping it.",
              "stale"
            )
          }
          ticked <- vapply(
            names(confirm),
            function(box) isTRUE(input[[name(box)]]),
            logical(1)
          )
          if (!all(ticked)) {
            abort_suppose(
              "Tick each statement you can confirm first.",
              "review"
            )
          }
          # Built again, so that it carries the time at which it was kept.
          current(build()$record)
          clear()
          status(done)
          retained(step)
        })
      )
      apply_draft <- function(d) {
        check_forecast_draft(d, draft_kinds[[step]])
        if (!identical(d$base_id, proposal_basis_id(current()))) {
          abort_suppose(
            "The record changed since chat prepared this form. Ask chat to prepare it again.",
            "stale"
          )
        }
        clear()
        built <- forecast_form_build(current(), step, d$values, author(), d)
        fill_form(step, d$values)
        source(d)
        staged(list(
          built = built,
          base = d$base_id,
          values = object_id(d$values)
        ))
        status(
          "Chat filled in this form. Check every value before you keep it."
        )
      }
      if (step %in% forecast_draft_steps) {
        delivered <- draft(step)
        shiny::observeEvent(
          delivered(),
          safely({
            d <- delivered()
            if (
              !is.null(d$form_base_id) &&
                !identical(d$form_base_id, object_id(values()))
            ) {
              incoming(d)
              status(
                "You changed this form while chat was working. Your changes are kept. You can still use what chat prepared."
              )
            } else {
              apply_draft(d)
            }
          })
        )
        shiny::observeEvent(
          input[[name("use_chat")]],
          safely({
            guard()
            shiny::req(incoming())
            apply_draft(incoming())
          })
        )
      }
      output[[name("status")]] <- shiny::renderText(status())
      output[[name("card")]] <- shiny::renderUI({
        p <- staged()
        offered <- if (!is.null(incoming())) {
          shiny::tagList(
            form_draft_notice(incoming()),
            shiny::actionButton(
              session$ns(name("use_chat")),
              "Use the chat draft instead"
            )
          )
        }
        if (is.null(p)) {
          return(offered)
        }
        shiny::tagList(
          offered,
          form_draft_notice(source()),
          shiny::tags$h4(class = "record-step-heading", "Preview"),
          if (!is.null(p$built$plot)) {
            shiny::plotOutput(session$ns(name("plot")), height = "auto")
          },
          lapply(p$built$lines, shiny::tags$p),
          lapply(names(confirm), function(box) {
            shiny::checkboxInput(
              session$ns(name(box)),
              confirm[[box]],
              FALSE,
              width = "100%"
            )
          }),
          shiny::actionButton(session$ns(name("keep")), keep)
        )
      })
      show_plot(
        name("plot"),
        function() {
          shiny::req(staged()$built$plot)
        }
      )
      list(
        staged = staged,
        status = status,
        incoming = incoming,
        clear = clear,
        restore = function(d) safely(apply_draft(d))
      )
    }

    steps <- list(
      belief = add_step(
        "belief",
        form("belief"),
        "Keep this",
        "Kept in the record."
      ),
      scenario = add_step(
        "scenario",
        form("scenario"),
        "Keep this scenario",
        "Scenario kept. It is not a forecast."
      ),
      results = add_step(
        "results",
        shiny::reactive(c(
          list(path = input$results_csv$datapath),
          read_form(
            "results",
            c(
              "source",
              "protocol",
              "evidence_kind",
              "role",
              "exposure",
              "reason"
            )
          )
        )),
        "Attach these results",
        "Results attached. Nothing has been updated yet."
      ),
      learn = add_step(
        "learn",
        form("learn"),
        "Keep this update",
        "Update kept beside the original belief."
      ),
      freeze = add_step(
        "freeze",
        form("freeze"),
        "Freeze this forecast",
        "Forecast frozen. Nothing that happens later changes it.",
        confirm = c(
          independent = "People will decide independently of each other",
          unseen = "Nobody has seen any of these outcomes"
        )
      ),
      assess = add_step(
        "assess",
        form("assess"),
        "Keep this assessment",
        "Assessment kept. The forecast is unchanged."
      )
    )

    # Choices follow the record. A choice that still exists stays selected.
    choices <- function(
      name,
      labels,
      latest = TRUE,
      chosen = shiny::isolate(input[[name]])
    ) {
      ids <- names(labels) %||% character()
      if (is.null(chosen) || !chosen %in% ids) {
        chosen <- if (latest) utils::tail(ids, 1) else utils::head(ids, 1)
      }
      shiny::updateSelectInput(
        session,
        name,
        choices = stats::setNames(ids, labels),
        selected = chosen
      )
    }
    shiny::observe({
      x <- current()
      choices("scenario_basis_id", rate_basis_choices(x))
      choices("learn_basis_id", rate_basis_choices(x, "belief"))
      choices("freeze_basis_id", forecast_basis_choices(x))
      choices("assess_commitment_id", forecast_choices(x))
      choices(
        "freeze_replaces",
        c(stats::setNames("No", ""), forecast_choices(x, open = TRUE)),
        FALSE
      )
      usable <- rate_update_cohorts(x)
      shiny::updateCheckboxGroupInput(
        session,
        "learn_cohort_ids",
        choices = stats::setNames(names(usable), usable),
        selected = intersect(
          shiny::isolate(input$learn_cohort_ids),
          names(usable)
        )
      )
    })
    shiny::observe({
      offers <- rate_offer_choices(current(), input$scenario_basis_id)
      choices("scenario_offer", offers, FALSE)
    })
    # The basis that a chat draft chose, until the browser reports it.
    drafted_basis <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$freeze_basis_id, {
      basis <- input$freeze_basis_id
      drafted <- drafted_basis()
      if (!is.null(drafted)) {
        # The draft brought its own scenario and offer.
        if (identical(basis, drafted)) {
          drafted_basis(NULL)
        }
        return()
      }
      choices(
        "freeze_world_scenario",
        world_scenario_choices(current(), basis),
        FALSE
      )
      # A belief already says what is offered. A model does not, so what the
      # last belief said must not stay behind.
      offers <- rate_offer_choices(current(), basis)
      said <- lapply(current()$rates, function(e) {
        rate_offer_choices(current(), e$result$id)
      })
      if (length(offers) == 1L) {
        shiny::updateTextInput(session, "freeze_offer", value = offers[[1]])
      } else if (
        !isTRUE(input$freeze_offer %in% offers) &&
          isTRUE(input$freeze_offer %in% unlist(said))
      ) {
        shiny::updateTextInput(session, "freeze_offer", value = "")
      }
    })
    # Puts a chat draft into its form. What can be chosen depends on the basis,
    # so those choices go along with the value.
    fill_form <- function(step, values) {
      name <- function(field) paste0(step, "_", field)
      basis <- values$basis_id
      if (step == "freeze" && !identical(input$freeze_basis_id, basis)) {
        drafted_basis(basis)
      }
      for (field in names(values)) {
        value <- values[[field]]
        if (step == "scenario" && field == "offer") {
          offers <- rate_offer_choices(current(), basis)
          choices(name(field), offers, FALSE, value)
        } else if (field == "world_scenario") {
          scenarios <- world_scenario_choices(current(), basis)
          choices(name(field), scenarios, FALSE, value)
        } else if (field %in% c("basis_id", "planned_ids_are", "replaces")) {
          shiny::updateSelectInput(session, name(field), selected = value)
        } else if (field == "deadline") {
          shiny::updateDateInput(session, name(field), value = value)
        } else if (field == "cohort_size" || grepl("_percent$", field)) {
          number <- value %||% NA
          shiny::updateNumericInput(session, name(field), value = number)
        } else {
          shiny::updateTextInput(session, name(field), value = value %||% "")
        }
      }
    }
    chosen_forecast <- shiny::reactive({
      if (rlang::is_string(input$assess_commitment_id)) {
        found <- Filter(
          function(f) identical(f$id, input$assess_commitment_id),
          current()$forecasts
        )
        if (length(found)) found[[1]]
      }
    })
    output$template <- shiny::downloadHandler(
      filename = function() {
        paste0("suppose-forecast-", substr(chosen_forecast()$id, 1, 12), ".csv")
      },
      content = function(path) {
        shiny::req(chosen_forecast())
        utils::write.csv(
          forecast_template(chosen_forecast()),
          path,
          row.names = FALSE
        )
      },
      contentType = "text/csv"
    )
    shiny::observeEvent(input$prepare_results, {
      forecast <- chosen_forecast()
      if (is.null(forecast)) {
        steps$assess$status("Freeze a forecast first.")
        return()
      }
      for (field in c("source", "protocol")) {
        shiny::updateTextInput(
          session,
          paste0("results_", field),
          value = forecast[[field]]
        )
      }
      shiny::updateSelectInput(session, "results_role", selected = "assessment")
      # Whether the results were seen before is the person's to say.
      shiny::updateSelectInput(
        session,
        "results_exposure",
        selected = "unknown"
      )
      open_results()
      steps$results$status(
        "Choose the CSV file, and say whether you had seen these results before."
      )
    })

    # A record change invalidates everything read from it, even what stays the
    # same. This passes on only a new value.
    distinct <- function(read) {
      value <- shiny::reactiveVal(shiny::isolate(read()))
      shiny::observe(value(read()), priority = 10)
      value
    }
    # The claim's own threshold, until the person types another.
    claim_id <- distinct(function() {
      utils::tail(current()$revisions, 1)[[1]]$claim$id
    })
    shiny::observeEvent(claim_id(), {
      threshold <- forecast_form_defaults(current(), "belief")$threshold_percent
      if (!is.null(threshold)) {
        for (step in c("belief", "freeze")) {
          shiny::updateNumericInput(
            session,
            paste0(step, "_threshold_percent"),
            value = threshold
          )
        }
      }
    })
    # Another conversation or record starts with empty previews.
    lineage <- distinct(function() current()$revisions[[1]]$claim$id)
    shiny::observeEvent(
      lineage(),
      {
        for (step in steps) {
          step$clear()
          step$status("")
        }
      },
      ignoreInit = TRUE,
      ignoreNULL = FALSE
    )

    output$kept <- shiny::renderUI({
      x <- current()
      results <- lapply(x$cohorts, function(a) {
        shiny::tags$details(
          shiny::tags$summary(paste("Results:", a$data$source)),
          lapply(cohort_result_lines(a$data), shiny::tags$p),
          inquiry_field("Collected by", a$data$protocol),
          inquiry_field("Reason", a$reason)
        )
      })
      rates <- lapply(x$rates, function(e) {
        key <- paste0("kept_", substr(e$id, 1, 16))
        plot <- rate_entry_plot(e)
        if (!is.null(plot)) {
          show_plot(key, function() plot)
        }
        shiny::tags$details(
          shiny::tags$summary(rate_entry_title(e)),
          if (e$kind == "judgment") shiny::tags$blockquote(e$result$answer),
          if (!is.null(plot)) {
            shiny::plotOutput(session$ns(key), height = "auto")
          },
          if (e$kind == "scenario") {
            lapply(e$result$statement, shiny::tags$p)
          },
          if (e$kind == "update") {
            lapply(rate_update_lines(e$result), shiny::tags$p)
          },
          inquiry_field("Reason", e$reason),
          inquiry_field("Kept by", e$author),
          form_draft_notice(e$form_draft)
        )
      })
      forecasts <- lapply(x$forecasts, function(f) {
        assessments <- Filter(
          function(a) identical(a$commitment_id, f$id),
          x$forecast_assessments
        )
        latest <- if (length(assessments)) utils::tail(assessments, 1)[[1]]
        key <- paste0("forecast_", substr(f$id, 1, 16))
        plot <- plot_forecast(f, latest)
        show_plot(key, function() plot)
        shiny::tags$details(
          shiny::tags$summary(paste0(
            "Forecast: ",
            forecast_title(f),
            if (f$id %in% replaced_forecasts(x)) {
              " (replaced)"
            } else if (!is.null(latest)) {
              paste0(" (", forecast_status_text(latest), ")")
            }
          )),
          shiny::plotOutput(session$ns(key), height = "auto"),
          lapply(
            if (is.null(latest)) {
              forecast_lines(f)
            } else {
              forecast_assessment_lines(latest)
            },
            shiny::tags$p
          ),
          inquiry_field("Reason", f$reason),
          form_draft_notice(f$form_draft),
          inquiry_field(
            "Frozen",
            paste(f$created_at, "by", f$author)
          ),
          if (!is.null(latest)) {
            inquiry_field(
              "Assessed",
              sprintf(
                "%s by %s: %s",
                latest$assessed_at,
                latest$author,
                latest$reason
              )
            )
          },
          inquiry_field(
            "Earlier assessments",
            vapply(
              utils::head(assessments, -1),
              function(a) paste0(a$assessed_at, ": ", forecast_status_text(a)),
              character(1)
            )
          )
        )
      })
      if (length(rates) || length(results) || length(forecasts)) {
        shiny::tagList(
          shiny::tags$h4(class = "record-step-heading", "Kept in the record"),
          rates,
          results,
          forecasts
        )
      }
    })
    list(
      steps = steps,
      # What each form that chat can fill in holds now.
      form_state = function() {
        states <- lapply(forecast_draft_steps, function(step) {
          values <- form(step)()
          list(values = values, version = object_id(values))
        })
        stats::setNames(states, forecast_draft_form(forecast_draft_steps))
      },
      # Drafts saved with a conversation.
      restore = function(saved) {
        for (step in forecast_draft_steps) {
          d <- saved[[forecast_draft_form(step)]]
          if (!is.null(d)) {
            steps[[step]]$restore(d)
          }
        }
      }
    )
  })
}

# What a step keeps, named as check_forecast_draft() names it.
draft_kinds <- c(belief = "belief", scenario = "scenario", freeze = "forecast")

rate_entry_title <- function(e) {
  kind <- switch(
    e$kind,
    judgment = "Answer in words",
    belief = "Belief",
    update = "Update",
    scenario = "Scenario, not a forecast"
  )
  detail <- if (e$kind == "scenario") e$result$label else e$reason
  sprintf("%s: %s (revision %d)", kind, detail, e$revision)
}

rate_entry_plot <- function(e, cohort_size = 100) {
  switch(
    e$kind,
    belief = plot_rate(predict_rate(e$result, cohort_size)),
    update = ,
    scenario = plot_rate(e$result)
  )
}

# Behavior attached for learning about the current claim, as labels named by ID.
rate_update_cohorts <- function(record) {
  current <- utils::tail(record$revisions, 1)
  usable <- Filter(
    function(a) {
      identical(a$claim_id, current[[1]]$claim$id) &&
        a$data$role == "update" &&
        a$data$evidence_kind == "behavioral_observation"
    },
    record$cohorts
  )
  stats::setNames(
    vapply(
      usable,
      function(a) paste0(a$data$source, ": ", a$reason),
      character(1)
    ),
    vapply(usable, function(a) a$data$id, character(1))
  )
}

# The drawer is narrow, and its own text already says what a title and caption
# would.
forecast_drawer_plot <- function(plot) {
  plot + ggplot2::labs(title = NULL, caption = NULL)
}

forecast_plot_height <- function(plot) {
  80 + 88 * nrow(plot$data) + 28 * (nlevels(plot$data$offer) - 1)
}
