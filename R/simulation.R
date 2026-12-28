# A saved choice names a decision, never a credential or an instruction to run.
simulation_choice <- function(x, id) {
  validate_batch_reviews(x)
  for (e in x$batch_reviews) {
    if (identical(e$id, id)) return(e)
  }
  NULL
}

selected_batch <- function(entry) {
  Filter(function(r) r$id == entry$choice, entry$comparison$rows)[[1]]
}

simulation_draft <- function(x, id, destination, note, confirmed) {
  e <- simulation_choice(x, id)
  if (is.null(e) || e$choice == "stop") {
    return(NULL)
  }
  d <- e$comparison
  r <- selected_batch(e)
  if (
    !isTRUE(confirmed) ||
      !is.character(note) ||
      !nzchar(trimws(note)) ||
      !identical(destination$profile, "coating") ||
      !identical(destination$version, "simulation/1") ||
      !isTRUE(destination$capabilities$draft) ||
      !isTRUE(sum(r$repeats) <= destination$available)
  ) {
    abort_suppose(
      "Review the assumptions, destination and available preparations."
    )
  }
  settings <- lapply(seq_along(r$temperature), function(i) {
    list(
      temperature_C = r$temperature[i],
      duration_min = 60L,
      preparations = r$repeats[i]
    )
  })
  request <- list(
    version = destination$version,
    campaign_id = destination$campaign_id,
    scope = destination$scope,
    profile = "coating",
    review_id = id,
    question = d$record_id,
    fit_id = d$fit_id,
    basis_id = d$basis_id,
    choice = e$choice,
    recommended = I(d$recommended),
    reason = e$reason,
    settings = settings,
    threshold = d$threshold,
    loss = d$loss,
    noise_sd = d$noise_sd,
    cost = r$cost,
    cost_units = d$cost_units,
    review_note = trimws(note)
  )
  json <- as.character(jsonlite::toJSON(
    request,
    auto_unbox = TRUE,
    digits = NA
  ))
  list(
    op = "draft",
    request_json = json,
    request_sha256 = digest::digest(json, algo = "sha256", serialize = FALSE)
  )
}

simulation_status_title <- function(a) {
  switch(
    a$status,
    draft = "Draft shared. Waiting for owner approval.",
    declined = "Declined. Nothing scheduled.",
    reserved = "Reserved. No attempt started.",
    execution_unknown = "Execution unknown. Reservation held. Check status in the planner.",
    failed = "Attempt failed. Review material used before a new decision.",
    completed = "Simulation complete. Results saved.",
    delivery_pending = "Simulation complete. Check the planner receipt before retrying.",
    retry_delivery = "No receipt yet. The owner can send the saved results.",
    consumed = "Planner used the original results.",
    "Check the request in the planner."
  )
}

simulation_status <- function(a, compact = FALSE) {
  tags <- shiny::tags
  shiny::tagList(
    if (!compact) tags$strong(simulation_status_title(a)),
    if (!compact) {
      tags$p(sprintf(
        "Requested %d \u00b7 Held %d \u00b7 Used %d",
        a$units,
        a$held,
        a$spent
      ))
    },
    tags$p(a$request$review_note),
    if (length(a$snapshots)) {
      tags$details(
        tags$summary("View simulated results"),
        lapply(a$snapshots[[1]]$data$readings, function(r) {
          tags$p(sprintf(
            "%s \u00b7 %g \u00b0C \u00b7 %.2f MPa",
            r$preparation,
            r$temperature_C,
            r$strength_MPa
          ))
        })
      )
    },
    if (!is.null(a$receipt)) {
      tags$p(paste("Consumption receipt", a$receipt$receipt_id))
    },
    tags$details(
      tags$summary("Trace this request"),
      tags$pre(
        style = "white-space: pre-wrap; overflow-wrap: anywhere;",
        as.character(jsonlite::toJSON(
          a,
          pretty = TRUE,
          auto_unbox = TRUE,
          null = "null",
          digits = NA
        ))
      )
    )
  )
}


# Never infer ownership from order or the setting alone. A missing or
# ambiguous match leaves the request picker in charge.
simulation_match <- function(entries, actions) {
  eligible <- vapply(
    Filter(function(e) e$choice != "stop", entries),
    function(e) e$id,
    ""
  )
  matches <- Filter(
    function(a) isTRUE(a$request$review_id %in% eligible),
    actions
  )
  if (length(matches) == 1L) matches[[1]]$request$review_id
}

simulation_server <- function(
  input,
  output,
  session,
  current,
  guard,
  follow = NULL
) {
  provider <- session$userData$suppose_planner
  if (is.null(provider)) {
    return(invisible(NULL))
  }
  ns <- session$ns
  tags <- shiny::tags
  state <- shiny::reactiveVal(NULL)
  notice <- shiny::reactiveVal("")
  workspace <- !is.null(follow)
  picker <- if (workspace) "batch_decision" else "decision"
  decision <- shiny::reactive({
    if (workspace) follow() else input[[picker]]
  })
  entry <- shiny::reactive(simulation_choice(current(), decision()))
  clear <- function() {
    state(NULL)
    notice("")
  }
  shiny::observeEvent(current(), clear(), priority = 20, ignoreNULL = FALSE)
  shiny::observeEvent(
    input[[picker]],
    {
      if (!workspace || !identical(input[[picker]], follow() %||% "")) {
        clear()
        if (workspace) follow(input[[picker]])
      }
    },
    priority = 20
  )
  shiny::observeEvent(input$cancel_request, clear())
  output$simulation <- shiny::renderUI({
    entries <- current()$batch_reviews
    if (!length(entries)) {
      return(tags$p(
        "Save a batch choice below to prepare a simulation request."
      ))
    }
    choices <- stats::setNames(
      vapply(entries, function(e) e$id, ""),
      vapply(
        entries,
        function(e) paste(batch_label(selected_batch(e)), substr(e$id, 1, 8)),
        ""
      )
    )
    tags$div(
      class = if (!workspace) "well",
      if (!workspace) tags$strong(class = "decision-label", "Simulator only"),
      if (!workspace) tags$h4("Follow a saved decision"),
      if (
        !workspace || length(entries) > 1 || is.null(shiny::isolate(follow()))
      ) {
        shiny::selectInput(
          ns(picker),
          "Historical decision",
          c("Choose a review" = "", choices),
          selected = if (workspace) shiny::isolate(follow()) %||% "" else "",
          selectize = FALSE
        )
      },
      if (workspace) {
        shiny::uiOutput(ns("budget"))
      } else {
        shiny::tagList(
          shiny::uiOutput(ns("request_choice")),
          shiny::div(role = "status", shiny::textOutput(ns("request_notice"))),
          shiny::uiOutput(ns("request_preview"))
        )
      }
    )
  })
  output$budget <- shiny::renderUI({
    e <- entry()
    s <- state()
    shiny::tagList(
      if (!is.null(e)) {
        shiny::tagList(
          tags$span(class = "eyebrow", "Saved decision"),
          tags$h2(batch_label(selected_batch(e))),
          tags$p(e$reason),
          tags$p(sprintf(
            "Required gain %g MPa. Cost %.5f %s equivalent. Original fit retained.",
            e$comparison$threshold,
            selected_batch(e)$cost,
            e$comparison$cost_units
          ))
        )
      },
      if (!is.null(s)) {
        shiny::tagList(
          tags$hr(),
          tags$h2("Preparation budget"),
          tags$p(
            "Available in the campaign \u00b7 Held and used for this decision"
          ),
          tags$div(
            class = "budget",
            tags$span("Available", tags$b(s$dest$available)),
            tags$span(
              "Held",
              tags$b(sum(vapply(s$actions, function(a) a$held, numeric(1))))
            ),
            tags$span(
              "Used",
              tags$b(sum(vapply(s$actions, function(a) a$spent, numeric(1))))
            )
          ),
          lapply(s$actions, simulation_status, compact = length(s$actions) == 1)
        )
      }
    )
  })
  output$request_notice <- shiny::renderText(notice())
  output$request_choice <- shiny::renderUI({
    if (workspace && is.null(entry())) {
      shiny::req(any(vapply(
        current()$batch_reviews,
        function(e) e$choice != "stop",
        logical(1)
      )))
      return(shiny::tagList(
        tags$h2("Find a matching request"),
        tags$p(
          "Check the campaign for a single match, or choose a saved decision. Checking sends nothing."
        ),
        shiny::actionButton(
          ns("check_request"),
          "Check status",
          class = "btn-primary"
        )
      ))
    }
    e <- shiny::req(entry())
    if (e$choice == "stop") {
      return(tags$p("You chose Stop. There is nothing to send."))
    }
    if (workspace && length(state()$actions)) {
      actions <- state()$actions
      return(shiny::tagList(
        tags$span(class = "eyebrow", "Planner status"),
        tags$h2(
          role = "status",
          if (length(actions) == 1) {
            simulation_status_title(actions[[1]])
          } else {
            "Multiple requests for this decision"
          }
        ),
        tags$p(
          "Check again to read the latest receipt. This cannot start another run."
        ),
        shiny::actionButton(
          ns("check_request"),
          "Check status",
          class = "btn-primary full"
        )
      ))
    }
    shiny::tagList(
      if (!workspace) {
        tags$p(e$reason)
      } else {
        tags$h2(
          if (isTRUE(state()$prepare)) {
            "Review the request"
          } else {
            "Check this decision"
          }
        )
      },
      if (!workspace || !isTRUE(state()$prepare)) {
        tags$p(
          "Saving a decision scheduled nothing. Check the separate synthetic campaign for an existing request first."
        )
      },
      if (
        !workspace ||
          (!length(state()$actions) &&
            !isTRUE(state()$prepare) &&
            !nzchar(notice()))
      ) {
        shiny::actionButton(ns("prepare_request"), "Prepare a new request")
      },
      if (!workspace || !isTRUE(state()$prepare)) {
        shiny::actionButton(
          ns("check_request"),
          "Check status",
          class = if (workspace) "btn-primary" else ""
        )
      }
    )
  })
  lookup <- function(prepare) {
    clear()
    e <- entry()
    if (
      (is.null(e) && (!workspace || prepare)) || identical(e$choice, "stop")
    ) {
      return(invisible(NULL))
    }
    tryCatch(
      {
        config <- planner_connection(provider, session)
        dest <- planner_exchange(config, "simulation")
        if (
          !identical(dest$version, "simulation/1") ||
            !identical(dest$profile, "coating")
        ) {
          abort_suppose("Unsupported destination.")
        }
        if (is.null(e)) {
          id <- simulation_match(current()$batch_reviews, dest$actions)
          if (is.null(id)) {
            return(notice(
              "No unique match. Choose a saved decision before checking again."
            ))
          }
          follow(id)
          shiny::updateSelectInput(session, picker, selected = id)
          e <- entry()
        }
        existing <- Filter(
          function(a) identical(a$request$review_id, e$id),
          dest$actions
        )
        state(list(
          endpoint = config$endpoint,
          dest = dest,
          id = e$id,
          actions = existing,
          prepare = prepare
        ))
      },
      error = function(e) {
        notice(
          "Planner unavailable or incompatible. Keep working locally. Check status before trying again."
        )
      }
    )
  }
  shiny::observeEvent(input$prepare_request, lookup(TRUE))
  shiny::observeEvent(input$check_request, lookup(FALSE))
  output$request_preview <- shiny::renderUI({
    p <- shiny::req(state())
    e <- shiny::req(entry())
    shiny::req(identical(e$id, p$id))
    dest <- p$dest
    d <- e$comparison
    r <- selected_batch(e)
    shiny::tagList(
      if (!workspace) tags$h4("Synthetic coating"),
      tags$p(sprintf(
        "Campaign %s \u00b7 Revision %d \u00b7 %d preparations available",
        substr(dest$campaign_id, 1, 8),
        dest$scope$revision,
        dest$available
      )),
      if (!workspace) {
        tags$p(paste(batch_label(r), "\u00b7 60 minutes per cure"))
      },
      if (length(p$actions)) {
        if (workspace) {
          tags$p(
            "See the preparation budget for this decision and its saved results."
          )
        } else {
          lapply(p$actions, simulation_status)
        }
      } else if (!isTRUE(dest$capabilities$draft)) {
        tags$p("Read only. No shared request for this choice.")
      } else if (!p$prepare) {
        tags$p("No request found for this review.")
      } else if (dest$available < sum(r$repeats)) {
        tags$p("Insufficient preparations. Review a smaller batch.")
      } else {
        shiny::tagList(
          tags$p(sprintf(
            "Require %g MPa. %s loss. Cost %.5f %s equivalent in this comparison only.",
            d$threshold,
            d$loss,
            r$cost,
            d$cost_units
          )),
          tags$p(sprintf(
            "Fit %s \u00b7 Noise SD %.2f MPa \u00b7 %d later evidence records. No refit.",
            substr(d$fit_id, 1, 8),
            d$noise_sd,
            length(current()$review_evidence)
          )),
          tags$p(
            "Campaign members can read the decision, references and your notes. Sharing reserves nothing."
          ),
          shiny::textAreaInput(
            ns("review_note"),
            "How did you handle later evidence?",
            width = "100%"
          ),
          shiny::checkboxInput(
            ns("renew"),
            "I reviewed the fit, assumptions and resources for this separate simulation."
          ),
          shiny::uiOutput(ns("request_bytes")),
          shiny::actionButton(
            ns("send_request"),
            "Share draft",
            class = "btn-primary"
          ),
          shiny::actionButton(ns("cancel_request"), "Cancel")
        )
      }
    )
  })
  draft <- shiny::reactive({
    p <- shiny::req(state())
    shiny::req(p$prepare, !length(p$actions), identical(p$id, decision()))
    simulation_draft(current(), p$id, p$dest, input$review_note, input$renew)
  })
  output$request_bytes <- shiny::renderUI({
    shiny::req(isTRUE(input$renew), nzchar(trimws(input$review_note)))
    tags$details(
      tags$summary("Inspect exact request"),
      tags$pre(
        style = "white-space: pre-wrap; overflow-wrap: anywhere;",
        draft()$request_json
      )
    )
  })
  shiny::observeEvent(input$send_request, {
    p <- shiny::req(state())
    body <- tryCatch(draft(), error = function(e) NULL)
    if (is.null(body)) {
      return(notice("Review the destination and add a note first."))
    }
    state(NULL)
    tryCatch(
      {
        guard()
        config <- planner_connection(provider, session)
        if (
          !identical(p$endpoint, config$endpoint) ||
            !identical(p$dest$campaign_id, config$campaign_id)
        ) {
          abort_suppose("Destination changed.")
        }
        result <- planner_exchange(config, "simulation", body)
        if (!identical(result$action$request_sha256, body$request_sha256)) {
          abort_suppose("Request changed.")
        }
        lookup(FALSE)
      },
      error = function(e) {
        notice(
          "Share unconfirmed. Check status and access before preparing another draft."
        )
      }
    )
  })
}
