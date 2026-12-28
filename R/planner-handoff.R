# The host supplies the destination and current user's credential. Neither
# chat, saved records nor proposal responses can choose a network address.
planner_connection <- function(provider, session) {
  config <- provider(session)
  if (is.null(config)) {
    return(NULL)
  }
  rlang::check_installed("httr2")
  check_text(config$endpoint, "endpoint")
  check_text(config$api_key, "api_key")
  check_text(config$campaign_id, "campaign_id")
  if (
    !grepl(
      "^(https://[a-zA-Z0-9.-]+|http://127[.]0[.]0[.]1)(:[0-9]+)?/api/v1/$",
      config$endpoint
    ) ||
      !grepl("^[a-f0-9]{8}(-[a-f0-9]{4}){3}-[a-f0-9]{12}$", config$campaign_id)
  ) {
    abort_suppose("Check the trusted planner endpoint and campaign ID.")
  }
  config
}

planner_exchange <- function(config, action, body = NULL, query = NULL) {
  req <- httr2::request(paste0(
    config$endpoint,
    "campaigns/",
    config$campaign_id,
    "/",
    action
  )) |>
    httr2::req_headers("X-API-Key" = config$api_key, .redact = "X-API-Key") |>
    httr2::req_options(followlocation = FALSE, maxredirs = 0L) |>
    httr2::req_timeout(10)
  if (!is.null(body)) {
    req <- httr2::req_body_json(req, body, auto_unbox = TRUE)
  }
  if (!is.null(query)) {
    req <- do.call(httr2::req_url_query, c(list(req), query))
  }
  response <- httr2::req_perform(req)
  if (httr2::resp_status(response) != 200L) {
    abort_suppose("Planner unavailable.")
  }
  result <- httr2::resp_body_json(response, simplifyVector = FALSE)
  if (!identical(result$campaign_id, config$campaign_id)) {
    abort_suppose("Unexpected campaign.")
  }
  result
}

planner_review_server <- function(
  input,
  output,
  session,
  current,
  guard,
  plan_id = function() input$plan_id
) {
  provider <- session$userData$suppose_planner
  if (is.null(provider)) {
    return(invisible(NULL))
  }
  ns <- session$ns
  prepared <- shiny::reactiveVal(NULL)
  state <- shiny::reactiveVal(NULL)
  notice <- shiny::reactiveVal("")
  clear <- function() {
    prepared(NULL)
    state(NULL)
    notice("")
  }
  shiny::observeEvent(list(current(), plan_id()), clear(), priority = 20)
  shiny::observeEvent(input$keep_local, clear())
  shiny::observeEvent(input$prepare_review, {
    clear()
    tryCatch(
      {
        guard()
        config <- planner_connection(provider, session)
        if (is.null(config)) {
          abort_suppose("No connection.")
        }
        doc <- planner_exchange(config, "intent")
        scope <- list(
          plan_id = plan_id(),
          campaign_id = config$campaign_id,
          spec_sha256 = doc$spec$sha256,
          base_intent_version = doc$intent$intent_version
        )
        body <- do.call(planner_review, c(list(x = current()), scope))
        if (is.null(body)) {
          abort_suppose("No review to send.")
        }
        prepared(list(scope = scope, body = body, endpoint = config$endpoint))
      },
      error = function(e) {
        notice(
          "Cannot prepare this review. Check access, the current review and the campaign. Nothing was shared."
        )
      }
    )
  })

  # Never replay a POST to resolve a lost response. A fresh session can
  # identify the same proposal from the saved review and original scope.
  exchange <- function(share) {
    p <- shiny::req(prepared())
    if (share && !is.null(state())) {
      return(invisible(NULL))
    }
    state("checking")
    notice("")
    tryCatch(
      {
        guard()
        config <- planner_connection(provider, session)
        if (
          !identical(config$endpoint, p$endpoint) ||
            !identical(config$campaign_id, p$scope$campaign_id) ||
            !identical(plan_id(), p$scope$plan_id)
        ) {
          abort_suppose("Destination changed.")
        }
        if (share) {
          fresh <- do.call(planner_review, c(list(x = current()), p$scope))
          if (!identical(fresh, p$body)) abort_suppose("Review changed.")
        }
        response <- if (share) {
          planner_exchange(config, "reviews", body = p$body)
        } else {
          planner_exchange(
            config,
            "reviews",
            query = list(
              review_id = p$scope$plan_id,
              intent_version = p$scope$base_intent_version
            )
          )
        }
        if (!identical(response$review_sha256, p$body$review_sha256)) {
          abort_suppose("Review mismatch.")
        }
        if (identical(response$status, "committed")) {
          receipt <- do.call(
            inspect_planner_receipt,
            c(
              list(x = current()),
              p$scope,
              list(receipt = response$review_receipt)
            )
          )
          if (
            !identical(receipt$receipt_id, response$proposal_id) ||
              !identical(receipt$version, "reviewed-design-receipt/2")
          ) {
            abort_suppose("Receipt mismatch.")
          }
          state(receipt)
        } else if (
          response$status %in% c("pending", "expired", "declined", "superseded")
        ) {
          state(response$status)
        } else {
          abort_suppose("Outcome unknown.")
        }
      },
      error = function(e) state("unknown")
    )
  }
  shiny::observeEvent(input$share_review, exchange(TRUE))
  shiny::observeEvent(input$check_review, exchange(FALSE))
  output$save_receipt <- shiny::downloadHandler(
    filename = function() "review-receipt.json",
    content = function(file) {
      shiny::req(is.list(state()), !is.null(state()))
      jsonlite::write_json(state(), file, auto_unbox = TRUE, digits = NA)
    }
  )
  output$planner <- shiny::renderUI({
    shiny::req(plan_id(), length(current()$research_designs) > 0L)
    entry <- utils::tail(current()$research_designs, 1)[[1]]
    shiny::req(identical(entry$id, plan_id()), entry$choice != "none")
    p <- prepared()
    s <- state()
    shiny::tagList(
      shiny::tags$h4("Share a reviewed choice"),
      if (is.null(p)) {
        shiny::tagList(
          shiny::tags$p("Your choice stays local until you share a draft."),
          shiny::actionButton(ns("prepare_review"), "Preview planner draft"),
          shiny::tags$p(role = "status", notice())
        )
      } else {
        shiny::tagList(
          inquiry_field("Destination", paste(p$endpoint, p$scope$campaign_id)),
          inquiry_field("Choice", paste(entry$choice, entry$reason)),
          shiny::tags$p(
            "All campaign members, including viewers, can read the full draft as soon as you share it. Only an owner can link it. Linking changes no goal, schedules no runs and reserves no evaluations."
          ),
          shiny::tags$details(
            shiny::tags$summary("Inspect the exact review and digest"),
            shiny::tags$pre(
              style = "white-space:pre-wrap;overflow-wrap:anywhere",
              p$body$review_json
            ),
            inquiry_field("SHA-256", p$body$review_sha256)
          ),
          if (is.null(s)) {
            shiny::tagList(
              shiny::actionButton(ns("keep_local"), "Keep local"),
              shiny::actionButton(ns("share_review"), "Share draft")
            )
          } else if (is.list(s)) {
            shiny::tagList(
              shiny::tags$p(
                role = "status",
                "Review linked. The receipt matches the saved choice."
              ),
              inquiry_field("Receipt", s$receipt_id),
              shiny::downloadButton(ns("save_receipt"), "Save receipt")
            )
          } else {
            shiny::tags$p(
              role = "status",
              switch(
                s,
                pending = "Shared with campaign members. Waiting for owner approval.",
                declined = "The owner declined the link. The draft was already shared.",
                checking = "Checking whether the review was linked.",
                unknown = "Link unconfirmed. Check the original draft before taking further action.",
                "The draft is closed. Review the design again to share a new choice."
              )
            )
          },
          shiny::actionButton(ns("check_review"), "Check existing link"),
          if (!is.null(s)) {
            shiny::actionButton(ns("keep_local"), "Close preview")
          }
        )
      }
    )
  })
}
