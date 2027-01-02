# Suggested packages the workbench needs beyond Suppose's imports.
# ggdist and plotly remain optional and enhance the two-condition prior tabs.
suppose_app_packages <- c(
  "shiny",
  "bslib",
  "shinychat",
  "ggplot2",
  "patchwork"
)

#' Open the conversation-first inquiry workbench
#'
#' Start with any problem or belief. The conversation develops a reviewable
#' interpretation with expectations, assumptions and unresolved questions.
#' Numerical modeling is optional and limited to implemented methods. Use
#' [suppose_example_app()] for the detailed temperature-model demonstration.
#' Without a chat or agent, a labeled local guide and record editor remain usable.
#' @param model Optional snapshot from [inspect_model()] or
#'   [suppose_model_example()]. Opens the model-world walkthrough on startup.
#' @param planner Optional function of the Shiny session. Return `NULL` to keep
#'   reviews local or a list with a trusted `endpoint` ending in `/api/v1/`,
#'   `campaign_id` and the session member's `api_key`. See [planner_review()].
#'   Never obtain these from the browser or a record. Requires httr2.
#'   To link decision history, include a `history` list with the trusted
#'   `record_id`, initial `claim_id`, independent `receipts` (a list), and
#'   absolute paths `python` (with measure-service installed) and `data_dir`
#'   (the member's local evidence store). Requires processx. The host must
#'   retain the link across sessions and authorize each member separately.
#'   History is read-only unless the host sets `history$allow_record = TRUE`
#'   for the session. Only the campaign owner can record a reassessment
#'   after a verified correction.
#' @param record Optional existing record or JSON path. Defaults to an empty conversation.
#'   Pass the path for an investigation saved with an offline decision.
#' @param chat An ellmer Chat used as a provider/model configuration template, or
#'   a zero-argument function creating a fresh Chat per session. For example,
#'   `chat = ellmer::chat_openai()` or `chat = ellmer::chat_openai`.
#'   Object templates start with fresh history, tools, and callbacks; their system
#'   prompt is replaced by Suppose's. The supplied object is not modified.
#'   Use a constructor for custom Chat subclasses or session-specific resources.
#' @param agent_factory Advanced: a function creating a fresh Deputy Agent per
#'   session. Use [suppose_agent()] for the built-in setup.
#' @param chat_factory Compatibility argument for a Chat constructor. Prefer
#'   `chat = constructor`. Supply only one of `chat`, `chat_factory`, or
#'   `agent_factory`. Both Chat forms are wrapped in a Suppose Deputy Agent.
#' @param history_dir Directory for saved conversation history, or `NULL` (the
#'   default, unless the `suppose.history_dir` option is set) to keep no
#'   history. Every session of the app can list, reopen and delete every
#'   conversation in this folder, so use it only for a local, single-user app,
#'   never for an app deployed for several people. Requires a connected agent.
#' @return A Shiny app object.
#' @export
suppose_app <- function(
  record = NULL,
  chat_factory = NULL,
  agent_factory = NULL,
  history_dir = getOption("suppose.history_dir"),
  chat = NULL,
  model = NULL,
  planner = NULL
) {
  rlang::check_installed(suppose_app_packages)
  if (!is.null(model)) {
    validate_model_world(model)
  }
  review <- NULL
  if (is.character(record)) {
    saved <- read_investigation(record)
    record <- saved$record
    review <- saved$review
  }
  if (!is.null(record)) {
    validate_record(record)
  }
  if (!is.null(chat)) {
    if (!is.null(chat_factory) || !is.null(agent_factory)) {
      abort_suppose("Supply only one of chat, chat_factory, or agent_factory.")
    }
    chat_factory <- inquiry_chat_factory(chat)
  }
  if (!is.null(chat_factory) && !is.function(chat_factory)) {
    abort_suppose("chat_factory must be a function or NULL.")
  }
  if (!is.null(agent_factory) && !is.function(agent_factory)) {
    abort_suppose("agent_factory must be a function or NULL.")
  }
  if (!is.null(agent_factory) && !is.null(chat_factory)) {
    abort_suppose("Supply agent_factory or chat_factory, not both.")
  }
  record_ui <- shiny::tags$div(
    class = "inquiry-record",
    shiny::tags$div(
      class = "drawer-header-bar",
      shiny::uiOutput("record_status_strip", class = "drawer-status-strip"),
      shiny::tags$button(
        type = "button",
        class = "btn btn-sm btn-outline-secondary drawer-width-toggle",
        `aria-pressed` = "false",
        title = "Toggle wider record view",
        "Widen"
      )
    ),
    shiny::uiOutput("form_notice"),
    shiny::uiOutput("proposal_card"),
    shiny::uiOutput("record_card"),
    shiny::uiOutput("model_card"),
    shiny::uiOutput("review_controls"),
    shiny::tags$details(
      id = "edit-panel",
      shiny::tags$summary("Edit the interpretation yourself"),
      shiny::textInput("author", "Your name", "You"),
      shiny::textAreaInput("wording", "Belief or question", width = "100%"),
      shiny::textAreaInput(
        "target",
        "What would you observe or compare?",
        width = "100%"
      ),
      shiny::textAreaInput(
        "scope",
        "Who or what does this concern?",
        width = "100%"
      ),
      shiny::textInput("horizon", "Time horizon"),
      shiny::textInput("units", "Units, if relevant"),
      shiny::textAreaInput(
        "expectations",
        "Expectations (one per line)",
        width = "100%"
      ),
      shiny::textAreaInput(
        "assumptions",
        "Assumptions (one per line)",
        width = "100%"
      ),
      shiny::textAreaInput(
        "unresolved",
        "Open questions (one per line)",
        width = "100%"
      ),
      shiny::textInput(
        "edit_reason",
        "Reason for this revision",
        "Clarify the interpretation"
      ),
      shiny::actionButton(
        "retain",
        "Retain this interpretation",
        class = "btn-primary"
      )
    ),
    shiny::tags$p(
      class = "drawer-group-label",
      `data-group` = "expectations",
      "Expectations"
    ),
    judgment_ui("expectation"),
    expectation_check_ui("expectation_check"),
    model_reference_ui("model_reference"),
    shiny::tags$p(
      class = "drawer-group-label",
      `data-group` = "data",
      "Data and models"
    ),
    artifact_ui("artifact"),
    measurement_import_ui("import"),
    observations_ui("measurements"),
    updates_ui("learning"),
    regression_ui("regression"),
    forecast_ui("forecast"),
    shiny::actionButton(
      "open_world_record",
      "Explore a model\u2019s world",
      class = "btn-outline-primary drawer-world-btn"
    ),
    projection_ui("projection"),
    shiny::tags$p(
      class = "drawer-group-label",
      `data-group` = "checks",
      "Checks and plans"
    ),
    prospective_ui("prospective"),
    sensitivity_ui("sensitivity"),
    extension_ui("extension"),
    research_design_ui("design"),
    regression_test_ui("regression_test"),
    regression_sensitivity_ui("regression_sensitivity"),
    shiny::tags$div(
      class = "drawer-more-wrap",
      shiny::tags$button(
        type = "button",
        class = "btn btn-sm btn-outline-secondary drawer-more-toggle",
        `aria-expanded` = "false",
        "Show all methods"
      )
    ),
    shiny::tags$p(
      class = "drawer-group-label",
      `data-group` = "trail",
      "Trail and files"
    ),
    shiny::tags$details(
      id = "analyses-panel",
      shiny::tags$summary("Saved analyses"),
      shiny::uiOutput("analyses")
    ),
    decision_history_ui("decision"),
    shiny::tags$details(
      id = "history-panel",
      shiny::tags$summary("History and conversation"),
      shiny::uiOutput("revision_picker"),
      shiny::uiOutput("review_details"),
      shiny::verbatimTextOutput("transcript")
    ),
    shiny::tags$div(
      id = "files-panel",
      class = "drawer-files-box",
      shiny::downloadButton(
        "save",
        "Save conversation and record",
        class = "btn-outline-primary"
      ),
      shiny::tags$p(
        class = "hint",
        shiny::textOutput("save_notice", inline = TRUE)
      ),
      shiny::fileInput(
        "reopen",
        "Reopen a saved conversation or record",
        accept = ".json"
      ),
      shiny::tags$div(role = "status", shiny::textOutput("reopen_status"))
    ),
    shiny::tags$details(
      shiny::tags$summary("Worked examples"),
      worked_examples_ui()
    )
  )
  ui <- shinychat::page_chat(
    "Suppose",
    id = "inquiry",
    window_title = "Suppose | Talk through a problem",
    toolbar_global = NULL,
    sidebar = TRUE,
    # A history-enabled composer waits for a server to accept every input.
    # The local guide has no chat_server() and handles its own input.
    history = !is.null(history_dir) &&
      (!is.null(chat_factory) || !is.null(agent_factory)),
    theme = suppose_theme(),
    allow_attachments = FALSE,
    placeholder = if (!is.null(inquiry_opening(record))) {
      "Ask about this study or leave a note\u2026"
    } else {
      "I have a hunch that\u2026"
    },
    greeting = shiny::tags$div(
      class = "welcome",
      suppose_brand_mark(),
      shiny::tags$p(class = "eyebrow", "A space to think things through"),
      shiny::tags$h1(
        "What if your hunch",
        shiny::tags$br(),
        "is onto something?"
      ),
      shiny::tags$p(
        class = "intro",
        "Bring a question you keep returning to, a decision you're weighing, or something you suspect might be true. Together, we'll make it clearer\u2014and work out what could change your mind."
      ),
      shiny::uiOutput("welcome_mode_banner"),
      shiny::tags$p(
        class = "invitation",
        "Start with your own words, or borrow a starting point."
      ),
      shiny::tags$div(
        class = "chat-examples",
        shiny::actionButton("example_work", "Rethink how we work"),
        shiny::actionButton("example_service", "Explore an idea"),
        shiny::actionButton("example_research", "Untangle a question")
      ),
      shiny::tags$div(
        class = "welcome-actions",
        workspace_example_link(),
        shiny::actionButton("study-chromatography", "Try a correction example"),
        shiny::actionButton(
          "open_examples_welcome",
          "Learn with worked examples",
          class = "btn-outline-secondary"
        ),
        shiny::actionButton(
          "open_world_welcome",
          "Explore a model\u2019s world",
          class = "btn-outline-primary"
        ),
        shiny::actionButton(
          "open_reopen_welcome",
          "Reopen a saved record",
          class = "btn-outline-secondary"
        )
      )
    ),
    drawer = shinychat::chat_drawer(
      record_ui,
      title = "Your developing record",
      width = 500,
      open = FALSE
    ),
    footer = shiny::tags$div(
      class = "inquiry-footer",
      shiny::uiOutput("evidence_focus", inline = TRUE),
      shiny::tags$div(
        class = "footer-tools",
        shiny::actionButton(
          "open_models",
          shiny::textOutput("model_label", inline = TRUE)
        ),
        shiny::actionButton(
          "open_commands",
          "/",
          title = "Inquiry commands",
          `aria-label` = "Inquiry commands"
        ),
        shiny::actionButton("open_tools", "Tools"),
        shiny::uiOutput("runtime_badge", inline = TRUE),
        shiny::actionButton("open_examples", "Examples"),
        shiny::uiOutput("study_brief", inline = TRUE),
        shiny::actionButton("study-open", "Workspace"),
        shiny::actionButton("study-history_open", "History"),
        shiny::actionButton("open_world", "Model worlds"),
        shiny::actionButton(
          "toggle_record",
          "Record",
          icon = shiny::icon("file-lines")
        )
      ),
      shiny::tags$div(
        class = "footer-status",
        role = "status",
        `aria-live` = "polite",
        shiny::textOutput("status")
      )
    )
  )
  # Listed after the page so these styles follow the theme's.
  ui <- shiny::tagList(
    shiny::tags$head(
      shiny::tags$link(
        rel = "icon",
        type = "image/png",
        href = "suppose-brand/suppose-logo.png"
      )
    ),
    ui,
    decision_workspace_ui("study"),
    suppose_dependency(
      "inquiry",
      stylesheet = c("inquiry.css", "workspace.css", "evidence.css"),
      script = c("inquiry.js", "workspace.js", "evidence.js")
    )
  )
  shiny::shinyApp(ui, function(input, output, session) {
    session$userData$suppose_planner <- planner
    session$userData$offline_review <- review
    learning <- worked_example_session(
      shiny::isolate(session$clientData$url_search),
      record,
      history_dir
    )
    inquiry_server(
      input,
      output,
      session,
      learning$record,
      chat_factory,
      agent_factory,
      learning$history_dir,
      model = {
        query <- shiny::parseQueryString(shiny::isolate(
          session$clientData$url_search
        ))
        if (
          !is.null(query$suppose_world) &&
            query$suppose_world %in% world_example_names()
        ) {
          suppose_model_example(query$suppose_world)
        } else {
          model
        }
      },
      example = learning$example
    )
  })
}

inquiry_field <- function(label, value) {
  if (is.null(value) || !length(value) || !any(nzchar(value))) {
    return(NULL)
  }
  shiny::tags$div(
    class = "record-field",
    shiny::tags$h3(label),
    shiny::tags$p(paste(value, collapse = "\n"))
  )
}

inquiry_fields <- function(c) {
  shiny::tagList(
    inquiry_field("Belief or question", c$wording),
    inquiry_field("What to observe or compare", c$target),
    inquiry_field("Scope", c$scope),
    inquiry_field("Units", c$units),
    inquiry_field("Time horizon", c$horizon),
    inquiry_field("Expectations", c$expectations),
    inquiry_field("Assumptions", c$assumptions),
    inquiry_field("Open questions", c$unresolved)
  )
}

inquiry_prediction <- function(p, plot_id = NULL) {
  if (is.null(p$prediction)) {
    return(shiny::tags$p(
      class = "hint",
      "No numerical model attached. You can review the interpretation on its own."
    ))
  }
  d <- p$prediction$summary$mean_difference
  b <- p$prediction$summary$batch_difference
  units <- p$claim$units
  shiny::tagList(
    if (!is.null(plot_id)) inquiry_prior_output(plot_id),
    shiny::tags$p(sprintf(
      "Expected mean difference: %.2f %s. Central 90%% interval: %.2f to %.2f %s.",
      d$mean,
      units,
      d$lower,
      d$upper,
      units
    )),
    if (!is.null(d$probability_above)) {
      shiny::tags$p(sprintf(
        "Prior probability above %s %s: %.1f%%.",
        p$claim$threshold,
        units,
        100 * d$probability_above
      ))
    },
    shiny::tags$p(sprintf(
      "Two future measurements: central 90%% interval %.2f to %.2f %s.",
      b$lower,
      b$upper,
      units
    )),
    inquiry_field("Model assumptions", p$candidate$assumptions),
    shiny::tags$p(sprintf(
      "Correlation of uncertain means: %s. Known measurement SDs: %s %s.",
      p$candidate$correlation,
      paste(p$candidate$batch_sd, collapse = ", "),
      units
    )),
    shiny::tags$p(
      class = "hint",
      "These are consequences of the stated model, not observations or evidence that the belief is true."
    )
  )
}

# The reactive state the inquiry's controllers share.
inquiry_state <- function(input, initial) {
  current <- shiny::reactiveVal(initial)
  latest <- shiny::reactive({
    if (is.null(current())) NULL else utils::tail(current()$revisions, 1)[[1]]
  })
  visible <- shiny::reactive({
    if (is.null(current())) {
      return(NULL)
    }
    n <- suppressWarnings(as.integer(input$revision))
    if (
      length(n) != 1 || is.na(n) || n < 1 || n > length(current()$revisions)
    ) {
      return(latest())
    }
    current()$revisions[[n]]
  })
  list(
    current = current,
    latest = latest,
    visible = visible,
    proposal = shiny::reactiveVal(NULL),
    editing_proposal = shiny::reactiveVal(NULL),
    forms = shiny::reactiveVal(list()),
    status = shiny::reactiveVal(
      if (!is.null(inquiry_opening(initial))) {
        "Exploring leaves the saved decision unchanged."
      } else {
        "Your record takes shape as we talk."
      }
    ),
    transcript = shiny::reactiveVal(list()),
    runtime_activity = shiny::reactiveVal(inquiry_saved_activity(initial)),
    model_version = shiny::reactiveVal(0L)
  )
}

inquiry_server <- function(
  input,
  output,
  session,
  initial = NULL,
  chat_factory = NULL,
  agent_factory = NULL,
  history_dir = NULL,
  model = NULL,
  example = NULL
) {
  if (!is.null(model)) {
    initial <- record_model_world(
      initial %||% model_world_inquiry(model),
      model
    )
  }
  decision_history_server("decision")
  state <- inquiry_state(input, initial)
  current <- state$current
  proposal <- state$proposal
  status <- state$status
  transcript <- state$transcript
  model_version <- state$model_version
  safely <- function(code) {
    tryCatch(force(code), error = function(e) {
      status(cli::ansi_strip(conditionMessage(e)))
      shiny::showNotification(
        cli::ansi_strip(conditionMessage(e)),
        type = "error"
      )
      invisible(NULL)
    })
  }
  # The current Deputy agent and the chat bound to it; both change when the
  # person switches models or conversations.
  agent <- new.env(parent = emptyenv())
  agent$client <- safely(inquiry_new_agent(chat_factory, agent_factory))
  agent$chat <- NULL
  if (
    is.null(chat_factory) &&
      is.null(agent_factory) &&
      !is.null(inquiry_opening(initial))
  ) {
    status("Explore the study here. Connect a model for answers in chat.")
  }
  # Controllers created below, which earlier callbacks reach once they exist.
  decision_cards <- question_cards <- lifecycle <- controls <- NULL
  editor <- form_controls <- NULL
  assistant <- new_proposal_session(
    function() shiny::isolate(current()),
    function(p) proposal(p),
    model = if (is.null(agent$client)) {
      "local-guide"
    } else {
      agent$client$get_model()
    },
    provider = if (is.null(agent$client)) "local" else "deputy",
    general = TRUE,
    result_display = function(name, args, result, id, value) {
      if (identical(name, "show_evidence")) {
        evidence$decorate(result, value)
      } else {
        decision_cards$decorate(name, args, result, id, value)
      }
    },
    get_form_state = function() {
      if (is.null(form_controls)) {
        return(list())
      }
      shiny::isolate(form_controls$form_state())
    },
    publish_form = function(draft) {
      saved <- shiny::isolate(state$forms())
      # The latest draft is the last one.
      saved[[draft$form]] <- NULL
      saved[[draft$form]] <- draft
      state$forms(saved)
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage(
        "suppose-open-section",
        workbench_form_section(draft$form)
      )
    },
    get_workspace = function() {
      if (is.function(agent$client$inquiry_workspace)) {
        agent$client$inquiry_workspace()
      }
    }
  )
  assistant$messages <- initial$conversation %||%
    latest_initial_messages(initial)
  transcript(assistant$messages)
  busy <- function(
    message = "Finish or cancel the response before changing the record."
  ) {
    if (
      assistant$phase == "running" ||
        (!is.null(agent$chat) && agent$chat$status() == "streaming")
    ) {
      abort_suppose(
        message,
        "busy"
      )
    }
  }
  evidence <- inquiry_evidence_binding(
    input,
    output,
    session,
    current,
    function() busy("Finish or cancel the response before switching evidence."),
    safely
  )
  shiny::observeEvent(input$toggle_record, {
    # A drawer click during startup can precede the initial workspace message.
    session$sendCustomMessage("suppose-study", "close")
    shinychat::chat_drawer_toggle("inquiry")
  })
  shiny::observe({
    model_version()
    p <- proposal()
    fs <- state$forms()
    rec <- current()
    label <- inquiry_record_button_label(p, fs)
    waiting <- !identical(label, "Record")
    shiny::updateActionButton(session, "toggle_record", label = label)
    session$sendCustomMessage("suppose-record-waiting", waiting)
    session$sendCustomMessage(
      "suppose-section-badges",
      inquiry_section_badges(rec, p, fs)
    )
    session$sendCustomMessage(
      "suppose-active-panels",
      inquiry_active_panels(rec, fs, agent$client)
    )
  })
  output$record_status_strip <- shiny::renderUI({
    inquiry_record_strip_ui(current(), proposal(), state$forms())
  })
  output$welcome_mode_banner <- shiny::renderUI({
    model_version()
    inquiry_welcome_banner_ui(agent$client)
  })
  output$runtime_badge <- shiny::renderUI({
    model_version()
    inquiry_runtime_badge(agent$client)
  })
  output$model_label <- shiny::renderText({
    model_version()
    if (is.null(agent$client)) {
      if (!is.null(inquiry_opening(current()))) {
        "Local guide \u00b7 Connect AI"
      } else {
        "Local guide"
      }
    } else if (grepl("muse", agent$client$get_model())) {
      "Muse \u25be"
    } else {
      paste(agent$client$get_model(), "\u25be")
    }
  })
  output$status <- shiny::renderText(status())
  inquiry_prepare_agent(agent$client, assistant$messages, initial)
  shiny::observeEvent(
    input$inquiry_user_input,
    safely({
      message <- input$inquiry_user_input
      if (is.list(message)) {
        message <- paste(
          vapply(
            message,
            function(m) if (is.character(m)) m else ellmer::contents_text(m),
            character(1)
          ),
          collapse = "\n"
        )
      }
      check_text(message, "message")
      if (is.null(current())) {
        current(elicitation_record(
          claim(message, input$author %||% "You"),
          "My inquiry"
        ))
      }
      id <- assistant$begin(message)
      lifecycle$bind_analysis_capture(id)
      transcript(assistant$messages)
      client <- agent$client
      if (!is.null(client)) {
        assistant$request$runtime_previous_id <- client$last_run()$run_id
        extras <- if (is.function(client$inquiry_extra_tools)) {
          client$inquiry_extra_tools()
        } else {
          list()
        }
        client$set_tools(c(
          assistant$tools(id),
          question_cards$tool(id),
          extras
        ))
        client$set_system_prompt(inquiry_context_prompt(
          client$get_system_prompt(),
          evidence$context(assistant$request)
        ))
        status(
          "Thinking through your question. Suggestions will appear for review when the response finishes."
        )
      } else {
        c <- state$latest()$claim
        question <- if (is.null(c$target)) {
          "What would you observe or compare to tell whether this belief holds?"
        } else if (is.null(c$scope)) {
          "Who or what does this concern, and under what circumstances?"
        } else {
          "What evidence would make you reconsider this belief?"
        }
        reviewed_study <- !is.null(inquiry_opening(current()))
        response <- if (reviewed_study) {
          "I saved your question in this chat. Choose Connect AI to ask a model, or use Saved decision to explore the evidence here."
        } else {
          paste(
            "Local guide: I saved your message. A model is not connected, so I haven't interpreted it automatically.",
            question,
            "You can organize your answer in 'Edit the interpretation yourself'."
          )
        }
        assistant$finish(id, response)
        transcript(assistant$messages)
        shinychat::chat_append("inquiry", response)
        status(
          if (reviewed_study) {
            "Local guide is on. The saved decision is unchanged."
          } else {
            "Message retained. Use the editor to organize your interpretation, or connect a model for conversational help."
          }
        )
      }
    }),
    priority = 100
  )
  decision_cards <- inquiry_chat_cards(
    input,
    output,
    session,
    proposal,
    current,
    running = function() {
      transcript()
      assistant$phase == "running"
    },
    act = function(action, request_id, author) {
      editor$change_proposal(action, request_id, author)
    },
    review = function(...) editor$accept(..., inline = TRUE)
  )
  question_cards <- inquiry_question_cards(
    input,
    output,
    session,
    messages = function() {
      transcript()
      assistant$messages
    },
    running = function() {
      transcript()
      assistant$phase == "running"
    },
    submit = function(message) {
      agent$chat$update_user_input(value = message, submit = TRUE, focus = TRUE)
    }
  )
  conversation <- inquiry_history_binding(
    input,
    output,
    session,
    agent,
    state,
    history_dir,
    assistant,
    decision_cards,
    question_cards,
    evidence,
    busy,
    safely,
    capture_activity = function() lifecycle$capture_activity(),
    reset_runtime = function() lifecycle$reset_runtime(),
    restore_forms = function(saved, record) {
      form_controls$restore(saved, record)
    }
  )
  if (!is.null(agent$client)) {
    conversation$bind_chat()
  }
  lifecycle <- inquiry_agent_lifecycle(
    input,
    session,
    agent,
    state,
    assistant,
    busy,
    bind_chat = conversation$bind_chat,
    register_chat = function(chat) controls$register(chat),
    reset_world = function() {
      if (!is.null(form_controls)) {
        form_controls$world$reset()
      }
    }
  )
  output$analyses <- shiny::renderUI(analysis_inventory_ui(current()))
  controls <- inquiry_controls(
    input,
    output,
    session,
    current_agent = function() {
      model_version()
      agent$client
    },
    switch_agent = lifecycle$switch_agent,
    busy = busy,
    status = status,
    open_tools = function() tools_panel$open(),
    open_world = function() show_world(),
    open_examples = function() show_examples(),
    open_import = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "import-panel")
    },
    open_files = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "artifact-panel")
    },
    open_extension = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "extension-panel")
    },
    open_design = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "design-panel")
    },
    open_forecast = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "forecast-panel")
    },
    open_submodels = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "projection-panel")
    },
    open_regression = function() {
      shinychat::chat_drawer_show("inquiry", session = session)
      session$sendCustomMessage("suppose-open-section", "regression-panel")
    },
    open_sensitivity = function() {
      shinychat::chat_drawer_show("inquiry")
      session$sendCustomMessage(
        "suppose-open-section",
        if (
          length(Filter(
            function(e) e$choice != "neither",
            current()$regressions
          ))
        ) {
          "regression_sensitivity-panel"
        } else {
          "sensitivity-panel"
        }
      )
    },
    open_test = function() {
      shinychat::chat_drawer_show("inquiry")
      session$sendCustomMessage(
        "suppose-open-section",
        if (
          length(Filter(
            function(e) e$choice != "neither",
            current()$regressions
          ))
        ) {
          "regression_test-panel"
        } else {
          "prospective-panel"
        }
      )
    }
  )
  tools_panel <- inquiry_tools_server(
    input,
    output,
    session,
    current_agent = function() {
      model_version()
      agent$client
    },
    available_tools = function() {
      model_version()
      inquiry_agent_tools(agent$client, assistant)
    },
    configure = function(config) {
      busy()
      lifecycle$switch_agent(agent$client$inquiry_reconfigure(config))
    },
    submit = function(message, send_now) {
      agent$chat$update_user_input(
        value = message,
        submit = send_now,
        focus = TRUE
      )
    },
    running = function() {
      !is.null(agent$chat) && identical(agent$chat$status(), "streaming")
    },
    activity = state$runtime_activity,
    busy = busy,
    status = status
  )
  if (!is.null(agent$chat)) {
    controls$register(agent$chat)
  }
  # Let URL restoration choose the conversation before replaying a portable
  # record. Older shinychat versions have no history readiness callback.
  if (!is.null(history_dir) && is.function(agent$chat$history$on_ready)) {
    agent$chat$history$on_ready(function(context) {
      conversation$restore_initial()
    })
  } else {
    shiny::observeEvent(TRUE, conversation$restore_initial(), once = TRUE)
  }
  for (nm in c("work", "service", "research")) {
    local({
      example <- nm
      shiny::observeEvent(input[[paste0("example_", example)]], {
        value <- switch(
          example,
          work = "I think fewer recurring meetings would help our team finish work sooner. How could we examine that?",
          service = "I think customers would pay for help migrating their data. Which assumptions should I examine first?",
          research = "I think longer exposure changes the response, but I am not sure whether I mean an average effect or more variation."
        )
        shinychat::update_chat_user_input(
          "inquiry",
          value = value,
          focus = TRUE
        )
      })
    })
  }
  show_world <- function(asked = NULL) {
    shiny::showModal(shiny::modalDialog(
      form_controls$world$ui(asked),
      title = "The world implied by a model",
      size = "l",
      easyClose = FALSE,
      footer = shiny::modalButton("Back to my conversation")
    ))
  }
  for (id in c("open_world", "open_world_welcome", "open_world_record")) {
    local({
      button <- id
      shiny::observeEvent(input[[button]], show_world())
    })
  }
  saved_query <- shiny::parseQueryString(
    shiny::isolate(session$clientData$url_search) %||% ""
  )
  if (!is.null(model) && is.null(saved_query$shinychat_conversation_id)) {
    session$onFlushed(show_world, once = TRUE)
  }
  if (!is.null(example) && is.null(saved_query$shinychat_conversation_id)) {
    target_panel <- worked_example_panel(example)
    session$onFlushed(
      function() {
        shinychat::chat_drawer_show("inquiry", session = session)
        if (!is.null(target_panel)) {
          session$sendCustomMessage("suppose-open-section", target_panel)
        }
      },
      once = TRUE
    )
  }
  show_examples <- function() {
    shiny::showModal(shiny::modalDialog(
      worked_examples_ui(),
      title = "Learn with worked examples",
      size = "l",
      easyClose = TRUE,
      footer = shiny::modalButton("Back to my conversation")
    ))
  }
  shiny::observeEvent(input$open_examples, show_examples())
  shiny::observeEvent(input$open_examples_welcome, show_examples())
  shiny::observeEvent(input$open_models_welcome, controls$handlers$model())
  shiny::observeEvent(input$open_review_panel, {
    shinychat::chat_drawer_show("inquiry", session = session)
    session$sendCustomMessage("suppose-open-section", "review-panel")
  })
  shiny::observeEvent(input$open_reopen_welcome, {
    shinychat::chat_drawer_show("inquiry", session = session)
    session$sendCustomMessage("suppose-open-section", "files-panel")
  })
  editor <- inquiry_editor_server(
    input,
    output,
    session,
    state,
    assistant,
    busy,
    safely,
    decline = function(request_id) decision_cards$decline(request_id)
  )
  form_controls <- inquiry_forms_server(
    input,
    output,
    session,
    state,
    assistant,
    busy,
    model,
    open_worlds = function(model, comparison) {
      show_world(list(model = model, comparison = comparison))
    }
  )
  conversation$serve_files()
  invisible(list(
    record = current,
    forms = state$forms,
    activity = state$runtime_activity,
    tools = tools_panel,
    cards = decision_cards,
    questions = question_cards,
    proposal = proposal,
    status = status,
    transcript = transcript,
    assistant = assistant,
    controls = controls,
    switch_agent = lifecycle$switch_agent,
    reset_runtime = lifecycle$reset_runtime,
    client = function() agent$client
  ))
}

latest_initial_messages <- function(record) {
  if (is.null(record)) {
    return(list())
  }
  utils::tail(record$revisions, 1)[[
    1
  ]]$assistance$proposal$context$messages %||%
    list()
}

inquiry_change_summary <- function(old, proposed) {
  labels <- c(
    wording = "Belief or question",
    target = "Target",
    scope = "Scope",
    horizon = "Time horizon",
    units = "Units",
    expectations = "Expectations",
    assumptions = "Assumptions",
    unresolved = "Open questions"
  )
  changed <- names(labels)[
    !vapply(
      names(labels),
      function(nm) identical(old[[nm]], proposed[[nm]]),
      logical(1)
    )
  ]
  value <- function(x) {
    if (is.null(x) || !length(x)) "Not specified" else paste(x, collapse = "; ")
  }
  shiny::tags$details(
    shiny::tags$summary("What would change"),
    shiny::tags$ul(lapply(changed, function(nm) {
      shiny::tags$li(
        shiny::tags$strong(paste0(labels[[nm]], ": ")),
        value(old[[nm]]),
        " -> ",
        value(proposed[[nm]])
      )
    }))
  )
}

inquiry_record_button_label <- function(proposal, forms = list()) {
  pending_proposal <- !is.null(proposal)
  waiting_artifacts <- length(artifact_drafts(forms))
  waiting_forms <- length(forms) - waiting_artifacts
  total <- as.integer(pending_proposal) + waiting_artifacts + waiting_forms
  if (total == 0L) {
    return("Record")
  }
  if (pending_proposal && waiting_artifacts == 0L && waiting_forms == 0L) {
    return("Record \u00b7 suggestion ready")
  }
  sprintf("Record \u00b7 %d waiting", total)
}

inquiry_runtime_badge <- function(agent) {
  config <- inquiry_agent_config(agent)
  bundles <- config$bundles %||% character()
  has_console <- "console" %in% bundles
  has_r <- "r" %in% bundles
  has_shell <- "shell" %in% bundles
  open_tools <- c(if (has_r) "R", if (has_shell) "Shell")
  if (has_console && !length(open_tools)) {
    return(shiny::tags$span(
      class = "runtime-badge runtime-badge-sandbox",
      title = "Code runs in an operating-system sandbox",
      "Sandbox on"
    ))
  }
  if (has_console && length(open_tools)) {
    open_label <- paste(open_tools, collapse = " + ")
    open_desc <- paste(
      c(
        if (has_r) "unsandboxed Run R code",
        if (has_shell) "unsandboxed Shell commands"
      ),
      collapse = " and "
    )
    return(shiny::tags$span(
      class = "runtime-badge runtime-badge-open",
      title = paste(
        "Sandboxed Console is enabled alongside",
        open_desc,
        "(outside the sandbox)"
      ),
      paste("Sandbox +", open_label)
    ))
  }
  if (length(open_tools)) {
    open_label <- paste(open_tools, collapse = " + ")
    open_desc <- paste(
      c(if (has_r) "Run R code", if (has_shell) "Shell commands"),
      collapse = " and "
    )
    return(shiny::tags$span(
      class = "runtime-badge runtime-badge-open",
      title = paste(open_desc, "enabled without a sandbox"),
      paste(open_label, "on")
    ))
  }
  NULL
}

inquiry_section_badges <- function(record, proposal = NULL, forms = list()) {
  form_names <- names(forms) %||% character()
  waiting_files <- length(artifact_drafts(forms))
  count_badge <- function(n, draft = FALSE) {
    if (isTRUE(draft)) {
      return(list(badge = "draft", attention = TRUE))
    }
    if (n > 0L) list(badge = as.character(n), attention = FALSE) else NULL
  }
  n_rates <- length(record$rates) + length(record$forecasts)
  if (n_rates == 0L) {
    n_rates <- length(record$cohorts)
  }
  out <- list(
    `artifact-panel` = if (waiting_files > 0L) {
      list(
        badge = paste(waiting_files, "waiting"),
        attention = TRUE
      )
    } else {
      count_badge(length(record$artifacts))
    },
    `import-panel` = count_badge(0L, draft = "import" %in% form_names),
    `measurements-panel` = count_badge(length(record$observations)),
    `learning-panel` = count_badge(length(record$updates)),
    `regression-panel` = count_badge(
      length(record$regressions),
      draft = "regression" %in% form_names
    ),
    `forecast-panel` = count_badge(
      n_rates,
      draft = any(grepl("^forecast_", form_names))
    ),
    `projection-panel` = count_badge(length(record$projections)),
    `prospective-panel` = count_badge(length(record$commitments)),
    `sensitivity-panel` = count_badge(
      length(record$sensitivities),
      draft = "sensitivity" %in% form_names
    ),
    `extension-panel` = count_badge(
      length(record$model_extensions),
      draft = "extension" %in% form_names
    ),
    `design-panel` = count_badge(
      length(record$research_designs),
      draft = "design" %in% form_names
    ),
    `regression_test-panel` = count_badge(
      length(record$regression_commitments),
      draft = "regression_test" %in% form_names
    ),
    `regression_sensitivity-panel` = count_badge(
      length(record$regression_sensitivities),
      draft = "regression_sensitivity" %in% form_names
    ),
    `analyses-panel` = count_badge(length(record$analyses)),
    `history-panel` = if (length(record$revisions) > 1L) {
      list(
        badge = paste(length(record$revisions), "revs"),
        attention = FALSE
      )
    } else {
      NULL
    }
  )
  out
}

inquiry_record_strip_ui <- function(record, proposal = NULL, forms = list()) {
  jump_pill <- function(label, target, modifier = "info") {
    shiny::tags$button(
      type = "button",
      class = paste0("status-pill status-pill-", modifier, " drawer-jump"),
      `data-target` = target,
      label
    )
  }
  pills <- list()
  if (is.null(record)) {
    pills <- c(
      pills,
      list(shiny::tags$span(
        class = "status-pill status-pill-muted",
        "New inquiry"
      ))
    )
  } else {
    rev_n <- length(record$revisions)
    latest <- record$revisions[[rev_n]]
    if (is.null(latest$acceptance)) {
      pills <- c(
        pills,
        list(shiny::tags$span(
          class = "status-pill status-pill-muted",
          sprintf("Revision %d, unreviewed", rev_n)
        ))
      )
    } else {
      accepted_label <- if (
        identical(latest$acceptance$kind, "interpretation")
      ) {
        sprintf("Revision %d, meaning accepted", rev_n)
      } else {
        sprintf("Revision %d, candidate accepted", rev_n)
      }
      pills <- c(
        pills,
        list(shiny::tags$span(
          class = "status-pill status-pill-accepted",
          accepted_label
        ))
      )
    }
  }
  if (!is.null(proposal)) {
    pills <- c(
      pills,
      list(jump_pill("Suggestion waiting", "proposal_card", "attention"))
    )
  }
  waiting_files <- length(artifact_drafts(forms))
  if (waiting_files > 0L) {
    pills <- c(
      pills,
      list(jump_pill(
        sprintf(
          "%d sandbox %s",
          waiting_files,
          if (waiting_files == 1L) "file" else "files"
        ),
        "artifact-panel",
        "attention"
      ))
    )
  }
  other_forms <- setdiff(names(forms), names(artifact_drafts(forms)))
  if (length(other_forms) > 0L) {
    pills <- c(
      pills,
      list(jump_pill(
        if (length(other_forms) == 1L) {
          "Draft form ready"
        } else {
          sprintf("%d draft forms", length(other_forms))
        },
        workbench_form_section(utils::tail(other_forms, 1L)),
        "attention"
      ))
    )
  }
  if (!is.null(record)) {
    n_obs <- length(record$observations)
    if (n_obs > 0L) {
      pills <- c(
        pills,
        list(jump_pill(
          sprintf("%d %s", n_obs, if (n_obs == 1L) "dataset" else "datasets"),
          "measurements-panel"
        ))
      )
    }
    n_reg <- length(record$regressions)
    if (n_reg > 0L) {
      pills <- c(
        pills,
        list(jump_pill(
          sprintf(
            "%d %s",
            n_reg,
            if (n_reg == 1L) "regression" else "regressions"
          ),
          "regression-panel"
        ))
      )
    }
    n_fc <- length(record$forecasts)
    n_rt <- length(record$rates)
    if (n_fc > 0L) {
      pills <- c(
        pills,
        list(jump_pill(
          sprintf("%d %s", n_fc, if (n_fc == 1L) "forecast" else "forecasts"),
          "forecast-panel"
        ))
      )
    } else if (n_rt > 0L) {
      pills <- c(
        pills,
        list(jump_pill(
          sprintf("%d %s", n_rt, if (n_rt == 1L) "rate" else "rates"),
          "forecast-panel"
        ))
      )
    }
    n_proj <- length(record$projections)
    if (n_proj > 0L) {
      pills <- c(
        pills,
        list(jump_pill(
          sprintf(
            "%d %s",
            n_proj,
            if (n_proj == 1L) "submodel" else "submodels"
          ),
          "projection-panel"
        ))
      )
    }
    n_an <- length(record$analyses)
    if (n_an > 0L) {
      pills <- c(
        pills,
        list(jump_pill(
          sprintf("%d %s", n_an, if (n_an == 1L) "analysis" else "analyses"),
          "analyses-panel"
        ))
      )
    }
  }
  shiny::tagList(pills)
}

inquiry_welcome_banner_ui <- function(
  agent,
  providers = inquiry_detected_providers(),
  can_connect = rlang::is_installed("deputy", version = deputy_version) &&
    rlang::is_installed("ellmer")
) {
  if (!is.null(agent)) {
    return(NULL)
  }
  provider_names <- vapply(providers, `[[`, character(1), "label")
  shiny::tags$div(
    class = "welcome-local-card",
    shiny::tags$p(
      class = "welcome-local-title",
      "Local guide mode"
    ),
    shiny::tags$p(
      class = "welcome-local-body",
      "No AI model is connected. Model worlds, the five worked examples, Rates and forecasts, Regression, and the Record editor work without an API key."
    ),
    if (length(provider_names) && isTRUE(can_connect)) {
      shiny::tags$div(
        class = "welcome-local-connect",
        shiny::tags$span(
          class = "hint",
          paste0(
            "Local API keys found (",
            paste(provider_names, collapse = ", "),
            ")."
          )
        ),
        shiny::actionButton(
          "open_models_welcome",
          "Connect a model",
          class = "btn-sm btn-outline-primary"
        )
      )
    } else {
      shiny::tags$p(
        class = "hint welcome-local-tip",
        "For conversational drafting, launch with ",
        shiny::tags$code("suppose_app(chat = ellmer::chat_openai())"),
        " or set ",
        shiny::tags$code("OPENROUTER_API_KEY", .noWS = "after"),
        "."
      )
    }
  )
}

inquiry_active_panels <- function(record, forms = list(), agent = NULL) {
  optional <- c(
    "expectation_check-panel",
    "model_reference-panel",
    "artifact-panel",
    "measurements-panel",
    "learning-panel",
    "regression-panel",
    "projection-panel",
    "prospective-panel",
    "sensitivity-panel",
    "extension-panel",
    "design-panel",
    "regression_test-panel",
    "regression_sensitivity-panel",
    "analyses-panel"
  )
  form_names <- names(forms) %||% character()
  bundles <- inquiry_agent_config(agent)$bundles %||% character()
  revs <- if (is.list(record)) record$revisions else list()
  has_candidate <- any(vapply(
    revs,
    function(e) !is.null(e$candidate),
    logical(1)
  ))
  has_judgments <- any(vapply(
    revs,
    function(e) length(e$judgments) > 0L,
    logical(1)
  ))
  has_chosen_reg <- is.list(record) &&
    length(Filter(
      function(e) !identical(e$choice, "neither"),
      record$regressions
    )) >
      0L
  has_obs <- is.list(record) && length(record$observations) > 0L
  has_upd <- is.list(record) && length(record$updates) > 0L

  active <- character()
  add_if <- function(cond, id) {
    if (isTRUE(cond)) active <<- c(active, id)
  }
  add_if(has_candidate || has_judgments, "expectation_check-panel")
  add_if(
    has_candidate || (is.list(record) && length(record$model_references) > 0L),
    "model_reference-panel"
  )
  add_if(
    "console" %in%
      bundles ||
      length(artifact_drafts(forms)) > 0L ||
      (is.list(record) && length(record$artifacts) > 0L),
    "artifact-panel"
  )
  add_if(
    has_obs || (is.list(record) && length(record$commitments) > 0L),
    "measurements-panel"
  )
  add_if(has_candidate || has_upd, "learning-panel")
  add_if(
    has_obs ||
      (is.list(record) &&
        (length(record$predictors) > 0L || length(record$regressions) > 0L)) ||
      "regression" %in% form_names,
    "regression-panel"
  )
  add_if(
    is.list(record) &&
      (length(record$projections) > 0L || length(record$model_worlds) > 0L),
    "projection-panel"
  )
  add_if(
    has_candidate ||
      has_upd ||
      (is.list(record) && length(record$commitments) > 0L),
    "prospective-panel"
  )
  add_if(
    has_upd ||
      (is.list(record) && length(record$sensitivities) > 0L) ||
      "sensitivity" %in% form_names,
    "sensitivity-panel"
  )
  add_if(
    has_candidate ||
      (is.list(record) && length(record$model_extensions) > 0L) ||
      "extension" %in% form_names,
    "extension-panel"
  )
  add_if(
    has_chosen_reg ||
      (is.list(record) && length(record$research_designs) > 0L) ||
      "design" %in% form_names,
    "design-panel"
  )
  add_if(
    has_chosen_reg ||
      (is.list(record) && length(record$regression_commitments) > 0L) ||
      "regression_test" %in% form_names,
    "regression_test-panel"
  )
  add_if(
    has_chosen_reg ||
      (is.list(record) && length(record$regression_sensitivities) > 0L) ||
      "regression_sensitivity" %in% form_names,
    "regression_sensitivity-panel"
  )
  add_if(
    (is.list(record) && length(record$analyses) > 0L) ||
      any(c("console", "r") %in% bundles),
    "analyses-panel"
  )
  list(active = as.list(unique(active)), optional = as.list(optional))
}
