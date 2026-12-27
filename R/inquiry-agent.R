# The oldest Deputy the workbench accepts. The APIs it uses, such as RSession,
# AskUserDeferred and tool_metadata(), are older. An R crash under Shiny
# after a tool error was fixed during 0.0.0.9009 (JamesHWade/deputy#297).
# DESCRIPTION declares the same floor.
deputy_version <- "0.0.0.9009"

#' Create the Deputy agent used by the inquiry workbench
#'
#' The returned Deputy Agent is passed directly to `shinychat::chat_server()`.
#' Suppose attaches its session-bound inquiry and form-drafting tools, plus
#' guiding questions when supported and sandbox file staging when `console` is
#' enabled. Deputy owns model execution, permissions, usage limits, streaming
#' and cancellation. Optional bundles of tools are disabled by default and can
#' be enabled in the Tools modal.
#'
#' @section Running code:
#' Two bundles run code, and both keep its objects for one conversation.
#'
#' `console` runs R, Python and SQL (through DuckDB) in an operating-system
#' sandbox. It needs
#' [mcp.console](https://posit-dev.github.io/mcp-console/r/), which starts the
#' `mcp-console` program from the `PATH`, or gets it with uv.
#'
#' * Code can write only to a temporary folder and to one that Suppose makes for
#'   it under `.suppose/console` in the working folder. Both are removed when the
#'   conversation closes. It has no network access.
#' * Code can also make a model snapshot, a comparison of submodels, or a table of
#'   measurements or predictors for your record. Chat offers it in the Record
#'   drawer, and only you can add it.
#' * Code can read the files that your account can read, and what it prints goes
#'   to your model provider. Suppose blocks the usual places for keys, such as
#'   `~/.Renviron` and `~/.ssh`, and passes on none of your environment
#'   variables except ordinary system ones. Other private files stay readable.
#' * In the workbench, code can read the data attached to the record. Suppose
#'   writes read-only copies to a folder under `.suppose/console` in the working
#'   folder, brings them up to date before each cell, and removes them when the
#'   conversation closes. Nothing reads them back, so they cannot change the
#'   record.
#' * If code needs a package that is missing, Console can download and install
#'   it into its own cache. That is a separate step with its own sandbox.
#' * Console keeps a recording of all code and output, by default under
#'   `~/.agents/console/sessions`. Nothing is removed from it, and it stays
#'   after the conversation closes.
#'
#' Suppose sets these limits itself. Your global Console settings still apply to
#' the rest, such as languages, packages and caches. Settings inside the working
#' folder are ignored, because they can choose which programs to run.
#'
#' `r` runs R in a separate process without a sandbox, with your account's
#' access. It needs nothing beyond Deputy.
#' @param chat An ellmer Chat, defaulting to [suppose_muse()].
#' @param usage_limits Optional Deputy UsageLimits. Defaults to eight model
#'   requests and sixteen tool calls per response, failing on limit exhaustion.
#' @param context_policy Optional Deputy ContextPolicy.
#' @param bundles Optional bundles of tools: `files`, `write`, `web`, `console`,
#'   `r`, `shell`. See "Running code" for `console` and `r`.
#' @param working_dir Existing working folder. File writes are restricted to this
#'   folder. File reads and trusted R/shell execution use the local account's access;
#'   the working folder is not an OS sandbox. `console` starts in this folder.
#' @param conversation_id Immutable identity for this open conversation.
#'   Defaults to a fresh local identifier. Reopening starts R and Console again,
#'   without earlier objects.
#' @return A fresh `deputy::Agent` for one workbench session.
#' @export
suppose_agent <- function(
  chat = suppose_muse(),
  usage_limits = NULL,
  context_policy = NULL,
  bundles = character(),
  working_dir = getwd(),
  conversation_id = basename(tempfile("inquiry_"))
) {
  rlang::check_installed("deputy", version = deputy_version)
  extras <- inquiry_extra_tools(bundles)
  if ("console" %in% bundles) {
    check_console_installed()
  }
  check_text(working_dir, "working_dir")
  if (!dir.exists(working_dir)) {
    abort_suppose("Choose an existing working folder.", "tools")
  }
  working_dir <- normalizePath(working_dir, mustWork = TRUE)
  config <- list(
    bundles = unique(bundles),
    working_dir = working_dir,
    conversation_id = conversation_id,
    usage_limits = usage_limits %||%
      deputy::UsageLimits(
        max_requests = 8,
        max_tool_calls = 16,
        on_exceed = "error"
      ),
    context_policy = context_policy %||% deputy::ContextPolicy()
  )
  # Capture a fresh transport before Deputy installs run callbacks. Reconfiguration
  # preserves provider credentials/parameters without copying an old Agent's hooks.
  template <- chat$clone(deep = TRUE)
  rebuild <- function(config) {
    do.call(suppose_agent, c(list(chat = template$clone(deep = TRUE)), config))
  }
  agent <- inquiry_agent_class(rebuild, config, extras)$new(
    chat = chat,
    tools = extras,
    system_prompt = inquiry_prompt(),
    permissions = inquiry_permissions(bundles, working_dir),
    working_dir = working_dir,
    usage_limits = config$usage_limits,
    context_policy = config$context_policy,
    run_context = list(suppose_conversation = conversation_id),
    enable_file_checkpointing = FALSE,
    agent_name = "Suppose"
  )
  agent$set_tools(agent$inquiry_extra_tools())
  agent
}

deputy_run_receipt <- function(agent) {
  r <- agent$last_run()
  if (is.null(r)) {
    return(NULL)
  }
  list(
    runtime = "deputy",
    model = agent$get_model(),
    runtime_version = as.character(utils::packageVersion("deputy")),
    run_id = r$run_id,
    agent_id = r$agent_id,
    session_id = r$session_id,
    stop_reason = r$stop_reason,
    duration = r$duration,
    usage = lapply(
      stats::setNames(
        c(
          "requests",
          "tool_calls",
          "input_tokens",
          "output_tokens",
          "total_tokens"
        ),
        c(
          "requests",
          "tool_calls",
          "input_tokens",
          "output_tokens",
          "total_tokens"
        )
      ),
      function(nm) S7::prop(r$usage, nm)
    )
  )
}

# Deputy's Agent with the inquiry's R session, Console and tool settings.
# Streaming is Deputy's own: it takes shinychat's spliced input and resets a
# reused cancelled controller once a run is accepted.
inquiry_agent_class <- function(
  rebuild = NULL,
  config = NULL,
  extras = list()
) {
  self <- private <- super <- NULL # R6 supplies these bindings.
  R6::R6Class(
    "SupposeAgent",
    inherit = deputy::Agent,
    private = list(
      inquiry_runtime = NULL,
      inquiry_console = NULL,
      inquiry_record = NULL,
      inquiry_copy = NULL,
      inquiry_results = NULL
    ),
    public = list(
      inquiry_config = function() config,
      # `record()` gives the record as it is now, or NULL. The workbench sets
      # it, so that Console code can read the data attached to the record.
      inquiry_use_record = function(record) {
        private$inquiry_record <- record
        invisible(self)
      },
      inquiry_extra_tools = function() {
        tools <- extras
        if ("r" %in% config$bundles) {
          if (is.null(private$inquiry_runtime)) {
            private$inquiry_runtime <- deputy::RSession$new(self)
          }
          tools <- c(
            Filter(function(tool) tool@name != "run_r_code", tools),
            private$inquiry_runtime$tools()
          )
        }
        if ("console" %in% config$bundles) {
          if (is.null(private$inquiry_console)) {
            parent <- console_parent(config$working_dir)
            private$inquiry_copy <- console_record_copy(
              config$working_dir,
              parent
            )
            private$inquiry_results <- console_results(
              config$working_dir,
              parent
            )
            private$inquiry_console <- tryCatch(
              console_session(
                config$working_dir,
                prepare = function() {
                  if (is.function(private$inquiry_record)) {
                    private$inquiry_copy$update(private$inquiry_record())
                  }
                },
                results = private$inquiry_results$path
              ),
              error = function(e) {
                private$inquiry_results$remove()
                stop(e)
              }
            )
          }
          tool <- private$inquiry_console$tool
          if (!is.null(private$inquiry_results$folder)) {
            tool@description <- paste0(
              tool@description,
              console_results_text(private$inquiry_results$folder)
            )
          }
          if (
            is.function(private$inquiry_record) &&
              !is.null(private$inquiry_record())
          ) {
            tool@description <- paste0(
              tool@description,
              console_record_text(private$inquiry_copy$folder)
            )
          }
          tools <- c(tools, list(tool))
        }
        tools
      },
      # A cell can use what the cell before it made, so Console's calls run in
      # order. The controller is how Stop reaches a cell that is running.
      stream_async = function(
        ...,
        tool_mode = c("concurrent", "sequential"),
        controller = NULL
      ) {
        tool_mode <- match.arg(tool_mode)
        if (!is.null(private$inquiry_console)) {
          tool_mode <- "sequential"
          controller <- controller %||% ellmer::stream_controller()
          private$inquiry_console$watch(controller)
        }
        super$stream_async(
          ...,
          tool_mode = tool_mode,
          controller = controller
        )
      },
      # Where sandboxed code leaves files that chat can offer for the record, or
      # NULL without a sandbox or a folder.
      inquiry_workspace = function() {
        console <- private$inquiry_console
        folder <- private$inquiry_results$folder
        if (is.null(folder) || is.null(console) || !console$is_open()) {
          return(NULL)
        }
        list(
          working_dir = config$working_dir,
          folder = folder,
          is_running = console$is_running,
          running_at = console$running_at
        )
      },
      inquiry_close = function() {
        if (!is.null(private$inquiry_runtime)) {
          private$inquiry_runtime$close()
        }
        private$inquiry_runtime <- NULL
        if (!is.null(private$inquiry_console)) {
          # Kept, so that nothing starts it again after this agent has closed.
          private$inquiry_console$close()
          private$inquiry_copy$remove()
          private$inquiry_results$remove()
        }
        invisible(NULL)
      },
      inquiry_r_status = function() {
        if (is.null(private$inquiry_runtime)) {
          NULL
        } else {
          private$inquiry_runtime$status()
        }
      },
      inquiry_reconfigure = function(settings) {
        if (is.null(rebuild)) {
          abort_suppose("This agent cannot be reconfigured.", "tools")
        }
        rebuild(settings)
      }
    )
  )
}
