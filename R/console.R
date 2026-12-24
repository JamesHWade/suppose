# The optional Console: posit-dev's mcp-console, which runs R, Python and SQL
# in an operating-system sandbox and keeps their objects for one conversation
# (ADR-0002). Suppose reaches it through the mcp.console package. Everything
# that depends on that package is in this file.

console_installed <- function() rlang::is_installed("mcp.console")

# Kept apart so tests can stand in for the package and its executable.
console_client <- function() {
  list(
    load_config = mcp.console::load_console_config,
    tools = mcp.console::console_tools
  )
}

check_console_installed <- function(call = rlang::caller_env()) {
  if (!console_installed()) {
    abort_suppose(
      c(
        "The sandboxed Console needs the {.pkg mcp.console} package, which is not installed.",
        i = "Install it with {.code {console_install_code}}.",
        i = "Or use the {.val r} bundle, which runs R without a sandbox."
      ),
      "console",
      call = call
    )
  }
  invisible(NULL)
}

# What Suppose decides about every Console, whatever a settings file says.
# Code reads files but changes none outside its own temporary folder and the
# folder for its `results`, it has no network, and one conversation has one set
# of objects. Code is written by a model that sends what it reads to a provider,
# so it does not start with the keys that Suppose itself was started with.
console_settings <- function(working_dir, results = NULL) {
  list(
    sandbox = list(
      profile = "read_only",
      network = FALSE,
      filesystem = c(
        list(deny = console_private_paths(working_dir)),
        if (!is.null(results)) list(read_write = list(results))
      )
    ),
    inherit_environment = FALSE,
    environment = console_environment(),
    # Preparing a package is a separate step, which may need a proxy setting.
    resolver = list(inherit_environment = TRUE),
    sessions = list(max = 1),
    tool = list(parameters = list(session = list(enabled = FALSE)))
  )
}

# Variables that locate programs, libraries, locales and temporary files.
console_environment <- function(host = Sys.getenv()) {
  base <- c(
    "PATH",
    "HOME",
    "USER",
    "LOGNAME",
    "SHELL",
    "TERM",
    "LANG",
    "TZ",
    "R_USER",
    "LD_LIBRARY_PATH",
    "JAVA_HOME",
    "RETICULATE_PYTHON",
    "RETICULATE_PYTHON_ENV",
    "SYSTEMROOT",
    "SYSTEMDRIVE",
    "WINDIR",
    "COMSPEC",
    "PATHEXT",
    "USERPROFILE",
    "APPDATA",
    "LOCALAPPDATA",
    "PROGRAMDATA",
    "PROGRAMFILES"
  )
  names <- names(host)
  kept <- toupper(names) %in% base | grepl("^LC_", names)
  c(
    stats::setNames(as.character(host[kept]), names[kept]),
    R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
    # R would otherwise read the keys that people keep in ~/.Renviron.
    R_ENVIRON_USER = nullfile()
  )
}

# Files where people keep passwords and keys. Only paths that exist, because
# protecting a missing one can create it.
console_private_paths <- function(working_dir, home = path.expand("~")) {
  paths <- c(
    file.path(working_dir, c(".Renviron", ".env")),
    file.path(
      home,
      c(
        ".Renviron",
        ".ssh",
        ".gnupg",
        ".aws",
        ".azure",
        ".kube",
        ".config/gcloud",
        ".config/gh",
        ".docker/config.json",
        ".netrc",
        ".npmrc",
        ".pypirc",
        ".git-credentials"
      )
    )
  )
  unique(normalizePath(paths[file.exists(paths)]))
}

# The settings as Console itself resolved them.
check_console_sandbox <- function(
  config,
  results = NULL,
  call = rlang::caller_env()
) {
  config <- as.list(config)
  sandbox <- config$sandbox
  paths <- function(x) {
    normalizePath(as.character(unlist(x)), winslash = "/", mustWork = FALSE)
  }
  if (
    !is.list(sandbox) ||
      !identical(sandbox$profile, "read_only") ||
      !identical(sandbox$network, "restricted") ||
      !identical(paths(sandbox$filesystem$read_write), paths(results)) ||
      !isFALSE(config$inherit_environment)
  ) {
    abort_suppose(
      "Console did not accept the sandbox settings that Suppose requires, so it was not started.",
      "console",
      call = call
    )
  }
  invisible(config)
}

# A project's own Console settings can choose programs to run and widen what
# they may do, so opening a folder never applies them. The person's own global
# settings still choose languages, packages and caches.
console_connect <- function(
  working_dir,
  client = console_client(),
  results = NULL
) {
  tools <- tryCatch(
    {
      config <- client$load_config(
        project = working_dir,
        project_file = NULL,
        overrides = console_settings(working_dir, results)
      )
      check_console_sandbox(config, results)
      client$tools(config, project = working_dir)
    },
    # One handler: a second would also catch what the first one signals.
    error = function(e) {
      if (inherits(e, "suppose_error")) {
        stop(e)
      }
      reason <- cli::ansi_strip(conditionMessage(e))
      abort_suppose(
        c(
          "The sandboxed Console could not start.",
          x = "{reason}",
          i = "Suppose looks for the {.file mcp-console} program on the {.envvar PATH}, then asks uv for it. To install it, run {.code uv tool install mcp-console}."
        ),
        "console"
      )
    }
  )
  if (is.null(tools$send)) {
    abort_suppose(
      "This version of Console does not offer the {.fn send} tool that Suppose uses.",
      "console"
    )
  }
  tools$send
}

# Console answers a call when its cell ends or the wait runs out, and R can do
# nothing else until then. So each request returns almost at once, and Suppose
# asks again between other work until the wait the model chose has passed.
console_first_wait_ms <- 100L
console_default_wait_ms <- 60000
console_poll_seconds <- c(0.1, 0.2, 0.4, 0.8, 1.5)
console_text_limit <- 8192L

console_running_notice <- paste0(
  "\n?(\\[elapsed: [^\n]*\\]\n)?",
  "\\[running; poll with an empty send\\]\\s*$"
)

# One conversation's Console. The tool holds this object and not the
# connection: Console stops when its last tool is garbage collected, and a
# conversation's history keeps every tool it has called. `prepare()` runs
# before each cell. `results` is the one folder where code can write.
console_session <- function(
  working_dir,
  client = console_client(),
  prepare = function() NULL,
  results = NULL
) {
  connection <- console_connect(working_dir, client, results)
  tool <- console_tool(connection, send = function(arguments) send(arguments))
  journal <- console_journal()
  controller <- NULL
  busy <- FALSE

  request <- function(arguments) {
    if (is.null(connection)) {
      abort_suppose("This conversation's Console has closed.", "console")
    }
    console_reply(do.call(connection, arguments))
  }
  stopped <- function() isTRUE(controller$cancelled)
  # The result of a call, with what it ran for the record's journal.
  answer <- function(arguments, replies, started, stopped = FALSE) {
    result <- console_result(replies)
    executions <- journal$record(arguments, replies, stopped, started)
    result@extra$suppose_executions <- executions
    result@extra$display <- console_display(result, executions)
    result
  }

  send <- function(arguments) {
    if (busy) {
      abort_suppose(
        "Console is still running the previous cell. Wait for its result first.",
        "console"
      )
    }
    if (any(c("r", "python", "sql") %in% names(arguments))) {
      prepare()
    }
    asked <- arguments
    wait <- console_wait_ms(arguments$timeout_ms)
    arguments$timeout_ms <- as.integer(min(wait, console_first_wait_ms))
    started <- Sys.time()
    deadline <- started + wait / 1000
    reply <- request(arguments)
    if (!reply$running || Sys.time() >= deadline) {
      return(answer(asked, list(reply), started))
    }
    busy <<- TRUE
    replies <- list(reply)
    stopping <- FALSE
    promises::promise(function(resolve, reject) {
      settle <- function(expr) {
        tryCatch(
          {
            finished <- force(expr)
            if (finished) {
              busy <<- FALSE
              resolve(answer(asked, replies, started, stopping))
            }
          },
          error = function(e) {
            busy <<- FALSE
            reject(e)
          }
        )
      }
      check <- function(count) {
        settle({
          stopping <<- stopped()
          replies[[length(replies) + 1L]] <<- request(
            if (stopping) {
              list(control = "interrupt", timeout_ms = 0L)
            } else {
              list(timeout_ms = 0L)
            }
          )
          latest <- replies[[length(replies)]]
          finished <- stopping ||
            !latest$running ||
            Sys.time() >= deadline ||
            console_text_bytes(replies) >= console_text_limit
          if (!finished) {
            again(count + 1L)
          }
          finished
        })
      }
      again <- function(count) {
        delay <- console_poll_seconds[min(count, length(console_poll_seconds))]
        later::later(function() check(count), delay)
      }
      again(1L)
    })
  }

  list(
    tool = tool,
    # The controller that Stop cancels, for the response that is starting.
    watch = function(value) controller <<- value,
    is_open = function() !is.null(connection),
    is_running = function() busy || journal$is_open(),
    running_at = journal$running_at,
    close = function() {
      if (!is.null(connection)) {
        connection <<- NULL
        gc(verbose = FALSE)
      }
      invisible(NULL)
    }
  )
}

console_wait_ms <- function(value) {
  if (is.numeric(value) && length(value) == 1L && isTRUE(value >= 0)) {
    value
  } else {
    console_default_wait_ms
  }
}

# Console's own tool with Suppose's way of waiting. An argument the model left
# out arrives as the marker Console uses for its default, and is dropped.
console_tool <- function(definition, send) {
  ellmer::tool(
    console_forward(formals(definition), send),
    definition@description,
    arguments = definition@arguments@properties,
    name = definition@name,
    convert = definition@convert,
    # True because of the sandbox in console_settings(): nothing the code does
    # lasts outside Console's temporary folder or reaches another computer.
    annotations = ellmer::tool_annotations(
      title = "Run code in the sandbox",
      read_only_hint = FALSE,
      destructive_hint = FALSE,
      open_world_hint = FALSE,
      # Chat otherwise folds several calls into one line, and hides the plots.
      grouping = "none"
    )
  )
}

# Made here so that the function keeps `send` and not Console's own tool, which
# would hold the connection open.
console_forward <- function(arguments, send) {
  force(send)
  fun <- function() {
    given <- as.list(environment())
    send(Filter(function(value) !is.environment(value), given))
  }
  formals(fun) <- arguments
  fun
}

# One reply as ordered text and images. A reply that Console marks as failed
# comes back without the wrapper that a successful one has.
console_reply <- function(value) {
  failed <- !inherits(value, "ellmer::ContentToolResult")
  contents <- if (failed) value else value@value
  if (!is.list(contents)) {
    contents <- list(contents)
  }
  last <- if (length(contents)) contents[[length(contents)]]
  running <- inherits(last, "ellmer::ContentText") &&
    grepl(console_running_notice, last@text)
  list(
    contents = contents,
    running = running,
    failed = failed,
    extra = if (failed) list() else value@extra
  )
}

console_text <- function(contents) {
  texts <- Filter(function(x) inherits(x, "ellmer::ContentText"), contents)
  vapply(texts, function(x) x@text, character(1))
}

console_text_bytes <- function(replies) {
  sum(nchar(
    unlist(lapply(replies, function(reply) console_text(reply$contents))),
    type = "bytes"
  ))
}

# Several replies as one result, without the notices in between. The last
# reply keeps its notice, so the model knows whether to ask again.
console_result <- function(replies) {
  last <- replies[[length(replies)]]
  earlier <- lapply(utils::head(replies, -1L), function(reply) {
    n <- length(reply$contents)
    if (reply$running) {
      reply$contents[[n]] <- ellmer::ContentText(
        sub(console_running_notice, "", reply$contents[[n]]@text)
      )
    }
    reply$contents
  })
  contents <- console_join_text(c(
    unlist(earlier, recursive = FALSE),
    last$contents
  ))
  images <- length(contents) > length(console_text(contents))
  if (last$failed && !images) {
    return(ellmer::ContentToolResult(
      error = paste(console_text(contents), collapse = "\n"),
      extra = last$extra
    ))
  }
  ellmer::ContentToolResult(
    value = if (length(contents) == 1L) contents[[1L]] else contents,
    extra = last$extra
  )
}

console_join_text <- function(contents) {
  out <- list()
  for (content in contents) {
    if (inherits(content, "ellmer::ContentText")) {
      if (!nzchar(content@text)) {
        next
      }
      previous <- if (length(out)) out[[length(out)]]
      if (inherits(previous, "ellmer::ContentText")) {
        out[[length(out)]] <- ellmer::ContentText(
          paste0(previous@text, content@text)
        )
        next
      }
    }
    out[[length(out) + 1L]] <- content
  }
  out
}

# How chat shows a result: the code that ran and its output in order, as for
# Deputy's R tool. Chat has its own way to show a failed call.
console_display <- function(result, executions) {
  if (!is.null(result@error)) {
    return(NULL)
  }
  if (!length(executions)) {
    contents <- if (is.list(result@value)) result@value else list(result@value)
    text <- paste(console_text(contents), collapse = "\n")
    return(list(title = "Sandbox", text = terminal_text(text)))
  }
  shown <- lapply(executions, new_execution)
  languages <- vapply(
    shown,
    function(e) execution_languages[[e$language]],
    character(1)
  )
  running <- shown[[length(shown)]]$outcome == "running"
  list(
    title = paste0(
      paste(unique(languages), collapse = " and "),
      " in the sandbox",
      if (running) ", still running"
    ),
    open = TRUE,
    show_request = FALSE,
    html = shiny::HTML(as.character(shiny::tagList(lapply(
      shown,
      function(e) {
        shiny::tags$div(
          class = "console-result",
          shiny::tags$details(
            shiny::tags$summary(paste(
              "Details:",
              execution_languages[[e$language]],
              "code"
            )),
            execution_code_ui(e)
          ),
          execution_output_ui(e, alt = "Plot from the")
        )
      }
    ))))
  )
}
