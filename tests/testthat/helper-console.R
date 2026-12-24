# A stand-in for the mcp.console package and its executable. `answer` gets the
# arguments of one call and returns Console's reply to it. `log` keeps what
# Suppose asked for, and how many connections are open.
fake_console <- function(answer = function(arguments) console_says("[done]")) {
  log <- new.env(parent = emptyenv())
  log$calls <- list()
  log$open <- 0L
  log$started <- 0L
  client <- list(
    load_config = function(project, project_file = "default", overrides) {
      log$project <- project
      log$project_file <- project_file
      log$overrides <- overrides
      list(
        sandbox = list(
          profile = "read_only",
          network = "restricted",
          filesystem = overrides$sandbox$filesystem
        ),
        inherit_environment = FALSE
      )
    },
    tools = function(config, project) {
      log$started <- log$started + 1L
      log$open <- log$open + 1L
      list(send = fake_console_tool(answer, log))
    }
  )
  list(client = client, log = log)
}

# As in mcp.console, a call carries a marker for each argument left out, and
# the connection ends when nothing refers to the tool any more.
fake_console_tool <- function(answer, log) {
  connection <- new.env(parent = emptyenv())
  reg.finalizer(connection, function(e) log$open <- log$open - 1L)
  omitted <- new.env(parent = emptyenv())
  invoke <- function(...) {
    force(connection)
    given <- Filter(function(x) !identical(x, omitted), list(...))
    log$calls <- c(log$calls, list(given))
    answer(given)
  }
  fields <- c(
    "r",
    "python",
    "sql",
    "note",
    "timeout_ms",
    "control",
    "stdin",
    "requirements"
  )
  call <- function() NULL
  formals(call) <- stats::setNames(rep(list(omitted), length(fields)), fields)
  values <- stats::setNames(lapply(fields, as.name), fields)
  body(call) <- as.call(c(list(invoke), values))
  types <- lapply(stats::setNames(fields, fields), function(field) {
    if (field == "timeout_ms") {
      ellmer::type_integer(field, required = FALSE)
    } else if (field == "requirements") {
      ellmer::type_object(field, .required = FALSE)
    } else {
      ellmer::type_string(field, required = FALSE)
    }
  })
  ellmer::tool(
    call,
    name = "send",
    description = "Run one cell.",
    arguments = types,
    convert = FALSE
  )
}

console_says <- function(...) {
  contents <- lapply(list(...), function(x) {
    if (is.character(x)) ellmer::ContentText(x) else x
  })
  ellmer::ContentToolResult(
    value = if (length(contents) == 1L) contents[[1]] else contents,
    extra = list(
      "io.modelcontextprotocol/serverInfo" = list(
        name = "mcp-console",
        version = "0.4.0"
      )
    )
  )
}

# What Console adds to a reply while the cell is still running.
console_still_running <- function(output = "", phase = "") {
  console_says(paste0(
    output,
    "\n[elapsed: 0.1s since admission",
    phase,
    "]\n[running; poll with an empty send]"
  ))
}

# Replies in order, the last one repeated.
console_replies <- function(...) {
  replies <- list(...)
  function(arguments) {
    reply <- replies[[1]]
    if (length(replies) > 1L) {
      replies <<- replies[-1]
    }
    reply
  }
}

fake_console_image <- function() {
  ellmer::ContentImageInline(type = "image/png", data = "iVBORw0KGgo=")
}

local_fake_console <- function(console, env = parent.frame()) {
  local_mocked_bindings(
    console_installed = function() TRUE,
    console_client = function() console$client,
    console_program = function() "/opt/mcp-console",
    console_run = fake_console_program(),
    .env = env
  )
}

# The mcp-console program: `sandbox` is how its sandbox answers.
fake_console_program <- function(
  sandbox = list(status = 0L, output = "R version 4.6.2")
) {
  function(program, arguments) {
    if (identical(arguments, "--version")) {
      list(status = 0L, output = "mcp-console 0.4.0")
    } else {
      sandbox
    }
  }
}

# What a person reads, one line for each paragraph.
status_text <- function(...) {
  html <- as.character(console_status_ui(...))
  html <- gsub("\\s+", " ", gsub("</(p|li|summary)>", "\001", html))
  text <- trimws(strsplit(gsub("<[^>]*>", "", html), "\001")[[1]])
  text <- gsub("&quot;", "\"", gsub("\\s+", " ", text), fixed = FALSE)
  writeLines(text[nzchar(text)])
}

fixture_console_agent <- function(
  base_url = "http://127.0.0.1:3893/v1",
  folder = tempdir()
) {
  suppose_agent(
    ellmer::chat_openai_compatible(
      base_url = base_url,
      model = "fixture",
      credentials = function() "fixture",
      echo = "none"
    ),
    bundles = "console",
    working_dir = folder
  )
}
