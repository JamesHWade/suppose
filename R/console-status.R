# Whether the sandboxed Console can run here, for the Tools window: is the
# package installed, is its program, and does the sandbox start on this
# computer. Starting an empty sandbox takes a fraction of a second, so the
# answer is found each time and not remembered.

console_install_code <- "pak::pak(\"github::posit-dev/mcp-console/r\")"

# Kept apart so tests can stand in for the program.
console_program <- function() unname(Sys.which("mcp-console"))

console_run <- function(program, arguments) {
  output <- suppressWarnings(system2(
    program,
    shQuote(arguments),
    stdout = TRUE,
    stderr = TRUE,
    timeout = 10
  ))
  list(
    status = attr(output, "status") %||% 0L,
    output = cli::ansi_strip(as.character(output))
  )
}

# `state` is "missing" without the package, "download" when uv would have to
# fetch the program, "blocked" when the sandbox does not start, and "ready".
# Some Linux systems and containers do not allow a sandbox.
console_status <- function() {
  if (!console_installed()) {
    return(list(state = "missing"))
  }
  program <- console_program()
  if (!nzchar(program)) {
    return(list(state = "download"))
  }
  tryCatch(
    {
      version <- console_run(program, "--version")
      trial <- console_run(
        program,
        c(
          "--no-config",
          "sandbox",
          "-c",
          "sandbox.profile=read_only",
          "-c",
          "sandbox.network=restricted",
          "--",
          file.path(R.home("bin"), "R"),
          "--version"
        )
      )
      failed <- Filter(function(run) run$status != 0L, list(version, trial))
      list(
        state = if (length(failed)) "blocked" else "ready",
        program = program,
        version = sub("^mcp-console\\s+", "", version$output[1]),
        reason = if (length(failed)) console_failure(failed[[1]])
      )
    },
    error = function(e) {
      list(state = "blocked", program = program, reason = conditionMessage(e))
    }
  )
}

console_failure <- function(run) {
  if (run$status == 124L) {
    return("It did not finish within 10 seconds.")
  }
  lines <- trimws(run$output)
  lines <- lines[nzchar(lines)]
  if (length(lines)) {
    lines[1]
  } else {
    paste0("It stopped with status ", run$status, ".")
  }
}

# `bundles` and `working_dir` are those of the open conversation.
console_status_ui <- function(
  status,
  bundles = character(),
  working_dir = NULL
) {
  on <- "console" %in% bundles
  tags <- shiny::tags
  own_settings <- !is.null(working_dir) &&
    file.exists(file.path(working_dir, ".agents", "console", "config.yaml"))
  shiny::tagList(
    if (status$state == "missing") {
      tags$p(
        class = "hint",
        tags$strong("Not installed."),
        "To use it, run",
        tags$code(console_install_code),
        "in R, then open Tools again."
      )
    } else if (status$state == "blocked") {
      tags$p(
        class = "record-alert",
        tags$strong("The sandbox does not start on this computer,"),
        "so this tool cannot run code here.",
        tags$code(status$program),
        "said:",
        status$reason
      )
    } else if (status$state == "download") {
      tags$p(
        class = "hint",
        if (on) {
          shiny::tagList(
            tags$strong("On."),
            "uv supplies the",
            tags$code("mcp-console"),
            "program, so the sandbox was not tested here. If it cannot start, no code runs."
          )
        } else {
          shiny::tagList(
            tags$strong("Needs one download."),
            "Turning this on gets the",
            tags$code("mcp-console"),
            "program with uv, which can take a minute."
          )
        }
      )
    } else {
      tags$p(
        class = "hint",
        tags$strong(if (on) "On." else "Ready."),
        paste0(
          "mcp-console ",
          status$version,
          " is installed, and its sandbox starts on this computer."
        ),
        if (!on) "This is the safer way to run code."
      )
    },
    if (on && "r" %in% bundles) {
      tags$p(
        class = "record-alert",
        "Run R code is on too. It has no sandbox, and the model can choose either."
      )
    },
    if (own_settings && status$state != "missing") {
      tags$p(
        class = "hint",
        "This folder has its own Console settings. Suppose ignores them, because they can choose which programs to run."
      )
    },
    if (status$state %in% c("ready", "download")) {
      tags$details(
        class = "hint",
        tags$summary("What the sandbox allows"),
        tags$ul(
          tags$li(
            tags$strong("Reading:"),
            "the files your account can read, except the usual places for keys. What code prints goes to your model provider."
          ),
          tags$li(
            tags$strong("Writing:"),
            "only new files, in a temporary folder and in one under .suppose/console in the working folder. Both are removed when the conversation closes."
          ),
          tags$li(
            tags$strong("Network:"),
            "none. A missing package is downloaded in a separate step."
          ),
          tags$li(
            tags$strong("Your record:"),
            "read-only copies of its data. Code cannot change the record."
          )
        )
      )
    }
  )
}
