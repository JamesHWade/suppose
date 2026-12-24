# What Console ran, as executions for the record's journal (R/analysis.R).
#
# Console answers calls, not cells: a cell that outlasts its wait gives the
# rest of its output to later calls. Console runs one cell at a time and
# refuses another until it has handed over all output of the last one, so what
# a call returns belongs to the cell that is open.

console_languages <- c("r", "python", "sql")

console_waiting_notice <- "\n?\\[waiting for stdin\\]\\s*$"
console_ended_notice <- "\n?\\[(done|idle)\\]\\s*$"
console_busy_notice <- "worker is already evaluating a cell"
console_lost_notice <- "[worker stopped: in-memory state lost]"

# One conversation's cells. `record()` takes one call's arguments and the
# replies to it, and returns the executions that it started, continued or
# ended. `stopped` says that the person pressed Stop.
console_journal <- function(session_id = basename(tempfile("console_"))) {
  cell <- NULL
  count <- 0L
  generation <- 1L
  used <- FALSE
  lost <- NULL

  # Console starts without objects again, after a restart or a crash.
  start_again <- function(reason) {
    if (used) {
      generation <<- generation + 1L
      used <<- FALSE
      lost <<- reason
    }
  }
  open <- function(language, code, version) {
    count <<- count + 1L
    cell <<- list(
      schema_version = 2L,
      runtime = "mcp-console",
      runtime_version = version,
      language = language,
      # check_console_sandbox() allows no other Console.
      sandboxed = TRUE,
      code = code,
      session_id = session_id,
      execution_id = paste0("cell-", count),
      generation = generation,
      fresh = !used,
      reset_reason = if (!used) lost,
      outcome = "running",
      segments = list()
    )
    used <<- TRUE
  }
  stopping <- FALSE
  end <- function(outcome) {
    ended <- cell
    ended$outcome <- if (stopping) "interrupted" else outcome
    cell <<- NULL
    stopping <<- FALSE
    ended
  }

  record <- function(arguments, replies, stopped = FALSE) {
    given <- names(arguments)
    language <- intersect(console_languages, given)
    control <- arguments$control
    acts <- any(c(language, "control", "stdin") %in% given)
    # Console refuses two languages at once, and empty code does nothing.
    code <- if (length(language) == 1L) arguments[[language]]
    if (!rlang::is_string(code) || !nzchar(trimws(code))) {
      language <- character()
    }
    done <- list()
    text <- unlist(lapply(replies, function(r) console_text(r$contents)))
    crashed <- any(grepl(console_lost_notice, text, fixed = TRUE))
    # Console answers a call that it cannot take with an error, and does none
    # of it: an open cell keeps running. It also refuses code for a moment
    # after a crash, while it starts again. Other code that fails before it
    # runs, such as when a package cannot be installed, is still an execution.
    if (acts && replies[[1L]]$failed && !crashed) {
      busy <- any(grepl(console_busy_notice, text, fixed = TRUE))
      if (!is.null(cell) || !length(language) || busy) {
        return(done)
      }
    }
    if (!is.null(cell)) {
      stopping <<- stopping || stopped || !is.null(control)
      if (length(language)) {
        done <- list(end("finished"))
      }
    }
    if (identical(control, "restart") && is.null(cell)) {
      start_again("restart")
    }
    if (length(language)) {
      open(language, code, console_version(replies))
      stopping <<- stopped
    }
    if (is.null(cell)) {
      # It can also crash between two cells, and say so later.
      if (crashed) {
        start_again("Console stopped")
      }
      return(done)
    }
    # A note, or a list of packages, says nothing about an open cell, unless
    # the cell is gone.
    if (any(c("note", "requirements") %in% given) && !acts && !crashed) {
      return(done)
    }
    cell$segments <<- console_segments(c(
      cell$segments,
      unlist(lapply(replies, console_reply_segments), recursive = FALSE)
    ))
    last <- replies[[length(replies)]]
    if (
      last$running || any(grepl(console_waiting_notice, utils::tail(text, 1)))
    ) {
      return(c(done, list(cell)))
    }
    done <- c(done, list(end(if (last$failed) "failed" else "finished")))
    if (identical(control, "restart") && !length(language)) {
      start_again("restart")
    } else if (!identical(control, "restart") && crashed) {
      start_again("Console stopped")
    }
    done
  }
  list(record = record, is_open = function() !is.null(cell))
}

console_version <- function(replies) {
  for (reply in replies) {
    version <- reply$extra[["io.modelcontextprotocol/serverInfo"]]$version
    if (rlang::is_string(version)) {
      return(version)
    }
  }
  "unknown"
}

# A reply's output in order, without the notices about the state of the cell.
console_reply_segments <- function(reply) {
  Filter(
    Negate(is.null),
    lapply(reply$contents, function(content) {
      if (inherits(content, "ellmer::ContentText")) {
        text <- content@text
        for (notice in c(
          console_running_notice,
          console_waiting_notice,
          console_ended_notice
        )) {
          text <- sub(notice, "", text)
        }
        # A new line can arrive on its own, between two other pieces.
        if (nzchar(text)) list(type = "output", text = text)
      } else if (
        inherits(content, "ellmer::ContentImageInline") &&
          identical(content@type, "image/png")
      ) {
        list(type = "plot", data = jsonlite::base64_dec(content@data))
      } else {
        list(type = "output", text = "[output that cannot be saved]")
      }
    })
  )
}

# Text that arrived in pieces, as one piece.
console_segments <- function(segments) {
  out <- list()
  for (segment in segments) {
    n <- length(out)
    if (n && segment$type == "output" && out[[n]]$type == "output") {
      out[[n]]$text <- paste0(out[[n]]$text, segment$text)
    } else {
      out[[n + 1L]] <- segment
    }
  }
  out
}
