# An execution journal does not change the scientific basis of a proposal.
proposal_basis_id <- function(x) {
  x$analyses <- NULL
  if (x$schema_version == 6L) {
    x$schema_version <- if (!is.null(x$updates)) {
      5L
    } else if (!is.null(x$observations)) {
      4L
    } else if (!is.null(x$conversation)) {
      3L
    } else if (
      any(vapply(x$revisions, function(e) !is.null(e$assistance), logical(1)))
    ) {
      2L
    } else {
      1L
    }
  }
  object_id(x)
}

#' Retain a code execution with its scientific context
#'
#' Stores the code of one R, Python or SQL execution with its ordered output
#' and static PNG plots, as plain data. The context identifies the record
#' inputs that were available; it does not certify that generated code used them
#' correctly. Live objects are never stored, and an analysis never changes a
#' claim, a commitment or an accepted revision.
#'
#' The workbench calls this for every execution in a conversation. Call it
#' yourself to keep one that was run elsewhere.
#'
#' @section Execution records:
#' `execution` is a list with these fields.
#'
#' * `schema_version`: `2L`.
#' * `runtime`: `"mcp-console"` or `"deputy"`, and `runtime_version`, its
#'   version.
#' * `language`: `"r"`, `"python"` or `"sql"`.
#' * `sandboxed`: whether an operating-system sandbox limited the code.
#' * `code`: the code, as it was run.
#' * `session_id` and `execution_id`: together they identify the execution.
#' * `generation`: counts how often the session has started without earlier
#'   objects, from 1. `fresh` is `TRUE` for the first execution of a generation,
#'   and `reset_reason` says why the earlier objects were lost, or is `NULL`.
#' * `outcome`: how it ended, in the runtime's own terms. Console does not report
#'   whether code failed, so its executions are `"finished"` and an error is in
#'   the output. They can also be `"interrupted"`, `"failed"` when Console could
#'   not run the code, or `"running"`.
#' * `segments`: the output in order. A plot is `list(type = "plot", data = )`
#'   with the raw bytes of a PNG file. Anything else has a `type`, such as
#'   `"output"`, and a `text`. Terminal colors are removed from text.
#'
#' Deputy's own version 1 record, `extra$deputy_r`, is also accepted. It is
#' stored in the form above, without fields that version 1 does not define.
#'
#' An execution is stored once. The exception is one that was still
#' `"running"`: when it is recorded again, its output and outcome are brought up
#' to date, and its context stays as it was when the code was sent.
#' @param x An elicitation record.
#' @param execution One execution. See "Execution records".
#' @param source_prompt User message that initiated the response.
#' @param model Model identifier or a descriptive name for a manual analysis.
#' @param request_id Host response identifier.
#' @return A record with an appended sealed analysis, leaving revisions unchanged.
#' @export
record_analysis <- function(x, execution, source_prompt, model, request_id) {
  validate_record(x)
  for (nm in c("source_prompt", "model", "request_id")) {
    check_text(get(nm), nm)
  }
  execution <- new_execution(execution)
  known <- Position(
    function(a) {
      identical(a$execution$session_id, execution$session_id) &&
        identical(a$execution$execution_id, execution$execution_id)
    },
    x$analyses
  )
  if (!is.na(known)) {
    a <- x$analyses[[known]]
    if (!identical(a$execution$outcome, "running")) {
      return(x)
    }
    if (!identical(a$execution$code, execution$code)) {
      abort_suppose(
        "This execution is already recorded with other code.",
        "analysis"
      )
    }
    a <- unclass(a)
    a$id <- a$type <- NULL
    a$execution <- execution
    x$analyses[[known]] <- seal(a, "suppose_analysis")
    validate_record(x)
    return(x)
  }
  revision <- length(x$revisions)
  entry <- x$revisions[[revision]]
  ids <- analysis_inputs(x)
  a <- seal(
    list(
      revision = revision,
      claim_id = entry$claim$id,
      prior_id = entry$candidate$id,
      observation_ids = ids$observation_ids,
      predictor_ids = ids$predictor_ids,
      cohort_ids = ids$cohort_ids,
      source_prompt = source_prompt,
      model = model,
      request_id = request_id,
      execution = execution,
      created_at = now_utc()
    ),
    "suppose_analysis"
  )
  x$analyses <- c(x$analyses, list(a))
  x$schema_version <- max(x$schema_version, 6L)
  validate_record(x)
  x
}

# The data attached to a record, which code may have read.
analysis_inputs <- function(x) {
  ids <- function(entries, id) {
    if (length(entries)) vapply(entries, id, character(1))
  }
  list(
    observation_ids = ids(x$observations, function(a) a$data$id) %||%
      character(),
    predictor_ids = ids(x$predictors, function(d) d$id),
    cohort_ids = ids(x$cohorts, function(a) a$data$id)
  )
}

deputy_execution_fields <- c(
  "schema_version",
  "code",
  "session_id",
  "execution_id",
  "generation",
  "fresh",
  "reset_reason",
  "outcome",
  "segments"
)

execution_fields <- c(
  "schema_version",
  "runtime",
  "runtime_version",
  "language",
  "sandboxed",
  setdiff(deputy_execution_fields, "schema_version")
)

execution_languages <- c(r = "R", python = "Python", sql = "SQL")

# Version 1 is Deputy's own record of its R session, which has no sandbox.
upgrade_execution <- function(execution, runtime_version) {
  execution$schema_version <- 2L
  c(
    execution,
    list(
      runtime = "deputy",
      runtime_version = runtime_version,
      language = "r",
      sandboxed = FALSE
    )
  )[execution_fields]
}

# An execution as a caller gives it, in the form a record stores.
new_execution <- function(execution, call = rlang::caller_env()) {
  version <- if (is.list(execution)) execution$schema_version
  if (!is.numeric(version) || length(version) != 1L || !version %in% 1:2) {
    abort_suppose(
      "Expected a version 2 execution record, or Deputy's version 1.",
      "analysis",
      call = call
    )
  }
  fields <- if (version == 1) deputy_execution_fields else execution_fields
  absent <- setdiff(fields, names(execution))
  if (length(absent)) {
    abort_suppose(
      "Malformed execution record: missing field{?s} {.field {absent}}.",
      "analysis",
      call = call
    )
  }
  # A runtime may add fields. Keep only those the version defines, in this
  # order, so every sealed analysis has one shape.
  execution <- execution[fields]
  execution$schema_version <- as.integer(version)
  if (version == 1) {
    execution <- upgrade_execution(
      execution,
      as.character(utils::packageVersion("deputy"))
    )
  }
  if (!is.list(execution$segments)) {
    abort_suppose("Invalid execution output.", "analysis", call = call)
  }
  execution$segments <- unname(lapply(execution$segments, function(s) {
    if (identical(s$type, "plot")) {
      if (!is.raw(s$data)) {
        abort_suppose("Expected raw PNG plot data.", "analysis", call = call)
      }
      list(
        type = "plot",
        media_type = "image/png",
        data = gsub("[\r\n]", "", jsonlite::base64_enc(s$data))
      )
    } else {
      if (!rlang::is_string(s$text)) {
        abort_suppose("Invalid console output.", "analysis", call = call)
      }
      list(type = s$type, text = terminal_text(s$text))
    }
  }))
  check_execution(execution, "analysis", call = call)
  execution
}

# Text without the escape sequences that color it or move the cursor.
terminal_text <- function(text) {
  text <- cli::ansi_strip(enc2utf8(text))
  gsub("\033", "", gsub("\033[ -/]*[0-~]", "", text), fixed = TRUE)
}

# A stored version 2 execution, whether made here or read from a file.
check_execution <- function(e, class = "record", call = rlang::caller_env()) {
  text <- function(value) rlang::is_string(value) && nzchar(trimws(value))
  bad <- c(
    fields = !identical(names(e), execution_fields),
    runtime = !rlang::is_string(e$runtime, c("mcp-console", "deputy")),
    runtime_version = !text(e$runtime_version),
    language = !rlang::is_string(e$language, names(execution_languages)),
    sandboxed = !rlang::is_bool(e$sandboxed),
    code = !text(e$code),
    session_id = !text(e$session_id),
    execution_id = !text(e$execution_id),
    generation = !rlang::is_scalar_integerish(e$generation) ||
      !isTRUE(e$generation >= 1),
    fresh = !rlang::is_bool(e$fresh),
    reset_reason = !is.null(e$reset_reason) && !text(e$reset_reason),
    outcome = !text(e$outcome)
  )
  if (any(bad)) {
    wrong <- names(bad)[bad]
    abort_suppose(
      "Malformed execution record: check {.field {wrong}}.",
      class,
      call = call
    )
  }
  check_segments(e$segments, class, call)
  invisible(e)
}

check_segments <- function(segments, class, call = rlang::caller_env()) {
  valid <- is.list(segments) && is.null(names(segments))
  for (s in if (valid) segments) {
    valid <- valid &&
      is.list(s) &&
      rlang::is_string(s$type) &&
      nzchar(s$type) &&
      if (identical(s$type, "plot")) {
        setequal(names(s), c("type", "media_type", "data")) &&
          identical(s$media_type, "image/png") &&
          rlang::is_string(s$data) &&
          is_png_base64(s$data)
      } else {
        setequal(names(s), c("type", "text")) && rlang::is_string(s$text)
      }
  }
  if (!valid) {
    abort_suppose(
      "Malformed execution output: expected ordered text and PNG plots.",
      class,
      call = call
    )
  }
  invisible(segments)
}

# Base64 text whose first bytes are the signature of a PNG file.
is_png_base64 <- function(x) {
  nchar(x) %% 4L == 0L &&
    grepl("^iVBORw0KGg[A-Za-z0-9+/]*={0,2}$", x)
}

validate_analyses <- function(x) {
  if (is.null(x$analyses)) {
    return(invisible(x))
  }
  if (x$schema_version < 6 || !is.list(x$analyses)) {
    abort_suppose("Invalid analysis collection.", "record")
  }
  inputs <- analysis_inputs(x)
  for (a in x$analyses) {
    check_seal(a, "suppose_analysis")
    check_count(a$revision, "analysis revision", 1, length(x$revisions))
    e <- x$revisions[[a$revision]]
    if (
      !identical(a$claim_id, e$claim$id) ||
        !identical(a$prior_id, e$candidate$id) ||
        !all(unlist(a$observation_ids) %in% inputs$observation_ids) ||
        !all(unlist(a$predictor_ids) %in% inputs$predictor_ids) ||
        !all(unlist(a$cohort_ids) %in% inputs$cohort_ids)
    ) {
      abort_suppose(
        "Analysis references unavailable scientific inputs.",
        "record"
      )
    }
    # Analyses saved before version 2 hold Deputy's own fields.
    if (identical(as.numeric(a$execution$schema_version), 1)) {
      check_segments(a$execution$segments, "record")
    } else {
      check_execution(a$execution)
    }
  }
  ids <- vapply(
    x$analyses,
    function(a) paste(a$execution$session_id, a$execution$execution_id),
    character(1)
  )
  if (anyDuplicated(ids)) {
    abort_suppose("An execution is recorded more than once.", "record")
  }
  invisible(x)
}

# A stored analysis with its execution in the version 2 form.
analysis_view <- function(a) {
  if (identical(as.numeric(a$execution$schema_version), 1)) {
    a$execution <- upgrade_execution(a$execution, a$runtime_version)
    a$runtime_version <- NULL
  }
  a
}

# Every analysis for a reader of text: plots are named, not included.
analysis_inventory <- function(x) {
  lapply(x$analyses, function(a) {
    a <- plain(analysis_view(a))
    a$type <- NULL
    a$execution$segments <- lapply(a$execution$segments, function(s) {
      if (identical(s$type, "plot")) {
        s$data <- NULL
        s$note <- "The plot is in Saved analyses in the workbench."
      }
      s
    })
    a
  })
}

# The code and output of a stored execution. Without .noWS, the page's own
# indentation becomes part of the code.
execution_code_ui <- function(e) {
  shiny::tags$pre(shiny::tags$code(
    class = paste0("language-", e$language),
    e$code,
    .noWS = "outside"
  ))
}

execution_output_ui <- function(e, alt = "Saved plot from the displayed") {
  # Blank lines between two plots, or alone, would show as empty boxes.
  shown <- Filter(
    function(s) identical(s$type, "plot") || nzchar(trimws(s$text)),
    e$segments
  )
  if (!length(shown)) {
    return(shiny::tags$p("No output."))
  }
  lapply(shown, function(s) {
    if (identical(s$type, "plot")) {
      shiny::tags$img(
        src = paste0("data:image/png;base64,", s$data),
        alt = paste0(alt, " ", execution_languages[[e$language]], " code."),
        style = "max-width:100%;height:auto;"
      )
    } else {
      shiny::tags$pre(paste0(
        if (!s$type %in% c("text", "output")) paste0(s$type, ": "),
        terminal_text(s$text)
      ))
    }
  })
}

analysis_inventory_ui <- function(x) {
  tags <- shiny::tags
  if (!length(x$analyses)) {
    return(tags$p(
      "Code and results will be retained here, independently of model context compaction."
    ))
  }
  lapply(x$analyses, function(a) {
    a <- analysis_view(a)
    e <- a$execution
    language <- execution_languages[[e$language]]
    tags$details(
      tags$summary(
        paste("Revision", a$revision, "\u2014", language, "\u2014", e$outcome),
        tags$span(
          class = if (e$sandboxed) "run-badge" else "run-badge run-badge-open",
          if (e$sandboxed) "Sandboxed" else "No sandbox"
        )
      ),
      inquiry_field("Source request", a$source_prompt),
      inquiry_field("Model", a$model),
      inquiry_field(
        "Run by",
        paste(
          switch(e$runtime, "mcp-console" = "mcp-console", deputy = "Deputy"),
          e$runtime_version
        )
      ),
      inquiry_field(
        "Execution",
        paste(e$session_id, e$execution_id, "generation", e$generation)
      ),
      tags$p(
        "Context references identify available inputs and assumptions; review the code to check how they were used. Reopened analyses are saved results; live variables start fresh."
      ),
      inquiry_field("Prior", a$prior_id),
      inquiry_field("Measurements", unlist(a$observation_ids)),
      inquiry_field("Predictors", unlist(a$predictor_ids)),
      inquiry_field("Cohort results", unlist(a$cohort_ids)),
      if (e$runtime == "mcp-console" && e$outcome == "finished") {
        tags$p(
          class = "hint",
          "Console does not say whether code failed. Read the output for errors."
        )
      },
      if (e$outcome == "running") {
        tags$p(
          class = "hint",
          "This code was still running when the assistant last looked, so its output may be incomplete."
        )
      },
      execution_code_ui(e),
      execution_output_ui(e)
    )
  })
}
