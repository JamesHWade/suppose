# The host links a campaign to one investigation. The name alone is reusable,
# and the latest claim can change as the investigation progresses.
history_identity <- function(record) {
  list(record_id = record$record_id, claim_id = record$revisions[[1]]$claim$id)
}

# Run only the installed commands. Never forward the Shiny process environment,
# a browser-supplied destination, or adapter diagnostics to another party.
history_exchange <- function(config, request) {
  rlang::check_installed("processx")
  link <- config$history
  writing <- request$op %in% c("prepare", "record")
  if (writing) {
    stopifnot(identical(link[["allow_record"]], TRUE))
  }
  check_text(link$python, "python")
  check_text(link$data_dir, "data_dir")
  stopifnot(
    fs::is_absolute_path(link$python),
    fs::is_absolute_path(link$data_dir)
  )
  input <- withr::local_tempfile()
  jsonlite::write_json(request, input, auto_unbox = TRUE, null = "null")
  notice <- shiny::showNotification(
    switch(
      request$op,
      list = "Looking up decisions\u2026",
      read = "Checking the decision and its evidence\u2026",
      prepare = "Checking the corrected evidence\u2026",
      record = "Recording your decision\u2026"
    ),
    duration = NULL
  )
  on.exit(shiny::removeNotification(notice))
  result <- processx::run(
    link$python,
    c(
      "-I",
      "-m",
      if (writing) {
        "measure_service.decision_record"
      } else {
        "measure_service.decision_history"
      }
    ),
    env = c(
      MEASURE_MCP_DATA_DIR = link$data_dir,
      MEASURE_BO_API_ROOT = config$endpoint,
      MEASURE_BO_API_KEY = config$api_key
    ),
    stdin = input,
    stderr = NULL,
    timeout = 30,
    cleanup_tree = TRUE,
    encoding = "UTF-8"
  )
  # The adapter accepts a 512 kB index page and emits a trailing newline.
  stopifnot(nchar(result$stdout, type = "bytes") <= 512001L)
  jsonlite::parse_json(result$stdout, simplifyVector = FALSE)
}

# Pin the complete receipt for each exact revision. A new page or a refreshed
# index must never replace a retained receipt, even if the scope was edited.
history_key <- function(scope, revision = scope$decision_revision) {
  object_id(list(scope$campaign_id, scope$decision_id, revision))
}

history_pin <- function(pins, receipt, campaign) {
  check_decision_receipt(receipt)
  s <- receipt$scope
  stopifnot(identical(s$campaign_id, campaign))
  key <- history_key(s)
  known <- pins[[key]]
  if (!is.null(known)) {
    stopifnot(
      identical(known$scope, s[names(known$scope)]),
      identical(known$decision_sha256, receipt$decision_sha256)
    )
  }
  pins[[key]] <- receipt
  pins
}

history_index <- function(index, campaign, pins, previous) {
  decision_fields(index, c("version", "campaign_id", "items", "next_cursor"))
  stopifnot(
    identical(index$version, "measurement-decision-index/1"),
    identical(index$campaign_id, campaign),
    is.list(index$items),
    is.null(names(index$items)),
    length(index$items) <= 20L
  )
  cursor <- index$next_cursor
  if (!is.null(cursor)) {
    decision_id(cursor, 4096L)
    stopifnot(length(index$items) > 0L, !cursor %in% previous$cursors)
  }
  for (item in index$items) {
    decision_fields(item, c("receipt", "choice", "reason"))
    decision_id(item$choice)
    decision_id(item$reason, 2000L)
    pins <- history_pin(pins, item$receipt, campaign)
  }
  items <- c(previous$items, index$items)
  stopifnot(
    !anyDuplicated(vapply(items, function(x) x$receipt$decision_sha256, ""))
  )
  list(
    pins = pins,
    state = list(
      status = "index",
      items = items,
      cursor = cursor,
      cursors = c(previous$cursors, cursor)
    )
  )
}

history_analytes <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  stopifnot(is.list(x), is.null(names(x)), !anyDuplicated(x))
  vapply(
    x,
    function(name) {
      decision_id(name)
      name
    },
    ""
  )
}

history_result <- function(response, receipt) {
  fields <- c("version", "report", "correction_status")
  optional <- c("original_missing_analytes", "corrected_missing_analytes")
  decision_fields(response, c(fields, intersect(names(response), optional)))
  stopifnot(identical(response$version, "measurement-history/1"))
  read <- decision_report_parts(response$report, receipt)
  original <- read("original")
  missing <- history_analytes(response$original_missing_analytes)
  status <- response$correction_status
  # A bad replacement cannot displace an independently verified original.
  correction <- NULL
  corrected <- NULL
  if (identical(status, "verified")) {
    correction <- tryCatch(
      {
        new <- check_history_correction(original, read("correction"))
        corrected <- history_analytes(response$corrected_missing_analytes)
        new
      },
      error = function(e) NULL
    )
  }
  if (is.null(correction)) {
    if (!identical(status, "none") || length(read("correction"))) {
      status <- "unavailable"
    }
  }
  list(
    receipt = receipt,
    original = original,
    correction = correction,
    status = status,
    missing = missing,
    corrected = corrected
  )
}

# One controller per session. Resolve the host binding again for every request.
connected_history <- function(session, current, exchange = history_exchange) {
  state <- shiny::reactiveVal(NULL)
  retained <- new.env(parent = emptyenv())
  retained$pins <- list()
  retained$generation <- 0L
  clear <- function() {
    recording$cancel()
    state(NULL)
  }
  connection <- function() {
    provider <- session$userData$suppose_planner
    record <- current()
    if (is.null(provider) || is.null(record)) {
      return(NULL)
    }
    config <- tryCatch(
      planner_connection(provider, session$rootScope()),
      error = function(e) FALSE
    )
    if (identical(config, FALSE)) {
      return(FALSE)
    }
    link <- config[["history"]]
    if (is.null(link)) {
      return(NULL)
    }
    identity <- history_identity(record)
    stopifnot(
      identical(link$record_id, identity$record_id),
      identical(link$claim_id, identity$claim_id)
    )
    for (receipt in link$receipts) {
      retained$pins <- history_pin(retained$pins, receipt, config$campaign_id)
    }
    config$binding <- object_id(list(
      identity,
      config$endpoint,
      config$campaign_id,
      config$api_key,
      link$data_dir,
      link$python
    ))
    config
  }
  fetch <- function(action = "history", value = "", key = "") {
    force(key)
    previous <- state()
    clear()
    retained$generation <- retained$generation + 1L
    if (action == "history") {
      previous <- NULL
    }
    provider <- session$userData$suppose_planner
    record <- current()
    offline <- session$userData$offline_review
    if (
      action == "offline-review" ||
        (action == "history" && is.null(provider) && !is.null(offline))
    ) {
      stopifnot(identical(offline$identity, history_identity(record)))
      return(list(status = "saved", result = offline$result))
    }
    config <- connection()
    if (identical(config, FALSE)) {
      return(list(status = "unavailable"))
    }
    if (is.null(config)) {
      return(list(status = "offline"))
    }
    campaign <- config$campaign_id
    binding <- config$binding
    if (action != "history") {
      stopifnot(
        identical(previous$binding, binding),
        identical(key, previous$key)
      )
    }
    reading <- action %in% c("select-history", "download")
    if (reading) {
      item <- previous$item
      if (action == "select-history") {
        i <- match(value, as.character(seq_along(previous$items)))
        stopifnot(!is.na(i))
        item <- previous$items[[i]]
      }
      request <- list(
        op = "read",
        campaign_id = campaign,
        receipt = item$receipt
      )
    } else {
      if (action == "more-history") {
        stopifnot(!is.null(previous$cursor))
      }
      request <- list(
        op = "list",
        campaign_id = campaign,
        cursor = previous$cursor
      )
    }
    response <- tryCatch(exchange(config, request), error = function(e) NULL)
    if (is.null(response) || identical(response[["error"]], "unavailable")) {
      return(list(status = "unavailable"))
    }
    if (reading) {
      result <- history_result(response, item$receipt)
      decision <- result$original$decision
      stopifnot(
        identical(decision$choice, item$choice),
        identical(decision$reason, item$reason)
      )
      scope <- decision$scope
      successor <- history_key(scope, scope$decision_revision + 1L)
      has_successor <- !is.null(retained$pins[[successor]])
      return(list(
        status = "live",
        has_successor = has_successor,
        can_record = !has_successor &&
          identical(config$history[["allow_record"]], TRUE) &&
          identical(result$status, "verified"),
        result = result,
        item = item,
        binding = binding,
        key = as.character(retained$generation)
      ))
    }
    page <- history_index(response, campaign, retained$pins, previous)
    retained$pins <- page$pins
    c(
      page$state,
      list(binding = binding, key = as.character(retained$generation))
    )
  }
  load <- function(...) {
    state(tryCatch(fetch(...), error = function(e) list(status = "mismatch")))
  }
  download <- function() {
    previous <- state()
    shiny::req(identical(previous$status, "live"))
    load("download", key = previous$key)
    shiny::req(identical(state()$result, previous$result))
    state()$result
  }
  recording <- history_recording(state, connection, exchange, retained, load)
  list(
    state = state,
    load = load,
    clear = clear,
    download = download,
    recording = recording
  )
}
