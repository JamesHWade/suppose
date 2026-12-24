# Files from the sandbox that chat offers for the record. Suppose reads and
# checks a file (R/console-file.R) and stages a copy of its text, so nothing
# that code does to the file later matters. The person reviews the copy in the
# drawer (R/artifact-app.R), and only the person can add it. A table of
# measurements goes to the form that imports tables, where its columns are
# mapped (R/measurement-import-app.R).

# Files that can wait at once. Each one is saved with the conversation.
artifact_waiting_limit <- 5L

# Each file has a draft of its own, and offering a file again replaces it.
artifact_form <- function(path) {
  id <- digest::digest(path, algo = "sha256", serialize = FALSE)
  paste0("artifact-", substr(id, 1, 16))
}

is_artifact_form <- function(form) startsWith(form, "artifact-")

artifact_drafts <- function(forms) {
  forms[is_artifact_form(names(forms) %||% character())]
}

# What is known about each waiting file without its content.
artifact_waiting <- function(drafts) {
  lapply(unname(artifact_drafts(drafts)), function(d) {
    c(list(form = d$form), d$values[c("path", "kind", "title", "content_id")])
  })
}

artifact_title <- function(kind, content) {
  switch(
    kind,
    model_world = content$title,
    projection = projection_title(content),
    observations = content$data$source,
    predictors = paste(names(content$units), collapse = ", ")
  )
}

# Why the record cannot take this content as it is now, or NULL.
artifact_obstacle <- function(x, kind, content) {
  held <- function(name) vapply(x[[name]], `[[`, character(1), "id")
  # Predictors are sealed with the time, so the same table gets a new identifier.
  again <- kind == "predictors" &&
    any(vapply(
      x$predictors,
      function(p) {
        identical(p$evidence_id, content$evidence_id) &&
          isTRUE(all.equal(p$rows, content$rows))
      },
      logical(1)
    ))
  if (again || content$id %in% held(artifact_collections[[kind]])) {
    return(paste0(
      "The record already holds this ",
      tolower(artifact_kinds[[kind]]$label),
      "."
    ))
  }
  if (
    kind == "projection" &&
      !content$reference$model_id %in% held("model_worlds")
  ) {
    return(paste0(
      "The record does not hold the model that this comparison is about. Its snapshot, \"",
      content$reference$title,
      "\", has to come first."
    ))
  }
  NULL
}

# What `table` can say about each kind of table.
artifact_table_fields <- function(kind) {
  switch(
    kind,
    observations = names(measurement_mapping_types()),
    predictors = c("measurements_id", "predictor_units", "source"),
    character()
  )
}

# What a file becomes in the record. Only a table of predictors needs the
# record and what is said about it.
artifact_content <- function(kind, text, x, table, author) {
  if (kind != "predictors") {
    return(parse_artifact(text, kind))
  }
  data <- measurement_table(text)
  fields <- setdiff(names(data), "observation_id")
  data[fields] <- lapply(fields, function(name) table_numbers(data, name))
  if (length(table$predictor_units) != length(fields)) {
    abort_suppose(
      "Give one unit for each predictor, in the order of the columns: {.val {fields}}.",
      "units"
    )
  }
  regression_predictors(
    x,
    table$measurements_id,
    data,
    stats::setNames(as.character(table$predictor_units), fields),
    table$source,
    author
  )
}

stage_artifact <- function(
  state,
  workspace,
  path,
  kind,
  source_quote,
  reason,
  table = NULL
) {
  check_quote(source_quote, state$messages)
  check_text(reason, "reason")
  if (is.null(workspace)) {
    abort_suppose(
      "Turn on the sandboxed Console under Tools to offer a file from it.",
      "console"
    )
  }
  if (!rlang::is_string(kind) || !kind %in% names(artifact_kinds)) {
    abort_suppose(
      "{.arg artifact_kind} must be one of {.val {names(artifact_kinds)}}.",
      "artifact_format"
    )
  }
  table <- Filter(Negate(is.null), as.list(table))
  allowed <- artifact_table_fields(kind)
  if (!all(names(table) %in% allowed)) {
    abort_suppose(
      if (length(allowed)) {
        "For {.val {kind}}, {.arg table} can hold only {.field {allowed}}."
      } else {
        "Leave out {.arg table} for {.val {kind}}."
      },
      "artifact_format"
    )
  }
  if (workspace$is_running()) {
    abort_suppose(
      "Code is still running, and it could change the file. Wait for its result first.",
      "busy"
    )
  }
  # Other files in the working folder may not come from this conversation.
  parts <- check_artifact_path(path, kind)
  folder <- strsplit(workspace$folder, "/", fixed = TRUE)[[1]]
  if (!identical(utils::head(parts, length(folder)), folder)) {
    abort_suppose(
      "Offer a file from this conversation's own folder, {.file {workspace$folder}}.",
      "artifact_path"
    )
  }
  file <- read_artifact_file(path, workspace$working_dir, kind)
  origin <- c(
    list(kind = kind),
    file[c("path", "bytes", "sha256")],
    workspace$running_at(file$changed_at)
  )
  if (kind == "observations") {
    return(stage_measurement_file(
      state,
      origin,
      file$text,
      table,
      source_quote,
      reason
    ))
  }
  if (kind == "predictors" && is.null(table$measurements_id)) {
    ids <- vapply(state$request$base$observations, `[[`, character(1), "id")
    if (!length(ids)) {
      abort_suppose(
        "The record holds no measurements that these predictors could describe.",
        "reference"
      )
    }
    if (length(ids) > 1L) {
      abort_suppose(
        "Say which measurements these predictors describe, with {.field measurements_id}: {.or {.val {ids}}}.",
        "reference"
      )
    }
    table$measurements_id <- ids
  }
  content <- artifact_content(
    kind,
    file$text,
    state$request$base,
    table,
    author = "You"
  )

  form <- artifact_form(file$path)
  waiting <- Filter(
    function(w) w$form != form,
    c(
      state$request$form_state$artifacts$values$waiting,
      artifact_waiting(state$request$form_drafts)
    )
  )
  if (
    length(unique(vapply(waiting, `[[`, "", "form"))) >= artifact_waiting_limit
  ) {
    abort_suppose(
      "{artifact_waiting_limit} files already wait for the person. Ask them to review those first.",
      "busy"
    )
  }
  # A comparison may come with its model: the person adds one after the other.
  first <- Find(
    function(w) {
      kind == "projection" &&
        identical(w$content_id, content$reference$model_id)
    },
    waiting
  )
  obstacle <- artifact_obstacle(state$request$base, kind, content)
  if (!is.null(obstacle) && is.null(first)) {
    abort_suppose("{obstacle}", "artifact")
  }

  values <- c(
    origin,
    list(
      title = artifact_title(kind, content),
      content_id = content$id,
      text = file$text
    ),
    if (length(table)) list(table = table)
  )
  state$request$form_drafts[[form]] <- seal(
    list(
      form = form,
      base_id = proposal_basis_id(state$request$base),
      values = values,
      source_quote = source_quote,
      reason = reason,
      status = "suggested; not adopted",
      context = NULL
    ),
    "suppose_form_draft"
  )
  list(
    file = values[setdiff(names(values), "text")],
    limitations = content$limitations,
    adds_after = first$title,
    status = "Suppose checked this file and will show it in the Record panel when this response ends. It is not in the record. Only the person can add it."
  )
}

# A form in the browser keeps one kind of line end, so the text gets that one
# first: what the person attaches can then be compared with it.
stage_measurement_file <- function(
  state,
  origin,
  text,
  table,
  source_quote,
  reason
) {
  result <- stage_workbench_form(
    state,
    "import",
    c(list(csv_text = gsub("\r\n?", "\n", text)), table),
    source_quote,
    reason
  )
  draft <- state$request$form_drafts$import
  draft$id <- NULL
  draft$artifact <- origin
  state$request$form_drafts$import <- seal(draft, "suppose_form_draft")
  c(list(file = origin), result)
}

artifact_form_tools <- function(id, guard, state, receipt, get_workspace) {
  workspace <- get_workspace()
  if (is.null(workspace)) {
    return(list())
  }
  list(ellmer::tool(
    function(path, artifact_kind, source_quote, reason, table = NULL) {
      guard(id)
      result <- stage_artifact(
        state,
        get_workspace(),
        path,
        artifact_kind,
        source_quote,
        reason,
        table
      )
      receipt(
        "stage_console_artifact",
        list(
          path = path,
          artifact_kind = artifact_kind,
          source_quote = source_quote,
          reason = reason,
          table = table
        ),
        result
      )
    },
    paste(
      "Offer the person one file that code in the sandbox wrote, for their record.",
      "Use it when they want to keep a model, a comparison or a table made there, not for scratch output.",
      paste0(
        "The file must be in `",
        workspace$folder,
        "`, hold data only, and be written by code that has finished."
      ),
      "Write a model or comparison unchanged with",
      paste0("`", artifact_write_code, "`,"),
      "and a table with `utils::write.csv(x, path, row.names = FALSE)`.",
      "Suppose never opens .rds files.",
      "Tables are for real measurements: never offer simulated or filled-in numbers, and do not call outcomes unseen once code or you have looked at them.",
      "To offer a comparison, first offer the snapshot of its reference model, unless the record holds it.",
      "Offering the same path again replaces the earlier offer.",
      "The person sees the file in the Record panel after this response, and adds or declines it there. Do not say that it was added."
    ),
    arguments = list(
      path = ellmer::type_string(
        "The file, relative to the working folder."
      ),
      artifact_kind = ellmer::type_enum(
        names(artifact_kinds),
        paste(
          "model_world: JSON, a snapshot made by suppose::inspect_model() or suppose::project_submodel().",
          "projection: JSON, a comparison made by suppose::compare_submodels().",
          "observations: CSV, one row for each measurement, with an ID, an outcome and up to five numeric predictors.",
          "predictors: CSV, observation_id and one to five numeric columns for every row of measurements that the record already holds."
        )
      ),
      source_quote = ellmer::type_string(
        "Exact words of the person that ask for this."
      ),
      reason = ellmer::type_string("Why this belongs in their record."),
      table = do.call(
        ellmer::type_object,
        c(
          list(
            "Only for a table: what its columns mean and where the numbers come from, as the person stated it. For predictors, give only measurements_id, predictor_units and source."
          ),
          measurement_mapping_types(),
          list(
            measurements_id = ellmer::type_string(
              "Which measurements in the record the predictors describe.",
              required = FALSE
            ),
            .required = FALSE
          )
        )
      )
    ),
    name = "stage_console_artifact",
    annotations = inquiry_draft_annotations()
  ))
}
