# Files from the sandbox that chat offers for the record. Suppose reads and
# checks a file (R/console-file.R) and stages a copy of its text, so nothing
# that code does to the file later matters. The person reviews the copy in the
# drawer (R/artifact-app.R), and only the person can add it.

# The kinds that the drawer can show.
artifact_reviews <- c("model_world", "projection")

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
    projection = projection_title(content)
  )
}

# Why the record cannot take this content as it is now, or NULL.
artifact_obstacle <- function(x, kind, content) {
  held <- function(name) vapply(x[[name]], `[[`, character(1), "id")
  if (content$id %in% held(artifact_collections[[kind]])) {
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

stage_artifact <- function(state, workspace, path, kind, source_quote, reason) {
  check_quote(source_quote, state$messages)
  check_text(reason, "reason")
  if (is.null(workspace)) {
    abort_suppose(
      "Turn on the sandboxed Console under Tools to offer a file from it.",
      "console"
    )
  }
  if (!rlang::is_string(kind) || !kind %in% artifact_reviews) {
    abort_suppose(
      "{.arg artifact_kind} must be one of {.val {artifact_reviews}}.",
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
  content <- parse_artifact(file$text, kind)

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
    list(kind = kind),
    file[c("path", "bytes", "sha256")],
    workspace$running_at(file$changed_at),
    list(
      title = artifact_title(kind, content),
      content_id = content$id,
      text = file$text
    )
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

artifact_form_tools <- function(id, guard, state, receipt, get_workspace) {
  workspace <- get_workspace()
  if (is.null(workspace)) {
    return(list())
  }
  list(ellmer::tool(
    function(path, artifact_kind, source_quote, reason) {
      guard(id)
      result <- stage_artifact(
        state,
        get_workspace(),
        path,
        artifact_kind,
        source_quote,
        reason
      )
      receipt(
        "stage_console_artifact",
        list(
          path = path,
          artifact_kind = artifact_kind,
          source_quote = source_quote,
          reason = reason
        ),
        result
      )
    },
    paste(
      "Offer the person one file that code in the sandbox wrote, for their record.",
      "Use it when they want to keep a model or a comparison made there, not for scratch output.",
      paste0(
        "The file must be in `",
        workspace$folder,
        "`, hold data only, and be written by code that has finished."
      ),
      "Write the object unchanged with",
      paste0("`", artifact_write_code, "`."),
      "Suppose never opens .rds files.",
      "To offer a comparison, first offer the snapshot of its reference model, unless the record holds it.",
      "Offering the same path again replaces the earlier offer.",
      "The person sees the file in the Record panel after this response, and adds or declines it there. Do not say that it was added."
    ),
    arguments = list(
      path = ellmer::type_string(
        "The file, relative to the working folder."
      ),
      artifact_kind = ellmer::type_enum(
        artifact_reviews,
        paste(
          "model_world: a snapshot made by suppose::inspect_model() or suppose::project_submodel().",
          "projection: a comparison made by suppose::compare_submodels()."
        )
      ),
      source_quote = ellmer::type_string(
        "Exact words of the person that ask for this."
      ),
      reason = ellmer::type_string("Why this belongs in their record.")
    ),
    name = "stage_console_artifact",
    annotations = inquiry_draft_annotations()
  ))
}
