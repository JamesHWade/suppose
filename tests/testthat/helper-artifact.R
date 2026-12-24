# A file in a working folder, written the way the assistant is told to.
artifact_file <- function(folder, x, path = "made.json") {
  target <- file.path(folder, path)
  if (is.character(x)) {
    writeLines(x, target)
  } else {
    jsonlite::write_json(x, target, digits = NA, null = "null", na = "null")
  }
  path
}

# What chat stages for a file, without going through chat.
fixture_artifact <- function(kind, ...) {
  utils::modifyList(
    list(
      kind = kind,
      path = ".suppose/console/results-1/made.json",
      bytes = 120L,
      sha256 = strrep("0f", 32),
      session_id = NULL,
      execution_id = NULL
    ),
    list(...)
  )
}

# A folder where code left files, as the agent describes it to chat.
fixture_workspace <- function(
  running = FALSE,
  running_at = function(time) NULL,
  env = parent.frame()
) {
  working_dir <- normalizePath(withr::local_tempdir(.local_envir = env))
  folder <- ".suppose/console/results-1"
  dir.create(file.path(working_dir, folder), recursive = TRUE)
  list(
    working_dir = working_dir,
    folder = folder,
    is_running = function() running,
    running_at = running_at
  )
}

# Writes `x` where code would, and returns its path in the working folder.
workspace_file <- function(workspace, x, name = "made.json") {
  artifact_file(file.path(workspace$working_dir, workspace$folder), x, name)
  file.path(workspace$folder, name)
}

# One response in which chat may offer files. `existing` is what waits already.
offer_session <- function(x, workspace, existing = NULL) {
  published <- new.env(parent = emptyenv())
  published$drafts <- list()
  session <- new_proposal_session(
    function() x,
    general = TRUE,
    get_form_state = function() list(artifacts = existing),
    publish_form = function(d) published$drafts[[d$form]] <- d,
    get_workspace = function() workspace
  )
  id <- session$begin("Keep the curved model.")
  tool <- artifact_tool(session, id)
  list(
    session = session,
    id = id,
    published = published,
    offer = function(
      path,
      kind = "model_world",
      quote = "Keep the curved model.",
      ...
    ) {
      jsonlite::fromJSON(tool(path, kind, quote, "It fits better", ...))
    }
  )
}

# What chat offers in one response, as the workbench keeps it. `offers` are paths,
# named by their kind.
offer_artifacts <- function(x, workspace, offers) {
  s <- offer_session(x, workspace)
  for (i in seq_along(offers)) {
    s$offer(offers[[i]], names(offers)[[i]])
  }
  s$session$finish(s$id, "Offered.")
  s$published$drafts
}

artifact_tool <- function(session, id) {
  Find(
    function(tool) tool@name == "stage_console_artifact",
    session$tools(id)
  )
}

# A table that code cleaned, with what the person said about it.
cleaned_table <- function(...) {
  utils::modifyList(
    list(
      id_column = "run",
      outcome_column = "life",
      predictor_columns = c("temp", "time"),
      predictor_units = c("degC", "minutes"),
      source = "Pilot of September",
      protocol = "Same coating protocol",
      units = "cycles",
      role = "update",
      exposure = "explored"
    ),
    list(...)
  )
}

cleaned_csv <- c(
  "run,temp,time,life",
  "R1,50,20,77",
  "R2,50,30,97",
  "R3,60,20,87",
  "R4,60,30,101",
  "R5,70,30,109",
  "R6,70,40,125"
)

# A record that already holds those outcomes.
measured_record <- function(
  x = elicitation_record(claim("Hotter drying may help", "Ada")),
  source = "Pilot of September"
) {
  v <- cleaned_table(
    csv_text = paste(cleaned_csv, collapse = "\n"),
    source = source
  )
  v$predictor_columns <- v$predictor_units <- character()
  measurement_form_preview(x, v)$record
}

question_record <- function() {
  elicitation_record(claim("Do we need every sensor?", author = "Ada"))
}
