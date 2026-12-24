# Files that code wrote and a person accepted into the record. What a file held
# is kept with the record's other snapshots, comparisons and data. An entry here
# says which file it was, which code wrote it, and who accepted it.

# Where the record keeps what each kind of file held.
artifact_collections <- c(
  model_world = "model_worlds",
  projection = "projections",
  observations = "observations",
  predictors = "predictors"
)

# `artifact` is what was staged: its kind, the file's path, size and hash, and
# the execution that wrote it, if Suppose saw that. `attached_id` is the entry
# that the file became. `edited` says that the person changed the content, or what
# was said about it, first.
record_artifact <- function(
  x,
  artifact,
  attached_id,
  source_quote,
  reason,
  author,
  edited = FALSE
) {
  analysis <- artifact_analysis(x, artifact)
  entry <- seal(
    list(
      kind = artifact$kind,
      attached_id = attached_id,
      file = artifact[c("path", "bytes", "sha256")],
      session_id = artifact$session_id,
      execution_id = artifact$execution_id,
      analysis_id = analysis$id,
      edited = edited,
      source_quote = source_quote,
      reason = reason,
      author = author,
      created_at = now_utc()
    ),
    "suppose_artifact"
  )
  x$artifacts <- c(x$artifacts, list(entry))
  x$schema_version <- max(x$schema_version, 19L)
  validate_record(x)
  x
}

# The saved analysis of the code that wrote a file. One that is still running
# gets another identifier when it ends.
artifact_analysis <- function(x, artifact) {
  if (is.null(artifact$execution_id)) {
    return(NULL)
  }
  Find(
    function(a) {
      identical(a$execution$session_id, artifact$session_id) &&
        identical(a$execution$execution_id, artifact$execution_id) &&
        !identical(a$execution$outcome, "running")
    },
    x$analyses
  )
}

validate_artifacts <- function(x) {
  if (is.null(x$artifacts)) {
    return(invisible(x))
  }
  bad <- function(what) {
    abort_suppose("Invalid accepted file: {what}.", "record")
  }
  if (x$schema_version < 19L || !is.list(x$artifacts)) {
    bad("the collection")
  }
  for (a in x$artifacts) {
    check_seal(a, "suppose_artifact")
    for (name in c(
      "kind",
      "attached_id",
      "source_quote",
      "reason",
      "author",
      "created_at"
    )) {
      check_text(a[[name]], name)
    }
    if (!a$kind %in% names(artifact_collections)) {
      bad("its kind")
    }
    held <- x[[artifact_collections[[a$kind]]]]
    if (!a$attached_id %in% vapply(held, `[[`, character(1), "id")) {
      bad("the record does not hold what it became")
    }
    check_text(a$file$path, "path")
    check_count(a$file$bytes, "bytes", upper = max(artifact_max_bytes))
    if (
      !rlang::is_string(a$file$sha256) ||
        !grepl("^[0-9a-f]{64}$", a$file$sha256)
    ) {
      bad("its hash")
    }
    if (!rlang::is_bool(a$edited)) {
      bad("whether it was edited")
    }
    check_text(a$session_id, "session_id", optional = TRUE)
    check_text(a$execution_id, "execution_id", optional = TRUE)
    # It can be missing: not every execution is saved.
    if (
      !is.null(a$analysis_id) &&
        !identical(artifact_analysis(x, a)$id, a$analysis_id)
    ) {
      bad("the analysis that wrote it")
    }
  }
  if (anyDuplicated(vapply(x$artifacts, `[[`, character(1), "id"))) {
    bad("two entries are the same")
  }
  invisible(x)
}

# What chat and hosts read.
artifact_inventory <- function(x) {
  lapply(x$artifacts, function(a) {
    a <- plain(a)
    a$type <- NULL
    a
  })
}
