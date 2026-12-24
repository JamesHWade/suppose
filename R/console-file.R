# Files that sandboxed code wrote, read by Suppose itself, which runs outside
# the sandbox. Code can put a link in its folder that leads to a file it may not
# read, or a named pipe that never answers, and the assistant chooses the path.
# So the path has to stay in the working folder, every step of it has to be a
# real folder and the end a plain file, and no message repeats what a file says.
# Code that still runs could swap any of them between the look and the opening.
# So opening never waits, and every step has to be the same afterwards: moving
# a file or folder away and back changes the time that the system keeps for it.

# What a person can review, and the files that hold it.
artifact_kinds <- list(
  model_world = list(
    label = "Model snapshot",
    extension = "json",
    type = "suppose_model_world",
    made_by = "inspect_model() or project_submodel()"
  ),
  projection = list(
    label = "Comparison of submodels",
    extension = "json",
    type = "suppose_projection",
    made_by = "compare_submodels()"
  ),
  observations = list(label = "Table of measurements", extension = "csv"),
  predictors = list(label = "Table of predictors", extension = "csv")
)

# Shiny also accepts at most 5 MB when a person reopens a record.
artifact_max_bytes <- c(json = 5e6, csv = 5e5)

# The one way of writing a snapshot that keeps every digit and empty value, so
# that its content still matches its identifier.
artifact_write_code <-
  "jsonlite::write_json(x, path, digits = NA, null = \"null\", na = \"null\")"

# Formats that can hold objects or run code when they are opened (ADR-0001).
artifact_object_formats <- c(
  "rds",
  "rdata",
  "rda",
  "rdb",
  "rdx",
  "qs",
  "qs2",
  "pkl",
  "pickle",
  "joblib"
)

check_artifact_path <- function(path, kind, call = rlang::caller_env()) {
  check_text(path, "path")
  parts <- strsplit(path, "[/\\\\]+")[[1]]
  if (
    grepl("^([/\\\\~]|[A-Za-z]:)", path) ||
      grepl("[[:cntrl:]]", path) ||
      ".." %in% parts
  ) {
    abort_suppose(
      "Give a path inside the working folder, without {.val ..} or a leading {.val /}.",
      "artifact_path",
      call = call
    )
  }
  parts <- parts[!parts %in% c("", ".")]
  format <- tolower(tools::file_ext(utils::tail(parts, 1)))
  if (format %in% artifact_object_formats) {
    abort_suppose(
      c(
        "Suppose does not open saved R or Python objects, because opening one can run code.",
        i = "Write a model snapshot or a comparison as JSON, and a table as CSV."
      ),
      "artifact_format",
      call = call
    )
  }
  expected <- artifact_kinds[[kind]]$extension
  if (!length(parts) || !identical(format, expected)) {
    abort_suppose(
      "A file for {.val {kind}} must end in {.val .{expected}}.",
      "artifact_format",
      call = call
    )
  }
  parts
}

# What a path is, without following a link.
artifact_file_info <- function(path) {
  info <- fs::file_info(path, follow = FALSE)
  info[c("type", "size", "device_id", "inode", "hard_links", "change_time")]
}

# The file's text with its size and hash, and when it last changed.
read_artifact_file <- function(
  path,
  working_dir,
  kind,
  call = rlang::caller_env()
) {
  parts <- check_artifact_path(path, kind, call = call)
  relative <- paste(parts, collapse = "/")
  # The file, and each folder on the way to it.
  steps <- file.path(
    working_dir,
    vapply(
      seq_along(parts),
      function(i) paste(parts[seq_len(i)], collapse = "/"),
      character(1)
    )
  )
  found <- list()
  for (i in seq_along(steps)) {
    info <- artifact_file_info(steps[[i]])
    if (is.na(info$type)) {
      abort_suppose(
        "There is no file {.file {relative}} in the working folder.",
        "artifact_path",
        call = call
      )
    }
    wanted <- if (i < length(steps)) "directory" else "file"
    # A second name for a file can also stand for one that code may not read.
    if (
      info$type != wanted || (wanted == "file" && isTRUE(info$hard_links > 1))
    ) {
      abort_suppose(
        "{.file {relative}} is a link or not an ordinary file. Write a new file in place of it.",
        "artifact_path",
        call = call
      )
    }
    found[[i]] <- info
  }
  limit <- artifact_max_bytes[[artifact_kinds[[kind]]$extension]]
  size <- as.numeric(info$size)
  if (size == 0 || size > limit) {
    abort_suppose(
      "{.file {relative}} has {format_count(size)} bytes. Suppose reads files of up to {format_count(limit)} bytes that are not empty.",
      "artifact_format",
      call = call
    )
  }
  bytes <- read_bytes(steps[[length(steps)]], size + 1)
  if (
    length(bytes) != size ||
      !identical(lapply(steps, artifact_file_info), found)
  ) {
    abort_suppose(
      "{.file {relative}} changed while Suppose read it. Try again when no code is writing it.",
      "artifact_path",
      call = call
    )
  }
  text <- tryCatch(rawToChar(bytes), error = function(e) NA_character_)
  if (is.na(text) || !validUTF8(text)) {
    abort_suppose(
      "{.file {relative}} is not UTF-8 text.",
      "artifact_format",
      call = call
    )
  }
  Encoding(text) <- "UTF-8"
  list(
    path = relative,
    bytes = as.integer(size),
    sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE),
    changed_at = info$change_time,
    text = sub("^\ufeff", "", text)
  )
}

# As they are, even if the content looks like a compressed file. A connection
# for named pipes also opens ordinary files, and does not wait: file() would
# wait for ever if a pipe stood here now. Windows has no pipes in folders.
read_bytes <- function(path, n) {
  connection <- if (.Platform$OS.type == "windows") {
    file(path, "rb", raw = TRUE)
  } else {
    fifo(path, "rb", blocking = FALSE)
  }
  on.exit(close(connection))
  readBin(connection, "raw", n)
}

# A snapshot or comparison that passes the same checks as one in a record.
parse_artifact <- function(text, kind, call = rlang::caller_env()) {
  about <- artifact_kinds[[kind]]
  # The parser's own message would quote the file.
  x <- tryCatch(
    jsonlite::parse_json(
      text,
      simplifyVector = TRUE,
      simplifyDataFrame = FALSE,
      simplifyMatrix = FALSE
    ),
    error = function(e) {
      abort_suppose(
        "This file is not valid JSON.",
        "artifact_format",
        call = call
      )
    }
  )
  if (!is.list(x) || !identical(x[["type"]], about$type)) {
    abort_suppose(
      c(
        "This file does not hold a {tolower(about$label)}.",
        i = "Make one with {about$made_by}, and write it with {.code {artifact_write_code}}."
      ),
      "artifact_format",
      call = call
    )
  }
  tryCatch(
    switch(
      kind,
      model_world = validate_model_world(x),
      projection = validate_projection(x)
    ),
    # One handler: a second would also catch what the first one signals.
    error = function(e) {
      if (inherits(e, "suppose_integrity")) {
        abort_suppose(
          c(
            "This {tolower(about$label)} changed after it was made, so Suppose cannot use it.",
            i = "Write it unchanged with {.code {artifact_write_code}}, which keeps every digit."
          ),
          "integrity",
          call = call
        )
      }
      if (inherits(e, "suppose_error")) {
        stop(e)
      }
      abort_suppose(
        "This {tolower(about$label)} is incomplete or damaged.",
        "record",
        call = call
      )
    }
  )
  restore_record_types(x)
}
