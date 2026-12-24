# Console code reads the data attached to a record from copies in the working
# folder. The copies go one way: nothing reads them back, so a changed copy
# cannot change the record. Beside them is one folder where code can write.

# The part of a record that is copied. Earlier analyses hold plots, are long,
# and change with every cell.
console_copied <- function(x) {
  x$analyses <- NULL
  x
}

# Every file to write, by name: one table for each attachment, and a summary
# that says what each table is.
console_record_files <- function(x) {
  tables <- c(
    console_tables(x$observations, "observations", function(a) {
      list(
        rows = rows_table(a$data$rows),
        about = a$data[c(
          "source",
          "protocol",
          "units",
          "target_units",
          "role",
          "exposure"
        )]
      )
    }),
    console_tables(x$predictors, "predictors", function(d) {
      list(
        rows = rows_table(d$rows),
        about = d[c("evidence_id", "source", "units")]
      )
    }),
    console_tables(x$cohorts, "cohorts", function(a) {
      list(
        rows = as.data.frame(a$data$rows),
        about = a$data[c(
          "source",
          "protocol",
          "evidence_kind",
          "layout",
          "role",
          "exposure"
        )]
      )
    })
  )
  summary <- record_summary(console_copied(x))
  # Their rows are in the tables, and analyses are not copied.
  summary[c("observations", "predictor_datasets", "cohorts", "analyses")] <-
    NULL
  summary <- c(list(tables = unname(lapply(tables, `[[`, "about"))), summary)
  c(
    lapply(tables, `[[`, "rows"),
    list(
      "record-summary.json" = as.character(jsonlite::toJSON(
        plain(summary),
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        digits = NA,
        pretty = TRUE
      ))
    )
  )
}

console_tables <- function(attachments, name, describe) {
  tables <- lapply(seq_along(attachments), function(i) {
    attachment <- attachments[[i]]
    table <- describe(attachment)
    table$about <- c(
      list(
        file = sprintf("%s-%d.csv", name, i),
        contains = name,
        id = attachment$id,
        rows = nrow(table$rows)
      ),
      table$about
    )
    table
  })
  names(tables) <- vapply(tables, function(t) t$about$file, character(1))
  tables
}

# Rows kept as lists, where a missing value is NULL.
rows_table <- function(rows) {
  fields <- unique(unlist(lapply(rows, names)))
  columns <- lapply(stats::setNames(fields, fields), function(field) {
    unlist(lapply(rows, function(row) row[[field]] %||% NA))
  })
  as.data.frame(columns, check.names = FALSE)
}

console_ignore <- c(
  "# Suppose wrote this file, and removes it with the last copy of your data.",
  "*"
)

# Folders that this R session made for a working folder. The first conversation
# makes them and the last one to close removes them, which can be another.
console_made <- new.env(parent = emptyenv())

# The folder that holds them all, in the working folder. Conversations can share
# a working folder, so each has folders of its own inside this one.
console_parent <- function(working_dir) {
  folder <- file.path(".suppose", "console")
  root <- file.path(working_dir, folder)
  ignore <- file.path(root, ".gitignore")
  opened <- FALSE
  list(
    folder = folder,
    open = function() {
      opened <<- TRUE
      if (!dir.exists(root)) {
        folders <- file.path(working_dir, c(".suppose", folder))
        console_made[[root]] <- union(
          console_made[[root]],
          folders[!file.exists(folders)]
        )
        dir.create(root, recursive = TRUE, mode = "0700")
      }
      # A project under version control should not pick up copies of its data.
      if (!file.exists(ignore)) {
        writeLines(console_ignore, ignore)
      }
    },
    # Whoever closes last tidies up. Someone else's rules stay, even when
    # nothing else does, and so does everything that was here before.
    close = function() {
      if (!opened) {
        return(invisible(NULL))
      }
      left <- list.files(root, all.files = TRUE, no.. = TRUE)
      if (
        identical(left, ".gitignore") &&
          identical(readLines(ignore, warn = FALSE), console_ignore)
      ) {
        unlink(ignore, expand = FALSE)
      }
      made <- as.character(rev(console_made[[root]]))
      suppressWarnings(file.remove(made[dir.exists(made)]))
      # What comes to stand there later is someone else's.
      console_made[[root]] <- rev(made[dir.exists(made)])
      invisible(NULL)
    }
  )
}

# The one folder where sandboxed code can write files for the person. It is made
# before Console starts, because its sandbox cannot allow a missing folder on
# every system. Without it, such as in a working folder that nobody can write
# to, Console runs as before and `path` is NULL.
console_results <- function(
  working_dir,
  parent = console_parent(working_dir)
) {
  folder <- file.path(parent$folder, basename(tempfile("results-")))
  root <- file.path(working_dir, folder)
  state <- new.env(parent = emptyenv())
  state$made <- tryCatch(
    {
      parent$open()
      dir.create(root, mode = "0700")
    },
    warning = function(w) FALSE,
    error = function(e) FALSE
  )
  remove <- function() {
    if (state$made) {
      # Code made these files, so nothing here may follow a link out of the
      # folder. unlink() removes a link and leaves what it points to, but with
      # `force` it would first change the permissions there.
      unlink(root, recursive = TRUE, expand = FALSE)
      if (dir.exists(root)) {
        unlock_folders(root)
        unlink(root, recursive = TRUE, expand = FALSE)
      }
      state$made <- dir.exists(root)
    }
    parent$close()
  }
  if (!state$made) {
    remove()
  }
  reg.finalizer(state, function(e) remove(), onexit = TRUE)
  list(
    folder = if (state$made) folder,
    path = if (state$made) root,
    remove = remove
  )
}

# Code can also leave a folder that nobody may change. Only real folders get
# their permissions back, never what a link points to.
unlock_folders <- function(path) {
  Sys.chmod(path, "0700")
  entries <- fs::dir_info(path, all = TRUE, fail = FALSE)
  for (folder in entries$path[entries$type == "directory"]) {
    unlock_folders(folder)
  }
}

# One conversation's copies, in a folder of their own. `update()` runs before
# each cell, so a cell sees the record as it is, and no file changes while a cell
# runs.
console_record_copy <- function(
  working_dir,
  parent = console_parent(working_dir)
) {
  folder <- file.path(parent$folder, basename(tempfile("inquiry-")))
  root <- file.path(working_dir, folder)
  state <- new.env(parent = emptyenv())
  state$record <- NULL
  state$files <- NULL
  state$started <- FALSE

  stamp <- function(paths) unname(as.list(file.info(paths)[c("size", "mtime")]))
  write_files <- function(files) {
    if (!dir.exists(root)) {
      # Set first, so that closing also removes what a failed write leaves.
      state$started <- TRUE
      parent$open()
      dir.create(root, mode = "0700")
    }
    paths <- file.path(root, names(files))
    unlink(setdiff(
      list.files(root, full.names = TRUE, all.files = TRUE, no.. = TRUE),
      paths
    ))
    for (i in seq_along(files)) {
      write_read_only(files[[i]], paths[[i]])
    }
    state$files <- list(paths = paths, stamp = stamp(paths))
  }
  remove <- function() {
    if (state$started) {
      state$started <- FALSE
      copies <- list.files(
        root,
        full.names = TRUE,
        all.files = TRUE,
        no.. = TRUE
      )
      Sys.chmod(copies, "0600")
      unlink(root, recursive = TRUE)
      state$files <- state$record <- NULL
      parent$close()
    }
    invisible(NULL)
  }
  # Copies of data should not outlive R when it quits with a conversation open.
  reg.finalizer(state, function(e) remove(), onexit = TRUE)

  list(
    folder = folder,
    update = function(record) {
      current <- !is.null(state$files) &&
        identical(console_copied(record), state$record) &&
        identical(stamp(state$files$paths), state$files$stamp)
      if (!is.null(record) && !current) {
        files <- console_record_files(record)
        tryCatch(
          withCallingHandlers(
            write_files(files),
            warning = function(w) stop(conditionMessage(w), call. = FALSE)
          ),
          error = function(e) {
            reason <- cli::ansi_strip(conditionMessage(e))
            abort_suppose(
              c(
                "Console code reads copies of the record's data, and they could not be written to {.path {root}}.",
                x = "{reason}",
                i = "Choose a working folder that you can write to."
              ),
              "console"
            )
          }
        )
        state$record <- console_copied(record)
      }
      invisible(NULL)
    },
    remove = remove
  )
}

# A table or text, replaced whole so a reader sees the old file or the new one.
write_read_only <- function(content, path) {
  temporary <- tempfile(".suppose-", tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  if (is.data.frame(content)) {
    utils::write.csv(
      content,
      temporary,
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  } else {
    writeLines(enc2utf8(content), temporary, useBytes = TRUE)
  }
  Sys.chmod(temporary, "0400")
  if (file.exists(path)) {
    Sys.chmod(path, "0600")
  }
  file.rename(temporary, path)
}

console_record_text <- function(folder) {
  paste0(
    "\n\nThe data attached to this inquiry's record is in the folder `",
    folder,
    "`, under the working directory. `record-summary.json` lists the tables, ",
    "with their units and sources, and describes the rest of the record. The ",
    "files are read-only copies, brought up to date before each cell. Results ",
    "enter the record only when the person reviews them."
  )
}

console_results_text <- function(folder) {
  paste0(
    "\n\nCode can write files only in the folder `",
    folder,
    "`, under the working directory, and in the temporary folder. The person ",
    "can open files there until this conversation closes, which removes them. ",
    "To offer one for their record, use stage_console_artifact."
  )
}
