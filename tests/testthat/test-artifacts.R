# A record that holds one of each, and the identifiers of what files became.
artifact_record <- function() {
  x <- regression_fixture()$record
  example <- suppose_projection_example()
  x <- record_model_world(x, example$world)
  x <- record_projection(x, example$projection)
  list(
    record = x,
    ids = c(
      observations = x$observations[[1]]$id,
      predictors = x$predictors[[1]]$id,
      model_world = example$world$id,
      projection = example$projection$id
    )
  )
}
accept <- function(x, artifact, id, ...) {
  record_artifact(
    x,
    artifact,
    id,
    source_quote = "Use the file.",
    reason = "The person asked for it",
    author = "Ada",
    ...
  )
}

test_that("an accepted file keeps its hash, its code and who accepted it", {
  f <- artifact_record()
  x <- keep_analysis(f$record, fixture_execution())
  analysis <- x$analyses[[1]]
  for (kind in names(f$ids)) {
    x <- accept(
      x,
      fixture_artifact(
        kind,
        session_id = analysis$execution$session_id,
        execution_id = analysis$execution$execution_id
      ),
      f$ids[[kind]]
    )
  }
  expect_identical(x$schema_version, 19L)
  expect_length(x$artifacts, 4)
  first <- x$artifacts[[1]]
  expect_identical(first$analysis_id, analysis$id)
  expect_identical(first$author, "Ada")
  expect_false(first$edited)
  expect_identical(
    first$file,
    fixture_artifact("observations")[c("path", "bytes", "sha256")]
  )

  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  back <- read_record(path)
  expect_equal(back$artifacts, x$artifacts)
  expect_identical(plain(record_summary(back)$artifacts), artifact_inventory(x))
  output <- paste(
    cli::ansi_strip(capture.output(print(back), type = "message")),
    collapse = " "
  )
  expect_match(gsub("\\s+", " ", output), "Ada accepted .*model snapshot")
})

test_that("a file from code that Suppose did not see has no analysis", {
  f <- artifact_record()
  id <- f$ids[["observations"]]
  x <- accept(f$record, fixture_artifact("observations"), id, edited = TRUE)
  expect_null(x$artifacts[[1]]$analysis_id)
  expect_true(x$artifacts[[1]]$edited)
  # Code that is running gets another entry when it ends, so it has no link yet.
  running <- fixture_execution(outcome = "running")
  x <- keep_analysis(f$record, running)
  artifact <- fixture_artifact(
    "observations",
    session_id = running$session_id,
    execution_id = running$execution_id
  )
  x <- accept(x, artifact, id)
  expect_null(x$artifacts[[1]]$analysis_id)
  expect_identical(x$artifacts[[1]]$execution_id, running$execution_id)
  # When it ends, the record stays valid.
  x <- keep_analysis(x, fixture_execution())
  expect_no_error(validate_record(x))
})

test_that("a changed entry is refused", {
  f <- artifact_record()
  x <- keep_analysis(f$record, fixture_execution())
  execution <- x$analyses[[1]]$execution
  x <- accept(
    x,
    fixture_artifact(
      "model_world",
      session_id = execution$session_id,
      execution_id = execution$execution_id
    ),
    f$ids[["model_world"]]
  )
  changed <- function(...) {
    a <- unclass(x$artifacts[[1]])
    a$id <- a$type <- NULL
    x$artifacts[[1]] <- seal(
      utils::modifyList(a, list(...)),
      "suppose_artifact"
    )
    x
  }
  expect_no_error(validate_record(changed(reason = "Another reason")))
  earlier <- twice <- x
  earlier$schema_version <- 18L
  twice$artifacts <- rep(x$artifacts, 2)
  for (y in list(
    earlier,
    twice,
    changed(kind = "fit"),
    changed(kind = "projection"),
    changed(attached_id = "missing"),
    changed(author = ""),
    changed(edited = "no"),
    changed(analysis_id = "missing"),
    changed(execution_id = "another"),
    changed(file = list(sha256 = "short")),
    changed(file = list(bytes = 0)),
    changed(file = list(path = ""))
  )) {
    expect_error(validate_record(y), class = "suppose_error")
  }
  y <- x
  y$artifacts[[1]]$reason <- "Changed"
  expect_error(validate_record(y), class = "suppose_integrity")
})

test_that("chat and hosts can read which files were accepted", {
  f <- artifact_record()
  x <- accept(
    f$record,
    fixture_artifact("model_world"),
    f$ids[["model_world"]]
  )
  summary <- inquiry_context_summary(list(base = x))
  expect_identical(summary$retained_counts[["artifacts"]], 1L)
  decision <- host_last_decision(x, 1L)
  expect_identical(decision$what, "accepted a file from code")
  expect_identical(decision$by, "Ada")
  expect_true("artifacts" %in% host_read_sections)
})
