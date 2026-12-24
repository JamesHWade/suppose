test_that("R, Python, SQL and Deputy executions share one shape and survive a file", {
  skip_if_not_installed("deputy")
  x <- before <- suppose_example()
  for (language in c("r", "python", "sql")) {
    x <- keep_analysis(x, fixture_execution(language))
  }
  x <- keep_analysis(x, fixture_deputy_execution())
  runs <- lapply(x$analyses, `[[`, "execution")
  expect_length(unique(lapply(runs, names)), 1)
  field <- function(name) vapply(runs, function(e) as.character(e[[name]]), "")
  expect_identical(field("runtime"), c(rep("mcp-console", 3), "deputy"))
  expect_identical(field("language"), c("r", "python", "sql", "r"))
  expect_identical(field("sandboxed"), c("TRUE", "TRUE", "TRUE", "FALSE"))
  expect_identical(runs[[4]]$generation, 2L)
  expect_identical(runs[[4]]$reset_reason, "worker stopped")

  # Exploring changes nothing that a person has reviewed.
  expect_identical(x$revisions, before$revisions)
  expect_identical(proposal_basis_id(x), proposal_basis_id(before))

  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  reopened <- read_record(path)
  expect_equal(plain(reopened), plain(x))
  expect_identical(proposal_basis_id(reopened), proposal_basis_id(before))
  expect_identical(
    lapply(record_summary(reopened)$analyses, function(a) a$execution$code),
    lapply(runs, `[[`, "code")
  )
})

test_that("an analysis saved by an earlier version still opens", {
  x <- suppose_example()
  entry <- x$revisions[[length(x$revisions)]]
  execution <- fixture_deputy_execution()
  execution$segments <- list(
    list(type = "text", text = "\033[31mred\033[39m"),
    list(type = "plot", media_type = "image/png", data = "iVBORw0KGgo=")
  )
  old <- seal(
    list(
      revision = length(x$revisions),
      claim_id = entry$claim$id,
      prior_id = entry$candidate$id,
      observation_ids = character(),
      runtime_version = "0.0.0.9002",
      source_prompt = "Please check",
      model = "fixture",
      request_id = "request1",
      execution = execution,
      created_at = "2026-01-01T12:00:00Z"
    ),
    "suppose_analysis"
  )
  x$analyses <- list(old)
  x$schema_version <- max(x$schema_version, 6L)
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  reopened <- read_record(path)
  # The saved entry keeps its seal. Readers see it in the current form.
  expect_identical(reopened$analyses[[1]]$id, old$id)
  expect_identical(reopened$analyses[[1]]$execution$schema_version, 1L)
  shown <- record_summary(reopened)$analyses[[1]]
  expect_identical(shown$execution$runtime, "deputy")
  expect_identical(shown$execution$runtime_version, "0.0.0.9002")
  expect_false(shown$execution$sandboxed)
  page <- as.character(analysis_inventory_ui(reopened)[[1]])
  expect_match(page, "No sandbox", fixed = TRUE)
  expect_no_match(page, "\033|\\[31m")
  # A new one goes beside it.
  both <- keep_analysis(reopened, fixture_execution())
  expect_length(both$analyses, 2)
  expect_identical(both$analyses[[1]]$id, old$id)
})

test_that("an execution is stored once, and finishes the entry it began", {
  x <- keep_analysis(suppose_example(), fixture_execution())
  again <- fixture_execution(segments = list())
  expect_identical(keep_analysis(x, again), x)

  part <- fixture_execution(
    "python",
    outcome = "running",
    segments = list(list(type = "output", text = "1\n"))
  )
  x <- keep_analysis(x, part, "first")
  started <- x$analyses[[2]]
  whole <- fixture_execution(
    "python",
    segments = list(list(type = "output", text = "1\n2\n"))
  )
  expect_error(
    keep_analysis(x, modifyList(whole, list(code = "other"))),
    class = "suppose_analysis"
  )
  x <- keep_analysis(x, whole, "second")
  expect_length(x$analyses, 2)
  ended <- x$analyses[[2]]
  expect_identical(ended$execution$outcome, "finished")
  expect_identical(ended$execution$segments[[1]]$text, "1\n2\n")
  # The rest is as it was when the code was sent.
  same <- setdiff(names(started), c("execution", "id"))
  expect_identical(unclass(ended)[same], unclass(started)[same])
  expect_identical(keep_analysis(x, part), x)
})

test_that("an analysis names the data that code could read", {
  x <- keep_analysis(regression_fixture()$record, fixture_execution())
  a <- x$analyses[[1]]
  expect_identical(a$observation_ids, x$observations[[1]]$data$id)
  expect_identical(a$predictor_ids, x$predictors[[1]]$id)
  expect_null(a$cohort_ids)
  expect_match(
    as.character(analysis_inventory_ui(x)[[1]]),
    a$predictor_ids,
    fixed = TRUE
  )
  cohorts <- suppose_worked_example("migration")
  cohorts <- keep_analysis(cohorts, fixture_execution())
  expect_identical(
    cohorts$analyses[[1]]$cohort_ids,
    vapply(cohorts$cohorts, function(d) d$data$id, "")
  )
  forge <- unclass(a)
  forge$id <- forge$type <- NULL
  forge$predictor_ids <- "elsewhere"
  x$analyses <- list(seal(forge, "suppose_analysis"))
  expect_error(validate_record(x), class = "suppose_record")
})

test_that("a changed or malformed execution is refused when a record is read", {
  x <- keep_analysis(suppose_example(), fixture_execution())
  edited <- x
  edited$analyses[[1]]$execution$code <- "2 + 2"
  expect_error(validate_record(edited), class = "suppose_integrity")

  # Sealed again after the change, as a careful forger would.
  forge <- function(...) {
    a <- unclass(x$analyses[[1]])
    a$id <- a$type <- NULL
    changes <- list(...)
    a$execution[names(changes)] <- changes
    x$analyses <- list(seal(a, "suppose_analysis"))
    x
  }
  expect_no_error(validate_record(forge(code = "2 + 2")))
  plot <- function(...) {
    list(modifyList(
      list(type = "plot", media_type = "image/png", data = "iVBORw0KGgo="),
      list(...)
    ))
  }
  malformed <- list(
    list(runtime = "elsewhere"),
    list(language = "bash"),
    list(sandboxed = "yes"),
    list(code = " "),
    list(session_id = 1L),
    list(generation = 0L),
    list(outcome = NA_character_),
    list(note = "extra"),
    list(segments = "text"),
    list(segments = list(list(type = "output", text = 1L))),
    list(segments = list(list(type = "output", text = "x", html = "<b>"))),
    list(segments = plot(data = "PHN2Zz4=")),
    list(segments = plot(data = "iVBORw0KGgo=\" onerror=\"x")),
    list(segments = plot(media_type = "image/svg+xml"))
  )
  for (change in malformed) {
    expect_error(
      validate_record(do.call(forge, change)),
      class = "suppose_record"
    )
  }
  x$analyses <- rep(x$analyses, 2)
  expect_error(validate_record(x), class = "suppose_record")
})

test_that("a malformed execution is refused with what to check", {
  keep <- function(...) keep_analysis(suppose_example(), ...)
  expect_snapshot(error = TRUE, {
    keep("1 + 1")
    keep(fixture_execution()[-6])
    keep(fixture_execution("r", runtime = "bash", sandboxed = NA))
    keep(fixture_execution(segments = list(list(type = "plot", data = "x"))))
    keep(
      fixture_execution(segments = list(list(type = "plot", data = raw(8))))
    )
  })
})

test_that("saved analyses show how and where code ran, with its output in order", {
  skip_if_not_installed("shiny")
  x <- suppose_example()
  expect_match(as.character(analysis_inventory_ui(x)), "will be retained")
  x <- keep_analysis(
    x,
    fixture_execution(
      "python",
      segments = list(
        list(type = "output", text = "\033[1mbefore\033[0m <b>\n"),
        list(type = "plot", data = fixture_png()),
        list(type = "output", text = "\033]8;;https://x.org\aafter\033]8;;\a\n")
      )
    )
  )
  x <- keep_analysis(
    x,
    fixture_execution("sql", outcome = "running", segments = list())
  )
  # Removed when it is stored, not only when it is shown.
  expect_identical(
    x$analyses[[1]]$execution$segments[[3]]$text,
    "after\n"
  )
  page <- vapply(analysis_inventory_ui(x), as.character, "")
  expect_match(page[[1]], "Python \u2014 finished", fixed = TRUE)
  expect_match(page[[1]], "Sandboxed", fixed = TRUE)
  expect_match(page[[1]], "mcp-console 0.4.0", fixed = TRUE)
  expect_match(page[[1]], "<pre><code[^>]*>print\\(2\\)</code></pre>")
  expect_match(page[[1]], "before &lt;b&gt;.*data:image/png.*after")
  expect_match(page[[1]], "Read the output for errors", fixed = TRUE)
  expect_no_match(page[[1]], "\033|\\[1m")
  expect_match(page[[2]], "SQL \u2014 running", fixed = TRUE)
  expect_match(page[[2]], "still running", fixed = TRUE)
  expect_match(page[[2]], "No output.", fixed = TRUE)
})

test_that("a host can count and read analyses, without the plots", {
  store <- host_store(withr::local_tempdir())
  key <- host_key("ada", "project", "c-1", "tab-1", NULL)
  x <- keep_analysis(suppose_example(), fixture_execution())
  host_record_write(store, key, "x", x)
  host_open_record(store, key, "x")
  expect_identical(host_state(store, key)$retained$analyses, 1L)
  read <- host_read_inquiry(store, key, "analyses")
  expect_length(read$items, 1)
  run <- read$items[[1]]$execution
  expect_identical(run$code, "1 + 1")
  expect_identical(run$segments[[1]]$text, "before\n")
  expect_null(run$segments[[2]]$data)
})
