test_that("chat offers a checked copy of a file, and the record stays as it is", {
  skip_if_not_installed("ellmer")
  asked <- NULL
  workspace <- fixture_workspace(running_at = function(time) {
    asked <<- time
    list(session_id = "console_1", execution_id = "cell-2")
  })
  x <- suppose_example()
  world <- suppose_model_example("curved")
  path <- workspace_file(workspace, world)
  s <- offer_session(x, workspace)
  answer <- s$offer(path)
  expect_identical(answer$file$title, world$title)
  expect_identical(answer$limitations, unlist(world$limitations))
  expect_match(answer$status, "not in the record", fixed = TRUE)
  expect_null(answer$file$text)
  # The time when the file last changed, not when chat offered it.
  expect_identical(
    asked,
    fs::file_info(file.path(workspace$working_dir, path))$change_time
  )
  # Nothing shows before the response ends, and nothing at all if it stops.
  expect_length(s$published$drafts, 0)
  # The file can change or go; what was offered does not.
  unlink(file.path(workspace$working_dir, path))
  s$session$finish(s$id, "Offered.")
  d <- s$published$drafts[[artifact_form(path)]]
  check_seal(d, "suppose_form_draft")
  expect_identical(d$base_id, proposal_basis_id(x))
  expect_identical(parse_artifact(d$values$text, "model_world")$id, world$id)
  expect_identical(d$values$execution_id, "cell-2")
  expect_identical(d$source_quote, "Keep the curved model.")

  s <- offer_session(x, workspace)
  s$offer(workspace_file(workspace, world))
  s$session$cancel()
  expect_length(s$published$drafts, 0)
})

test_that("chat can offer only a finished file from this conversation", {
  skip_if_not_installed("ellmer")
  workspace <- fixture_workspace()
  world <- suppose_model_example("linear")
  path <- workspace_file(workspace, world)
  s <- offer_session(suppose_example(), workspace)
  refused <- function(..., class) {
    expect_error(s$offer(...), class = paste0("suppose_", class))
  }
  # Another conversation's file, or one of the person's own.
  other <- file.path(workspace$working_dir, ".suppose/console/results-10")
  dir.create(other)
  artifact_file(other, world)
  artifact_file(workspace$working_dir, world)
  refused(".suppose/console/results-10/made.json", class = "artifact_path")
  refused("made.json", class = "artifact_path")
  refused(
    file.path(workspace$folder, "../results-10/made.json"),
    class = "artifact_path"
  )
  refused(
    file.path(workspace$working_dir, path),
    class = "artifact_path"
  )
  refused(workspace_file(workspace, "{}", "fit.rds"), class = "artifact_format")
  refused(workspace_file(workspace, "{}", "no.json"), class = "artifact_format")
  refused(path, "observations", class = "artifact_format")
  refused(path, "projection", class = "artifact_format")
  refused(path, quote = "Keep all of them.", class = "source")
  changed <- world
  changed$threshold <- 1
  refused(workspace_file(workspace, changed, "bad.json"), class = "integrity")

  busy <- offer_session(
    suppose_example(),
    utils::modifyList(workspace, list(is_running = function() TRUE))
  )
  expect_error(busy$offer(path), "still running", class = "suppose_busy")
  # None of these left anything behind.
  s$session$finish(s$id, "None.")
  expect_length(s$published$drafts, 0)
})

test_that("chat hears what the record holds, and what has to come first", {
  skip_if_not_installed("ellmer")
  workspace <- fixture_workspace()
  pilot <- suppose_projection_example()
  empty <- elicitation_record(claim("Do we need every sensor?", author = "Ada"))
  world <- workspace_file(workspace, pilot$world, "world.json")
  comparison <- workspace_file(workspace, pilot$projection, "comparison.json")

  s <- offer_session(empty, workspace)
  expect_error(
    s$offer(comparison, "projection"),
    "has to come first",
    class = "suppose_artifact"
  )
  # Its model can wait beside it, from this response or an earlier one.
  s$offer(world)
  expect_identical(
    s$offer(comparison, "projection")$adds_after,
    pilot$world$title
  )
  s$session$finish(s$id, "Offered.")
  waiting <- list(values = list(waiting = artifact_waiting(s$published$drafts)))
  later <- offer_session(empty, workspace, waiting)
  expect_identical(
    later$offer(comparison, "projection")$adds_after,
    pilot$world$title
  )

  held <- offer_session(record_model_world(empty, pilot$world), workspace)
  expect_null(held$offer(comparison, "projection")$adds_after)
  expect_error(
    held$offer(world),
    "already holds this model snapshot",
    class = "suppose_artifact"
  )
})

test_that("a few files can wait, and a newer version takes the place of the old", {
  skip_if_not_installed("ellmer")
  workspace <- fixture_workspace()
  s <- offer_session(suppose_example(), workspace)
  names <- c("linear", "curved", "waiting", "smooth", "conversion")
  for (name in names) {
    s$offer(workspace_file(
      workspace,
      suppose_model_example(name),
      paste0(name, ".json")
    ))
  }
  ordinal <- suppose_model_example("ordinal")
  expect_error(
    s$offer(workspace_file(workspace, ordinal, "more.json")),
    "5 files already wait",
    class = "suppose_busy"
  )
  s$offer(workspace_file(workspace, ordinal, "linear.json"))
  s$session$finish(s$id, "Offered.")
  drafts <- s$published$drafts
  expect_length(drafts, 5)
  expect_identical(drafts[[1]]$values$title, ordinal$title)
})

test_that("the tool is there only when there is a folder to take files from", {
  skip_if_not_installed("ellmer")
  x <- suppose_example()
  without <- new_proposal_session(function() x, general = TRUE)
  id <- without$begin("Keep it.")
  expect_null(artifact_tool(without, id))

  workspace <- fixture_workspace()
  with <- new_proposal_session(
    function() x,
    general = TRUE,
    get_workspace = function() workspace
  )
  id <- with$begin("Keep it.")
  tool <- artifact_tool(with, id)
  expect_match(tool@description, workspace$folder, fixed = TRUE)
  expect_match(tool@description, artifact_write_code, fixed = TRUE)
  # The sandbox can be turned off while a response is running.
  path <- workspace_file(workspace, suppose_model_example("linear"))
  workspace <- NULL
  expect_error(
    tool(path, "model_world", "Keep it.", "They asked"),
    "Turn on the sandboxed Console",
    class = "suppose_console"
  )
})

test_that("a table of measurements goes to the form that maps its columns", {
  skip_if_not_installed("ellmer")
  ran <- list(session_id = "console_1", execution_id = "cell-4")
  workspace <- fixture_workspace(running_at = function(time) ran)
  x <- elicitation_record(claim("Hotter drying may help", "Ada"))
  path <- workspace_file(workspace, cleaned_csv, "clean.csv")
  # Written on Windows, where lines end in another way.
  writeBin(
    charToRaw(paste0(cleaned_csv, "\r\n", collapse = "")),
    file.path(workspace$working_dir, path)
  )
  s <- offer_session(x, workspace)
  answer <- s$offer(path, "observations", table = cleaned_table())
  expect_identical(answer$file$execution_id, "cell-4")
  expect_equal(answer$preview$rows, 6)
  expect_null(answer$values$csv_text)
  expect_match(answer$status, "human review")
  s$session$finish(s$id, "Offered.")
  expect_named(s$published$drafts, "import")
  d <- s$published$drafts$import
  expect_identical(
    d$values$csv_text,
    paste0(cleaned_csv, "\n", collapse = "")
  )
  expect_identical(
    d$artifact$sha256,
    digest::digest(
      file = file.path(workspace$working_dir, path),
      algo = "sha256"
    )
  )
  saved <- measurement_form_preview(x, d$values, d)$record
  expect_length(saved$observations[[1]]$data$rows, 6)
  expect_length(saved$predictors, 1)
  entry <- saved$artifacts[[1]]
  expect_identical(entry$kind, "observations")
  expect_identical(entry$attached_id, saved$observations[[1]]$id)
  expect_identical(entry$execution_id, "cell-4")
  expect_false(entry$edited)

  # The person has to be able to say where the numbers come from.
  s <- offer_session(x, workspace)
  expect_error(
    s$offer(path, "observations", table = cleaned_table(protocol = "")),
    "protocol"
  )
  expect_error(
    s$offer(path, "observations", table = list(measurements_id = "a")),
    "can hold only",
    class = "suppose_artifact_format"
  )
  s$session$finish(s$id, "None.")
  expect_length(s$published$drafts, 0)
})

test_that("a table of predictors has to fit measurements in the record", {
  skip_if_not_installed("ellmer")
  workspace <- fixture_workspace()
  x <- measured_record()
  id <- x$observations[[1]]$id
  csv <- c("observation_id,humidity", paste0("R", 1:6, ",", 41:46))
  path <- workspace_file(workspace, csv, "humidity.csv")
  about <- list(predictor_units = "%", source = "Hygrometer log")
  offer <- function(x, path, ...) {
    offer_session(x, workspace)$offer(
      path,
      "predictors",
      table = utils::modifyList(about, list(...))
    )
  }
  answer <- offer(x, path)
  expect_identical(answer$file$title, "humidity")
  # The only measurements there are.
  expect_identical(answer$file$table$measurements_id, id)

  expect_error(offer(question_record(), path), "holds no measurements")
  expect_error(offer(x, path, measurements_id = "x"), "Select one retained")
  expect_error(
    offer(x, path, predictor_units = c("%", "s")),
    "in the order of the columns"
  )
  expect_error(offer(x, path, id_column = "run"), "can hold only")
  short <- workspace_file(workspace, csv[-7], "short.csv")
  expect_error(offer(x, short), "exactly once", class = "suppose_identity")
  words <- workspace_file(workspace, sub("44", "wet", csv), "words.csv")
  expect_error(offer(x, words), "nonnumeric")

  twice <- measured_record(x, "Pilot of October")
  expect_error(offer(twice, path), "Say which measurements", fixed = TRUE)
  chosen <- twice$observations[[2]]$id
  expect_identical(
    offer(twice, path, measurements_id = chosen)$file$table$measurements_id,
    chosen
  )
})

test_that("an agent says where its code leaves files for as long as it runs code", {
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  local_fake_console(fake_console())
  folder <- normalizePath(withr::local_tempdir())
  agent <- fixture_console_agent(folder = folder)
  workspace <- agent$inquiry_workspace()
  expect_identical(workspace$working_dir, folder)
  expect_true(dir.exists(file.path(folder, workspace$folder)))
  expect_false(workspace$is_running())
  agent$inquiry_close()
  expect_null(agent$inquiry_workspace())
  without <- agent$inquiry_config()
  without$bundles <- character()
  expect_null(agent$inquiry_reconfigure(without)$inquiry_workspace())
})

test_that("a file from the real Console is traced to the cell that wrote it", {
  skip_if(
    !identical(Sys.getenv("SUPPOSE_TEST_CONSOLE"), "true"),
    "Set SUPPOSE_TEST_CONSOLE=true to test the real Console"
  )
  skip_if_not_installed("mcp.console")
  skip_if_no_deputy()
  agent <- fixture_console_agent(
    folder = normalizePath(withr::local_tempdir())
  )
  withr::defer(agent$inquiry_close())
  workspace <- agent$inquiry_workspace()
  world <- suppose_model_example("ordinal")
  run <- function(...) {
    result <- agent$inquiry_extra_tools()[[1]](..., timeout_ms = 300000L)
    if (promises::is.promising(result)) await_r(result, 300) else result
  }
  # The snapshot is data that code reads and writes again.
  source <- file.path(workspace$working_dir, "world.json")
  artifact_file(workspace$working_dir, world, "world.json")
  path <- file.path(workspace$folder, "again.json")
  run(r = "1 + 1")
  run(
    r = sprintf(
      "x <- jsonlite::parse_json(file('%s'), simplifyVector = TRUE, simplifyDataFrame = FALSE, simplifyMatrix = FALSE); path <- '%s'; %s",
      source,
      path,
      artifact_write_code
    )
  )
  run(python = "2 + 2")
  s <- offer_session(suppose_example(), workspace)
  answer <- s$offer(path)
  expect_identical(answer$file$content_id, world$id)
  expect_identical(answer$file$execution_id, "cell-2")
})
