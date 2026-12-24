copied <- function(folder, copy) list.files(file.path(folder, copy$folder))
read_copy <- function(folder, copy, file) {
  utils::read.csv(file.path(folder, copy$folder, file))
}

test_that("the copies hold every attached table and a summary that explains them", {
  folder <- withr::local_tempdir()
  record <- regression_fixture(missing = TRUE)$record
  record <- record_cohorts(record, cohort_import(), "Learn from sales")
  record$conversation <- list(list(
    role = "user",
    text = "private words",
    status = "complete",
    created_at = "2026-01-01T12:00:00Z"
  ))
  copy <- console_record_copy(folder)
  copy$update(record)
  expect_identical(
    copied(folder, copy),
    c(
      "cohorts-1.csv",
      "observations-1.csv",
      "predictors-1.csv",
      "record-summary.json"
    )
  )
  measured <- read_copy(folder, copy, "observations-1.csv")
  attached <- record$observations[[1]]$data$rows
  expect_identical(nrow(measured), length(attached))
  expect_true(is.na(measured$outcome[1]))
  expect_equal(measured$outcome[2], attached[[2]]$outcome)
  settings <- read_copy(folder, copy, "predictors-1.csv")
  expect_equal(settings$temperature[2], 150)
  results <- read_copy(folder, copy, "cohorts-1.csv")
  expect_identical(nrow(results), length(record$cohorts[[1]]$data$rows[[1]]))

  text <- readLines(file.path(folder, copy$folder, "record-summary.json"))
  summary <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  about <- summary$tables[[1]]
  expect_identical(about$file, "observations-1.csv")
  expect_identical(about$id, record$observations[[1]]$id)
  expect_identical(about$units, "MPa")
  expect_identical(
    summary$interpretation$text,
    utils::tail(record$revisions, 1)[[1]]$claim$text
  )
  expect_no_match(paste(text, collapse = "\n"), "private words")
})

test_that("the copies follow the record, and are left alone when it has not changed", {
  folder <- withr::local_tempdir()
  written <- 0
  local_mocked_bindings(write_read_only = function(content, path) {
    written <<- written + 1
    writeLines("copy", path)
  })
  record <- suppose_example()
  copy <- console_record_copy(folder)
  copy$update(NULL)
  expect_false(dir.exists(file.path(folder, ".suppose")))
  copy$update(record)
  expect_identical(copied(folder, copy), "record-summary.json")
  expect_identical(written, 1)
  copy$update(record)
  # A new analysis is not part of the copies.
  record$analyses <- list(list(code = "1 + 1"))
  copy$update(record)
  expect_identical(written, 1)
  copy$update(regression_fixture()$record)
  expect_identical(
    copied(folder, copy),
    c("observations-1.csv", "predictors-1.csv", "record-summary.json")
  )
  copy$update(record)
  expect_identical(copied(folder, copy), "record-summary.json")
})

test_that("a changed copy changes nothing else and is written again", {
  folder <- withr::local_tempdir()
  record <- regression_fixture()$record
  before <- record
  copy <- console_record_copy(folder)
  copy$update(record)
  path <- file.path(folder, copy$folder, "observations-1.csv")
  original <- readLines(path)
  skip_on_os("windows")
  expect_identical(as.character(file.info(path)$mode), "400")
  Sys.chmod(path, "0600")
  writeLines("outcome\n999", path)
  expect_identical(record, before)
  copy$update(record)
  expect_identical(readLines(path), original)
})

test_that("closing removes only what Suppose wrote", {
  folder <- withr::local_tempdir()
  one <- console_record_copy(folder)
  two <- console_record_copy(folder)
  expect_false(identical(one$folder, two$folder))
  one$update(suppose_example())
  two$update(suppose_example())
  expect_identical(
    readLines(file.path(folder, ".suppose/console/.gitignore")),
    console_ignore
  )
  one$remove()
  expect_false(dir.exists(file.path(folder, one$folder)))
  expect_true(dir.exists(file.path(folder, two$folder)))
  two$remove()
  one$remove()
  # The other conversation was first, so its folders go when it is last too.
  kept <- withr::local_tempdir()
  dir.create(file.path(kept, ".suppose", "conversations"), recursive = TRUE)
  copy <- console_record_copy(kept)
  copy$update(suppose_example())
  copy$remove()
  expect_identical(
    list.files(file.path(kept, ".suppose"), all.files = TRUE, no.. = TRUE),
    "conversations"
  )
})

test_that("closing keeps an ignore file that someone else wrote", {
  folder <- withr::local_tempdir()
  ignore <- file.path(folder, ".suppose", "console", ".gitignore")
  dir.create(dirname(ignore), recursive = TRUE)
  for (rules in list("private.csv", c(console_ignore, "!keep.csv"))) {
    writeLines(rules, ignore)
    copy <- console_record_copy(folder)
    copy$update(suppose_example())
    expect_identical(readLines(ignore), rules)
    copy$remove()
    expect_identical(readLines(ignore), rules)
  }
})

test_that("a folder that cannot be written to stops the cell with a reason", {
  skip_if_not_installed("ellmer")
  folder <- withr::local_tempdir()
  # A file where the folder belongs works on every system and for every user.
  writeLines("", file.path(folder, ".suppose"))
  copy <- console_record_copy(folder)
  console <- fake_console()
  session <- console_session(
    folder,
    console$client,
    prepare = function() copy$update(suppose_example())
  )
  error <- expect_error(session$tool(r = "1"), class = "suppose_console")
  expect_match(conditionMessage(error), "working folder", fixed = TRUE)
  expect_length(console$log$calls, 0)
  # Asking for earlier output does not need the copies.
  expect_no_error(session$tool())
})

test_that("closing removes the copies that a failed write left behind", {
  folder <- withr::local_tempdir()
  copy <- console_record_copy(folder)
  write <- write_read_only
  local_mocked_bindings(
    write_read_only = function(content, path) {
      if (basename(path) == "record-summary.json") {
        stop("No space left on device")
      }
      write(content, path)
    }
  )
  expect_error(
    copy$update(regression_fixture()$record),
    class = "suppose_console"
  )
  # The data was written before the summary failed.
  expect_true(
    file.exists(file.path(folder, copy$folder, "observations-1.csv"))
  )
  copy$remove()
  expect_false(dir.exists(file.path(folder, ".suppose")))
  # Closing twice does nothing more.
  expect_no_error(copy$remove())
})

test_that("code in the workbench reads the record as it is now", {
  skip_if_no_app()
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  folder <- withr::local_tempdir()
  seen <- NULL
  console <- fake_console(function(arguments) {
    seen <<- list.files(
      file.path(folder, ".suppose"),
      recursive = TRUE,
      pattern = "csv|json"
    )
    console_says("ran")
  })
  local_fake_console(console)
  record <- suppose_example()
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(
        input,
        output,
        session,
        initial = record,
        agent_factory = function() fixture_console_agent(folder = folder)
      )
    },
    {
      run <- function() {
        tools <- state$client()$inquiry_extra_tools()
        tools[[1]](r = "list.files()")
        tools[[1]]@description
      }
      expect_match(run(), ".suppose/console/inquiry-", fixed = TRUE)
      expect_identical(basename(seen), "record-summary.json")
      state$record(regression_fixture()$record)
      run()
      expect_identical(
        basename(seen),
        c("observations-1.csv", "predictors-1.csv", "record-summary.json")
      )
      # A new conversation starts with a new folder, and the last one goes.
      first <- unique(dirname(seen))
      session$onFlushed(function() state$reset_runtime(), once = TRUE)
      session$flushReact()
      run()
      expect_length(unique(dirname(seen)), 1)
      expect_false(first %in% dirname(seen))
    }
  )
  expect_false(dir.exists(file.path(folder, ".suppose")))
})

test_that("an agent without a record writes no copies", {
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  folder <- withr::local_tempdir()
  local_fake_console(fake_console())
  agent <- fixture_console_agent(folder = folder)
  tool <- agent$inquiry_extra_tools()[[1]]
  tool(r = "1")
  expect_no_match(tool@description, "record-summary", fixed = TRUE)
  agent$inquiry_close()
  expect_length(list.files(folder, all.files = TRUE, no.. = TRUE), 0)
})
