test_that("Suppose decides what the sandbox allows, and ignores a folder's own settings", {
  skip_if_not_installed("ellmer")
  folder <- withr::local_tempdir()
  writeLines("KEY=secret", file.path(folder, ".Renviron"))
  withr::local_envvar(OPENROUTER_API_KEY = "secret", MY_TOKEN = "secret")
  console <- fake_console()
  session <- console_session(folder, console$client)
  settings <- console$log$overrides
  expect_identical(settings$sandbox$profile, "read_only")
  expect_false(settings$sandbox$network)
  expect_true(
    normalizePath(file.path(folder, ".Renviron")) %in%
      settings$sandbox$filesystem$deny
  )
  expect_true(all(file.exists(settings$sandbox$filesystem$deny)))
  expect_false(settings$inherit_environment)
  expect_true("PATH" %in% names(settings$environment))
  expect_false("secret" %in% settings$environment)
  expect_identical(settings$environment[["R_ENVIRON_USER"]], nullfile())
  expect_null(console$log$project_file)
  expect_null(settings$sandbox$filesystem$read_write)
  session$close()
  # Code can write in one folder, and Console is asked for no other.
  results <- file.path(normalizePath(folder), "results")
  console_session(folder, console$client, results = results)$close()
  expect_identical(
    console$log$overrides$sandbox$filesystem$read_write,
    list(results)
  )
})

test_that("Suppose does not start Console with wider access than it asked for", {
  wider <- list(
    list(sandbox = FALSE),
    list(sandbox = list(profile = "workspace", network = "restricted")),
    list(sandbox = list(profile = "read_only", network = "enabled")),
    list(
      sandbox = list(
        profile = "read_only",
        network = "restricted",
        filesystem = list(read_write = "/tmp")
      )
    )
  )
  for (settings in wider) {
    settings$inherit_environment <- FALSE
    expect_error(check_console_sandbox(settings), class = "suppose_console")
  }
  writable <- function(...) {
    list(
      sandbox = list(
        profile = "read_only",
        network = "restricted",
        filesystem = list(read_write = list(...))
      ),
      inherit_environment = FALSE
    )
  }
  results <- file.path(normalizePath(tempdir()), "results")
  expect_no_error(check_console_sandbox(writable(results), results))
  for (settings in list(
    writable(),
    writable(dirname(results)),
    writable(results, tempdir())
  )) {
    expect_error(
      check_console_sandbox(settings, results),
      class = "suppose_console"
    )
  }
  expect_error(
    check_console_sandbox(list(
      sandbox = list(profile = "read_only", network = "restricted"),
      inherit_environment = TRUE
    )),
    class = "suppose_console"
  )
})

test_that("refused settings are not mistaken for a missing program", {
  client <- fake_console()$client
  client$load_config <- function(...) list(sandbox = FALSE)
  error <- expect_error(
    console_session(tempdir(), client),
    "did not accept the sandbox settings",
    class = "suppose_console"
  )
  expect_no_match(rlang::cnd_message(error), "mcp-console", fixed = TRUE)
})

test_that("a missing package or program says what to install", {
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  local_mocked_bindings(console_installed = function() FALSE)
  missing <- expect_error(fixture_console_agent(), class = "suppose_console")
  expect_match(conditionMessage(missing), "mcp.console", fixed = TRUE)
  expect_match(conditionMessage(missing), "pak::pak", fixed = TRUE)
  console <- fake_console()
  console$client$tools <- function(...) stop("no {uv} here")
  local_fake_console(console)
  failed <- expect_error(fixture_console_agent(), class = "suppose_console")
  expect_match(conditionMessage(failed), "no {uv} here", fixed = TRUE)
  expect_match(conditionMessage(failed), "uv tool install", fixed = TRUE)
})

test_that("a long cell leaves R free, and its output comes back as one result", {
  skip_if_not_installed("ellmer")
  console <- fake_console(console_replies(
    console_still_running("step 1\n"),
    console_still_running(phase = "; no new output"),
    console_still_running("step 2\n"),
    console_says("end", fake_console_image())
  ))
  session <- console_session(tempdir(), console$client)
  promise <- session$tool(r = "slow()")
  expect_true(promises::is.promising(promise))
  result <- await_r(promise)
  expect_length(result@value, 2)
  expect_identical(result@value[[1]]@text, "step 1\nstep 2\nend")
  expect_s3_class(result@value[[2]], "ellmer::ContentImageInline")
  expect_identical(names(result@extra)[1], "io.modelcontextprotocol/serverInfo")
  expect_identical(
    console$log$calls,
    c(
      list(list(r = "slow()", timeout_ms = 100L)),
      rep(list(list(timeout_ms = 0L)), 3)
    )
  )
})

test_that("a cell that finishes at once is asked about once", {
  skip_if_not_installed("ellmer")
  console <- fake_console(console_replies(console_says("[1] 2\n")))
  session <- console_session(tempdir(), console$client)
  expect_identical(session$tool(r = "1 + 1")@value@text, "[1] 2\n")
  expect_length(console$log$calls, 1)
})

test_that("Suppose stops waiting when the model's wait is over or there is much to read", {
  skip_if_not_installed("ellmer")
  forever <- fake_console(console_replies(console_still_running(".")))
  session <- console_session(tempdir(), forever$client)
  # No time to wait, so the answer is Console's own.
  now <- session$tool(r = "slow()", timeout_ms = 0L)
  expect_match(now@value@text, "[running; poll", fixed = TRUE)
  expect_length(forever$log$calls, 1)
  later <- await_r(session$tool(timeout_ms = 250L))
  expect_match(later@value@text, "^\\.\\.+\n\\[elapsed")
  expect_match(later@value@text, "[running; poll", fixed = TRUE)
  chatty <- fake_console(console_replies(
    console_still_running(strrep("a", 5000))
  ))
  session <- console_session(tempdir(), chatty$client)
  result <- await_r(session$tool(r = "chatty()"))
  expect_length(chatty$log$calls, 2)
  expect_match(result@value@text, "[running; poll", fixed = TRUE)
})

test_that("Stop interrupts the cell that is running", {
  skip_if_not_installed("ellmer")
  console <- fake_console(function(arguments) {
    if (identical(arguments$control, "interrupt")) {
      console_says("\n")
    } else {
      console_still_running()
    }
  })
  session <- console_session(tempdir(), console$client)
  controller <- ellmer::stream_controller()
  session$watch(controller)
  promise <- session$tool(r = "slow()")
  controller$cancel()
  await_r(promise)
  last <- console$log$calls[[length(console$log$calls)]]
  expect_identical(last$control, "interrupt")
  # The conversation can go on afterwards.
  controller$reset()
  expect_no_error(await_r(session$tool(r = "1", timeout_ms = 150L)))
})

test_that("one cell runs at a time", {
  skip_if_not_installed("ellmer")
  console <- fake_console(console_replies(
    console_still_running(),
    console_says("done")
  ))
  session <- console_session(tempdir(), console$client)
  promise <- session$tool(r = "slow()")
  expect_error(session$tool(r = "2"), class = "suppose_console")
  expect_identical(await_r(promise)@value@text, "done")
  expect_no_error(session$tool(r = "2"))
})

test_that("a reply that Console marks as failed is a failed result", {
  skip_if_not_installed("ellmer")
  console <- fake_console(console_replies(
    ellmer::ContentText("only one language at a time"),
    list(ellmer::ContentText("drawing failed"), fake_console_image())
  ))
  session <- console_session(tempdir(), console$client)
  expect_identical(
    session$tool(r = "1", sql = "2")@error,
    "only one language at a time"
  )
  # An error cannot carry an image, so the reply stays whole instead.
  partial <- session$tool(r = "plot()")
  expect_null(partial@error)
  expect_length(partial@value, 2)
})

test_that("closing releases Console even while the history still holds its tool", {
  skip_if_not_installed("ellmer")
  console <- fake_console()
  session <- console_session(tempdir(), console$client)
  history <- list(session$tool)
  session$tool(r = "1")
  gc()
  expect_identical(console$log$open, 1L)
  session$close()
  expect_identical(console$log$open, 0L)
  expect_false(session$is_open())
  expect_error(history[[1]](r = "1"), class = "suppose_console")
})

test_that("the assistant runs Console under Deputy, one call at a time", {
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  skip_on_cran()
  busy <- FALSE
  overlapped <- FALSE
  console <- fake_console(function(arguments) {
    # A cell takes two requests: one to start it and one to collect it.
    if (!is.null(arguments$r)) {
      overlapped <<- overlapped || busy
      busy <<- TRUE
      return(console_still_running(paste0("ran ", arguments$r, "\n")))
    }
    busy <<- FALSE
    console_says("done")
  })
  local_fake_console(console)
  url <- local_scripted_provider(
    "send",
    list(r = "x <- 1"),
    more = list(list(r = "x + 1"))
  )
  agent <- fixture_console_agent(url)
  withr::defer(agent$inquiry_close())
  results <- list()
  agent$on_tool_result(function(result) results <<- c(results, list(result)))
  stream <- agent$stream_async("Calculate", stream = "content")
  drain_stream(stream)
  expect_length(results, 2)
  texts <- vapply(results, function(x) x@value@text, character(1))
  expect_identical(texts, c("ran x <- 1\ndone", "ran x + 1\ndone"))
  expect_false(overlapped)
  # Neither the shell nor R outside the sandbox came with it.
  expect_false(agent$permissions@bash)
  expect_false(agent$permissions@r_code)
})

test_that("a new conversation or setting starts Console again and closes the last one", {
  skip_if_no_app()
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  console <- fake_console()
  local_fake_console(console)
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(
        input,
        output,
        session,
        agent_factory = fixture_console_agent
      )
    },
    {
      first <- state$client()
      expect_identical(console$log$started, 1L)
      session$onFlushed(function() state$reset_runtime(), once = TRUE)
      session$flushReact()
      expect_false(identical(state$client(), first))
      expect_identical(console$log$started, 2L)
      expect_identical(console$log$open, 1L)
      # A closed agent does not start Console again when it is asked for tools.
      first$inquiry_extra_tools()
      expect_identical(console$log$started, 2L)
      session$setInputs(tools_enable_console = FALSE)
      expect_length(state$client()$inquiry_config()$bundles, 0)
      expect_identical(console$log$open, 0L)
      session$setInputs(tools_enable_console = TRUE)
      expect_identical(console$log$open, 1L)
    }
  )
  expect_identical(console$log$open, 0L)
})

test_that("the real Console runs R, Python and SQL inside the sandbox", {
  skip_if(
    !identical(Sys.getenv("SUPPOSE_TEST_CONSOLE"), "true"),
    "Set SUPPOSE_TEST_CONSOLE=true to test the real Console"
  )
  skip_if_not_installed("mcp.console")
  folder <- withr::local_tempdir()
  writeLines("a,b\n1,2", file.path(folder, "table.csv"))
  withr::local_envvar(OPENROUTER_API_KEY = "secret")
  dir.create(file.path(folder, "results"))
  session <- console_session(
    normalizePath(folder),
    results = file.path(normalizePath(folder), "results")
  )
  withr::defer(session$close())
  run <- function(...) {
    result <- session$tool(..., timeout_ms = 300000L)
    if (promises::is.promising(result)) await_r(result, 300) else result
  }
  first <- run(r = "x <- read.csv('table.csv'); plot(1:3); sum(x)")
  expect_match(first@value[[1]]@text, "[1] 3", fixed = TRUE)
  expect_s3_class(first@value[[2]], "ellmer::ContentImageInline")
  expect_match(run(r = "x$a + 41")@value@text, "42")
  expect_match(run(python = "6 * 7")@value@text, "42")
  expect_match(run(sql = "select 6 * 7 as answer")@value@text, "42")
  expect_match(run(r = "Sys.getenv('OPENROUTER_API_KEY')")@value@text, '""')
  run(r = "try(writeLines('x', 'written.txt'), silent = TRUE)")
  expect_false(file.exists(file.path(folder, "written.txt")))
  run(r = "try(writeLines('x', 'results/written.txt'), silent = TRUE)")
  expect_identical(readLines(file.path(folder, "results", "written.txt")), "x")
  run(
    r = "try(download.file('https://example.com', tempfile()), silent = TRUE)"
  )
  expect_match(
    run(r = "length(list.files(tempdir(), '^file'))")@value@text,
    "0"
  )
})
