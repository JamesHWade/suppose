test_that("the status says whether Console can run here", {
  local_mocked_bindings(console_installed = function() FALSE)
  expect_identical(console_status(), list(state = "missing"))

  local_mocked_bindings(
    console_installed = function() TRUE,
    console_program = function() "",
    console_run = function(...) stop("nothing to run")
  )
  expect_identical(console_status(), list(state = "download"))

  local_mocked_bindings(
    console_program = function() "/opt/mcp-console",
    console_run = fake_console_program()
  )
  ready <- console_status()
  expect_identical(ready$state, "ready")
  expect_identical(ready$version, "0.4.0")

  local_mocked_bindings(
    console_run = fake_console_program(
      list(status = 1L, output = c("", "  bwrap: No permissions", "more"))
    )
  )
  blocked <- console_status()
  expect_identical(blocked$state, "blocked")
  expect_identical(blocked$reason, "bwrap: No permissions")

  local_mocked_bindings(
    console_run = fake_console_program(
      list(status = 124L, output = character())
    )
  )
  expect_match(console_status()$reason, "did not finish")

  local_mocked_bindings(console_run = function(...) stop("cannot run"))
  expect_identical(console_status()$state, "blocked")
  expect_identical(console_status()$reason, "cannot run")
})

test_that("the sandbox is tried without anyone's settings, and as strictly as it is used", {
  asked <- list()
  local_mocked_bindings(
    console_installed = function() TRUE,
    console_program = function() "/opt/mcp-console",
    console_run = function(program, arguments) {
      asked <<- c(asked, list(arguments))
      list(status = 0L, output = "mcp-console 0.4.0")
    }
  )
  console_status()
  trial <- asked[[2]]
  expect_identical(trial[1:2], c("--no-config", "sandbox"))
  expect_in(
    c("sandbox.profile=read_only", "sandbox.network=restricted"),
    trial
  )
})

test_that("a program that cannot run is reported and does not stop the app", {
  skip_on_os("windows")
  program <- withr::local_tempfile(
    lines = c("#!/bin/sh", "echo 'needs a newer system' >&2", "exit 3")
  )
  Sys.chmod(program, "0755")
  local_mocked_bindings(
    console_installed = function() TRUE,
    console_program = function() program
  )
  status <- console_status()
  expect_identical(status$state, "blocked")
  expect_identical(status$reason, "needs a newer system")
})

test_that("the Tools window explains each status", {
  skip_if_not_installed("shiny")
  folder <- withr::local_tempdir()
  ready <- list(
    state = "ready",
    program = "/opt/mcp-console",
    version = "0.4.0"
  )
  expect_snapshot({
    status_text(list(state = "missing"))
    status_text(list(state = "download"))
    status_text(list(state = "download"), "console", folder)
    status_text(ready)
    status_text(
      list(
        state = "blocked",
        program = "/opt/mcp-console",
        reason = "bwrap: No permissions"
      )
    )
  })
  dir.create(file.path(folder, ".agents", "console"), recursive = TRUE)
  file.create(file.path(folder, ".agents", "console", "config.yaml"))
  expect_snapshot(status_text(ready, c("r", "console"), folder))
})

test_that("Console is offered before R, and only when it is installed", {
  skip_if_no_deputy()
  skip_if_not_installed("shinychat")
  shown <- NULL
  local_mocked_bindings(
    showModal = function(ui, session) shown <<- as.character(ui),
    .package = "shiny"
  )
  open <- function() {
    shiny::testServer(
      function(input, output, session) {
        inquiry_server(
          input,
          output,
          session,
          agent_factory = function() {
            suppose_agent(ellmer::chat_openai_compatible(
              base_url = "http://127.0.0.1:1/v1",
              model = "fixture-model",
              credentials = function() "fixture",
              echo = "none"
            ))
          }
        )
      },
      session$setInputs(open_tools = 1)
    )
    shown
  }
  local_fake_console(fake_console())
  page <- open()
  place <- function(id) regexpr(paste0("tools_enable_", id), page)
  expect_lt(place("console"), place("r\""))
  switches <- function(page) {
    parts <- strsplit(page, "<fieldset", fixed = TRUE)[[1]][-1]
    disabled <- startsWith(parts, " disabled")
    names(disabled) <- sub(
      '(?s).*?id="tools_enable_([a-z]+)".*',
      "\\1",
      parts,
      perl = TRUE
    )
    disabled
  }
  expect_false(any(switches(page)))
  # Nothing that runs code is on until the person turns it on.
  expect_no_match(page, "tools_enable_[^>]*checked")

  local_mocked_bindings(console_installed = function() FALSE)
  page <- open()
  expect_identical(names(which(switches(page))), "console")
})

test_that("Tools opens before a model is connected", {
  skip_if_no_deputy()
  skip_if_not_installed("shinychat")
  shown <- NULL
  local_mocked_bindings(
    showModal = function(ui, session) shown <<- as.character(ui),
    .package = "shiny"
  )
  local_fake_console(fake_console())
  shiny::testServer(
    function(input, output, session) inquiry_server(input, output, session),
    session$setInputs(open_tools = 1)
  )
  expect_match(shown, "Choose a conversation model", fixed = TRUE)
})

test_that("opening Tools again checks Console again", {
  skip_if_no_deputy()
  skip_if_not_installed("shinychat")
  local_fake_console(fake_console())
  installed <- FALSE
  local_mocked_bindings(console_installed = function() installed)
  shiny::testServer(
    function(input, output, session) inquiry_server(input, output, session),
    {
      session$setInputs(open_tools = 1)
      shown <- function() output$tools_console_status$html
      expect_match(shown(), "Not installed", fixed = TRUE)
      installed <<- TRUE
      session$setInputs(open_tools = 2)
      expect_match(shown(), "Ready", fixed = TRUE)
    }
  )
})

test_that("turning Console on turns unsandboxed R off, once", {
  skip_if_no_deputy()
  skip_if_not_installed("shinychat")
  local_fake_console(fake_console())
  # Replaced here: inside testServer() it would stay replaced for later tests.
  starts <- TRUE
  connect <- console_connect
  local_mocked_bindings(
    console_connect = function(...) {
      if (starts) connect(...) else abort_suppose("No.", "console")
    }
  )
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(
        input,
        output,
        session,
        agent_factory = function() {
          suppose_agent(
            ellmer::chat_openai_compatible(
              base_url = "http://127.0.0.1:1/v1",
              model = "fixture-model",
              credentials = function() "fixture",
              echo = "none"
            ),
            bundles = c("files", "r")
          )
        }
      )
    },
    {
      bundles <- function() state$client()$inquiry_config()$bundles
      session$flushReact()
      expect_match(output$tools_console_status$html, "Ready.", fixed = TRUE)
      session$setInputs(tools_enable_r = TRUE, tools_enable_console = TRUE)
      expect_identical(bundles(), c("files", "console"))
      expect_match(output$tools_console_status$html, "On.", fixed = TRUE)
      # The browser answers the updated switch.
      session$setInputs(tools_enable_r = FALSE)
      expect_identical(bundles(), c("files", "console"))
      # A person can still choose to have both.
      session$setInputs(tools_enable_r = TRUE)
      expect_identical(bundles(), c("files", "console", "r"))
      expect_match(output$tools_console_status$html, "is on too", fixed = TRUE)
      # Turning Console off leaves R as it was.
      session$setInputs(tools_enable_console = FALSE)
      expect_identical(bundles(), c("files", "r"))
      # When Console cannot start, R stays on.
      starts <<- FALSE
      session$setInputs(tools_enable_console = TRUE)
      expect_identical(bundles(), c("files", "r"))
    }
  )
})

test_that("chat names the tool that a person can turn on", {
  expect_match(
    inquiry_prompt(sandbox = TRUE),
    "turn on \"Run R, Python and SQL"
  )
  expect_match(inquiry_prompt(sandbox = FALSE), "turn on \"Run R code\"")
})

test_that("the real Console's sandbox starts, or says why not", {
  skip_if(
    !identical(Sys.getenv("SUPPOSE_TEST_CONSOLE"), "true"),
    "Set SUPPOSE_TEST_CONSOLE=true to test the real Console"
  )
  skip_if_not_installed("mcp.console")
  skip_if(!nzchar(console_program()), "mcp-console is not on the PATH")
  expect_identical(console_status()$state, "ready")
})
