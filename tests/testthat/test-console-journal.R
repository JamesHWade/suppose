# The executions that one call returned for the record's journal.
journal_of <- function(result, seconds = 10) {
  if (promises::is.promising(result)) {
    result <- await_r(result, seconds)
  }
  result@extra$suppose_executions
}

journal_text <- function(execution) {
  paste(
    unlist(lapply(execution$segments, function(s) s$text)),
    collapse = "|"
  )
}

# A session whose Console gives these replies in order.
journal_session <- function(...) {
  console <- fake_console(console_replies(...))
  console_session(tempdir(), console$client)
}

test_that("one call that ends its cell gives one execution", {
  skip_if_not_installed("ellmer")
  session <- journal_session(
    console_says("before\n", fake_console_image(), "after\n"),
    console_says("[done]")
  )
  first <- journal_of(session$tool(r = "plot(1:3)"))
  expect_length(first, 1)
  first <- first[[1]]
  expect_identical(first$code, "plot(1:3)")
  expect_identical(first$language, "r")
  expect_true(first$sandboxed)
  expect_identical(first$runtime_version, "0.4.0")
  expect_identical(first$outcome, "finished")
  expect_identical(
    vapply(first$segments, `[[`, "", "type"),
    c("output", "plot", "output")
  )
  expect_identical(first$segments[[2]]$data, fixture_png())

  second <- journal_of(session$tool(python = "x = 1"))[[1]]
  expect_identical(second$language, "python")
  expect_identical(second$session_id, first$session_id)
  expect_false(second$execution_id == first$execution_id)
  expect_true(first$fresh)
  expect_false(second$fresh)
  # Console's word for a cell without output is not output.
  expect_length(second$segments, 0)
})

test_that("a cell that takes several calls is one execution", {
  skip_if_not_installed("ellmer")
  session <- journal_session(
    console_still_running("one\n"),
    console_still_running("two\n"),
    ellmer::ContentText("[worker is already evaluating a cell; poll]"),
    console_says("[done]"),
    ellmer::ContentText("worker is already evaluating a cell"),
    console_says("three\n"),
    console_says("\n[idle]")
  )
  started <- journal_of(session$tool(r = "slow()", timeout_ms = 0L))[[1]]
  expect_identical(started$outcome, "running")
  expect_identical(journal_text(started), "one\n")
  more <- journal_of(session$tool(timeout_ms = 0L))[[1]]
  expect_identical(more$outcome, "running")
  expect_identical(journal_text(more), "one\ntwo\n")
  # Console refuses other code, and neither a note nor packages end the cell.
  expect_length(journal_of(session$tool(r = "other()")), 0)
  expect_length(journal_of(session$tool(note = "waiting")), 0)
  expect_length(
    journal_of(session$tool(requirements = list(r = list("cli")))),
    0
  )
  ended <- journal_of(session$tool(timeout_ms = 0L))[[1]]
  expect_identical(ended$outcome, "finished")
  expect_identical(journal_text(ended), "one\ntwo\nthree\n")
  expect_identical(ended$execution_id, started$execution_id)
  expect_length(journal_of(session$tool()), 0)
})

test_that("a new line that arrives on its own is kept", {
  skip_if_not_installed("ellmer")
  session <- journal_session(
    console_still_running("1"),
    console_still_running("\n"),
    console_still_running(),
    console_says("2\n\n[done]")
  )
  run <- function(...) journal_of(session$tool(..., timeout_ms = 0L))
  run(r = "slow()")
  run()
  run()
  expect_identical(
    run()[[1]]$segments,
    list(list(type = "output", text = "1\n2\n"))
  )
})

test_that("a cell that waits for input has not ended", {
  skip_if_not_installed("ellmer")
  session <- journal_session(
    console_says("[input requested: \"name? \"]\n[waiting for stdin]"),
    console_says("got Ada\n")
  )
  asked <- journal_of(session$tool(python = "input('name? ')"))[[1]]
  expect_identical(asked$outcome, "running")
  expect_identical(journal_text(asked), "[input requested: \"name? \"]")
  answered <- journal_of(session$tool(stdin = "Ada\n"))[[1]]
  expect_identical(answered$outcome, "finished")
  expect_match(journal_text(answered), "got Ada")
})

test_that("an interrupted cell says so, whoever interrupted it", {
  skip_if_not_installed("ellmer")
  session <- journal_session(
    console_still_running("partial\n"),
    console_says("\n"),
    console_still_running(),
    console_says("\n[1] \"next\"\n[done]")
  )
  session$tool(r = "slow()", timeout_ms = 0L)
  stopped <- journal_of(session$tool(control = "interrupt"))[[1]]
  expect_identical(stopped$outcome, "interrupted")
  # Console answers an interrupt with a new line of its own.
  expect_identical(journal_text(stopped), "partial\n\n")
  # An interrupt can come with the next cell.
  session$tool(r = "slow()", timeout_ms = 0L)
  both <- journal_of(session$tool(control = "interrupt", r = "'next'"))
  expect_identical(
    vapply(both, `[[`, "", "outcome"),
    c("interrupted", "finished")
  )
  expect_match(journal_text(both[[2]]), "next")

  # Stop in the workbench.
  console <- fake_console(function(arguments) {
    if (identical(arguments$control, "interrupt")) {
      console_says("\n")
    } else {
      console_still_running("so far\n")
    }
  })
  session <- console_session(tempdir(), console$client)
  controller <- ellmer::stream_controller()
  session$watch(controller)
  promise <- session$tool(r = "slow()")
  controller$cancel()
  stopped <- journal_of(promise)[[1]]
  expect_identical(stopped$outcome, "interrupted")
  expect_match(journal_text(stopped), "so far")
  # Also while a later call waits for the same cell.
  controller$reset()
  session$tool(r = "slow()", timeout_ms = 0L)
  promise <- session$tool()
  controller$cancel()
  expect_identical(journal_of(promise)[[1]]$outcome, "interrupted")
})

test_that("a restart or a crash begins again without earlier objects", {
  skip_if_not_installed("ellmer")
  lost <- "[worker stopped: in-memory state lost]\n[starting new worker]\n"
  session <- journal_session(
    console_says("1\n"),
    console_says(paste0(lost, "[idle]")),
    console_says(paste0(lost, "[idle]")),
    console_says("2\n"),
    ellmer::ContentText(paste0("[worker exited with status 0]\n", lost)),
    ellmer::ContentText("[worker is already evaluating a cell; poll]"),
    console_says(paste0(lost, "3\n"))
  )
  run <- function(...) journal_of(session$tool(...))
  expect_identical(run(r = "1")[[1]]$generation, 1L)
  expect_length(run(control = "restart"), 0)
  # Restarting twice loses nothing more.
  run(control = "restart")
  second <- run(r = "2")[[1]]
  expect_identical(second$generation, 2L)
  expect_true(second$fresh)
  expect_identical(second$reset_reason, "restart")
  crashed <- run(r = "quit()")[[1]]
  expect_identical(crashed$outcome, "failed")
  expect_identical(crashed$generation, 2L)
  expect_null(crashed$reset_reason)
  # Console is still starting, so this code did not run.
  expect_length(run(r = "early"), 0)
  third <- run(control = "restart", r = "3")[[1]]
  expect_identical(third$generation, 3L)
  expect_identical(third$reset_reason, "Console stopped")
})

test_that("a crash between two cells also starts a new generation", {
  skip_if_not_installed("ellmer")
  # What the real Console said on the next call after its worker was killed.
  crashed <- ellmer::ContentText(paste0(
    "[worker sideband read failed: worker sideband closed]\n",
    "[worker terminated by signal 9]\n",
    "[worker stopped: in-memory state lost]"
  ))
  session <- journal_session(
    console_says("1\n"),
    crashed,
    console_says("\n[idle]"),
    console_says("[starting new worker]\n2\n"),
    console_says("3\n"),
    console_still_running(),
    crashed,
    console_says("4\n")
  )
  run <- function(...) journal_of(session$tool(..., timeout_ms = 0L))
  run(r = "1")
  expect_length(run(), 0)
  expect_length(run(), 0)
  second <- run(r = "2")[[1]]
  expect_identical(second$generation, 2L)
  expect_true(second$fresh)
  expect_identical(second$reset_reason, "Console stopped")
  expect_identical(run(r = "3")[[1]]$generation, 2L)
  # A call about packages ends the open cell when it reports that it is gone.
  run(r = "slow()")
  gone <- run(requirements = list(r = "cli"))[[1]]
  expect_identical(gone$execution_id, "cell-4")
  expect_identical(gone$outcome, "failed")
  expect_identical(run(r = "4")[[1]]$generation, 3L)
})

test_that("calls that run no code are not executions", {
  skip_if_not_installed("ellmer")
  session <- journal_session(ellmer::ContentText("only one of r, python"))
  expect_length(journal_of(session$tool(r = "1", python = "2")), 0)
  expect_length(journal_of(session$tool(r = " ")), 0)
  # Code that Console could not run is one, with the reason.
  refused <- journal_of(session$tool(r = "library(notapackage)"))[[1]]
  expect_identical(refused$outcome, "failed")
  expect_match(journal_text(refused), "only one of")
})

test_that("a call that Console refuses leaves the open cell running", {
  skip_if_not_installed("ellmer")
  # What the real Console answered to each call while a cell was running.
  only_one <- "only one of `r`, `python`, or `sql` may be supplied"
  refused <- list(
    list(list(r = "1", python = "2"), only_one),
    list(list(control = "restart", r = "1", sql = "2"), only_one),
    list(list(r = 5), "failed to deserialize parameters: invalid type"),
    list(list(r = "  "), "[worker is already evaluating a cell; poll]"),
    list(list(control = "stop"), "failed to deserialize parameters"),
    list(
      list(control = "interrupt", requirements = list(r = "cli")),
      "`requirements` with `control = \"interrupt\"` requires a code cell"
    )
  )
  for (case in refused) {
    info <- deparse1(case[[1]])
    session <- journal_session(
      console_still_running("a\n"),
      ellmer::ContentText(case[[2]]),
      console_says("b\n"),
      ellmer::ContentText(case[[2]]),
      console_says("c\n")
    )
    run <- function(...) journal_of(session$tool(..., timeout_ms = 0L))
    expect_identical(run(r = "slow()")[[1]]$outcome, "running", info = info)
    expect_length(do.call(run, case[[1]]), 0)
    rest <- run()
    expect_length(rest, 1)
    expect_identical(rest[[1]]$execution_id, "cell-1", info = info)
    expect_identical(rest[[1]]$outcome, "finished", info = info)
    expect_identical(journal_text(rest[[1]]), "a\nb\n", info = info)
    # Nor did a refused restart lose the session's objects.
    expect_length(do.call(run, case[[1]]), 0)
    expect_identical(run(r = "next")[[1]]$generation, 1L, info = info)
  }
})

test_that("a restart that Console cannot prepare leaves the open cell running", {
  skip_if_not_installed("ellmer")
  # Console installs the packages first, and restarts only after that.
  session <- journal_session(
    console_still_running("a\n"),
    ellmer::ContentText("R package resolution failed"),
    console_says("b\n")
  )
  run <- function(...) journal_of(session$tool(..., timeout_ms = 0L))
  run(r = "slow()")
  new_packages <- list(r = "notapackage")
  expect_length(
    run(control = "restart", r = "2", requirements = new_packages),
    0
  )
  rest <- run()[[1]]
  expect_identical(rest$execution_id, "cell-1")
  expect_identical(rest$outcome, "finished")
  expect_identical(journal_text(rest), "a\nb\n")
})

test_that("an open cell fails when a later call says so", {
  skip_if_not_installed("ellmer")
  lost <- "[worker stopped: in-memory state lost]\n"
  session <- journal_session(
    console_still_running(),
    ellmer::ContentText("R package resolution failed"),
    console_says("n? \n[waiting for stdin]"),
    ellmer::ContentText(paste0("[worker exited with status 3]\n", lost)),
    console_says("2\n")
  )
  run <- function(...) journal_of(session$tool(..., timeout_ms = 0L))
  run(r = "library(notapackage)", requirements = list(r = "notapackage"))
  prepared <- run()[[1]]
  expect_identical(prepared$outcome, "failed")
  expect_match(journal_text(prepared), "resolution failed")
  run(python = "input('n? '); os._exit(3)")
  crashed <- run(stdin = "a\n")[[1]]
  expect_identical(crashed$execution_id, "cell-2")
  expect_identical(crashed$outcome, "failed")
  expect_identical(run(r = "2")[[1]]$reset_reason, "Console stopped")
})

test_that("an interrupt with empty code collects the cell's last output", {
  skip_if_not_installed("ellmer")
  session <- journal_session(
    console_still_running("a\n"),
    console_says("b\n\n[done]")
  )
  run <- function(...) journal_of(session$tool(..., timeout_ms = 0L))
  run(r = "slow()")
  last <- run(control = "interrupt", r = " ")
  expect_length(last, 1)
  expect_identical(last[[1]]$outcome, "interrupted")
  expect_identical(journal_text(last[[1]]), "a\nb\n")
})

test_that("the journal knows which cell was running at a time", {
  skip_if_not_installed("ellmer")
  during <- list()
  console <- fake_console(function(arguments) {
    during <<- c(during, list(Sys.time()))
    Sys.sleep(0.01)
    if (length(during) == 2L) {
      console_still_running()
    } else {
      console_says("[done]")
    }
  })
  session <- console_session(tempdir(), console$client)
  cell_at <- function(time) session$running_at(time)$execution_id
  expect_null(cell_at(Sys.time()))
  first <- journal_of(session$tool(r = "1"))[[1]]
  between <- Sys.time()
  expect_identical(
    session$running_at(during[[1]]),
    first[c("session_id", "execution_id")]
  )
  expect_false(session$is_running())
  Sys.sleep(0.01)

  # A cell runs until a later call has its end.
  second <- journal_of(session$tool(python = "2", timeout_ms = 0L))[[1]]
  expect_true(session$is_running())
  waiting <- Sys.time()
  expect_identical(cell_at(waiting), second$execution_id)
  journal_of(session$tool())
  expect_false(session$is_running())
  for (time in list(during[[2]], waiting, during[[3]])) {
    expect_identical(cell_at(time), second$execution_id)
  }
  expect_null(cell_at(between))
  expect_null(cell_at(Sys.time() + 1))
})

test_that("a file made while one cell gave way to another belongs to neither", {
  skip_if_not_installed("ellmer")
  during <- list()
  console <- fake_console(function(arguments) {
    during <<- c(during, list(Sys.time()))
    if (length(during) %in% c(1L, 3L)) {
      console_still_running()
    } else {
      console_says("[done]")
    }
  })
  session <- console_session(tempdir(), console$client)
  session$tool(r = "slow()", timeout_ms = 0L)
  # The first cell can write until Console has ended it.
  session$tool(r = "2", control = "restart", timeout_ms = 0L)
  expect_identical(session$running_at(during[[1]])$execution_id, "cell-1")
  expect_null(session$running_at(during[[2]]))
  # Without that, Console takes new code only when the last cell has ended.
  session$tool(r = "3", timeout_ms = 0L)
  session$tool(r = "4", timeout_ms = 0L)
  expect_identical(session$running_at(during[[3]])$execution_id, "cell-3")
  expect_identical(session$running_at(during[[4]])$execution_id, "cell-4")
})

test_that("chat shows the code of each cell with its output and plots in order", {
  skip_if_not_installed("ellmer")
  skip_if_not_installed("shiny")
  display <- function(result) result@extra$display
  session <- journal_session(
    console_says("a <b>\n", fake_console_image(), "\033[31mc\033[0m\n"),
    console_still_running("partly\n"),
    console_says("\n[1] \"next\"\n[done]"),
    console_says("\n"),
    console_says("\n[idle]"),
    ellmer::ContentText("only one language at a time")
  )
  one <- display(session$tool(r = "x < 1"))
  expect_identical(one$title, "R in the sandbox")
  expect_true(one$open)
  expect_match(one$html, "<code class=\"language-r\">x &lt; 1</code>")
  expect_match(one$html, "a &lt;b&gt;.*data:image/png;base64,iVBOR.*<pre>c\n")
  expect_match(one$html, "Plot from the R code.", fixed = TRUE)

  slow <- display(session$tool(python = "slow()", timeout_ms = 0L))
  expect_identical(slow$title, "Python in the sandbox, still running")
  both <- display(session$tool(control = "interrupt", r = "'next'"))
  expect_identical(both$title, "Python and R in the sandbox")
  expect_match(both$html, "partly.*next")

  blank <- display(session$tool(control = "interrupt", r = "Sys.sleep(9)"))
  expect_match(blank$html, "No output.", fixed = TRUE)
  expect_no_match(blank$html, "<pre>\\s*</pre>")

  # Nothing ran: the reply itself, and chat's own view of a failed call.
  idle <- display(session$tool())
  expect_match(idle$text, "[idle]", fixed = TRUE)
  expect_null(display(session$tool(r = "1", sql = "2")))
  # One row for each call, or chat would fold the plots away.
  expect_identical(session$tool@annotations$grouping, "none")
})

test_that("the workbench journals what chat ran in Console, and nothing else changes", {
  skip_if_no_app()
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  skip_on_cran()
  console <- fake_console(function(arguments) {
    if (!is.null(arguments$python)) {
      return(console_still_running("started\n"))
    }
    if (!is.null(arguments$r)) {
      return(console_says("[1] 2\n", fake_console_image()))
    }
    console_says("ended\n")
  })
  local_fake_console(console)
  url <- local_scripted_provider(
    "send",
    list(r = "1 + 1"),
    more = list(
      list(python = "slow()", timeout_ms = 0L),
      list(timeout_ms = 0L)
    )
  )
  before <- elicitation_record(claim("One and one make two", "Ada"))
  folder <- withr::local_tempdir()
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(
        input,
        output,
        session,
        initial = before,
        agent_factory = function() fixture_console_agent(url, folder)
      )
    },
    {
      session$setInputs(author = "Ada")
      session$setInputs(inquiry_user_input = "Check the arithmetic")
      # The chat module answers on its own.
      deadline <- Sys.time() + 20
      ended <- function() {
        runs <- lapply(state$record()$analyses, `[[`, "execution")
        length(runs) == 2L && runs[[2]]$outcome == "finished"
      }
      while (!ended() && Sys.time() < deadline) {
        later::run_now(0.05)
        session$flushReact()
      }
      x <- state$record()
      runs <- lapply(x$analyses, `[[`, "execution")
      expect_identical(
        vapply(runs, `[[`, "", "language"),
        c("r", "python")
      )
      expect_identical(
        vapply(runs, `[[`, "", "outcome"),
        c("finished", "finished")
      )
      expect_identical(runs[[2]]$segments[[1]]$text, "started\nended\n")
      expect_identical(x$analyses[[1]]$source_prompt, "Check the arithmetic")
      expect_identical(x$revisions, before$revisions)
      expect_identical(proposal_basis_id(x), proposal_basis_id(before))
      expect_match(output$analyses$html, "Sandboxed", fixed = TRUE)
    }
  )
})

test_that("the real Console's cells are journaled as they ended", {
  skip_if(
    !identical(Sys.getenv("SUPPOSE_TEST_CONSOLE"), "true"),
    "Set SUPPOSE_TEST_CONSOLE=true to test the real Console"
  )
  skip_if_not_installed("mcp.console")
  session <- console_session(normalizePath(withr::local_tempdir()))
  withr::defer(session$close())
  run <- function(..., timeout_ms = 300000L) {
    journal_of(session$tool(..., timeout_ms = timeout_ms), 300)
  }
  x <- suppose_example()
  keep <- function(executions) {
    for (execution in executions) {
      x <<- keep_analysis(x, execution)
    }
    executions[[length(executions)]]
  }
  keep(run(r = "y <- 2; cat('one\n'); plot(1:3); y"))
  failed <- keep(run(python = "1 / 0"))
  expect_match(journal_text(failed), "ZeroDivisionError")
  query <- keep(run(sql = "select 40 + 2 as n"))
  expect_match(journal_text(query), "42")
  slow <- keep(run(
    r = "cat('a\n'); Sys.sleep(1); cat('b\n')",
    timeout_ms = 200L
  ))
  expect_identical(slow$outcome, "running")
  expect_identical(journal_text(keep(run())), "a\nb\n")
  run(r = "Sys.sleep(30)", timeout_ms = 200L)
  expect_identical(
    keep(run(control = "interrupt"))$outcome,
    "interrupted"
  )
  run(control = "restart")
  again <- keep(run(r = "exists('y')"))
  expect_match(journal_text(again), "FALSE")
  expect_identical(again$generation, 2L)
  expect_length(x$analyses, 6)
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  expect_equal(plain(read_record(path)), plain(x))
})
