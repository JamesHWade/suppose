# The panel with what chat offered. `id_of(title)` is the draft that a click names.
review_files <- function(record, drafts, code) {
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(record)
      forms <- shiny::reactiveVal(drafts)
      blocked <- shiny::reactiveVal(FALSE)
      asked <- shiny::reactiveVal(NULL)
      opened <- shiny::reactiveVal(NULL)
      panel <- artifact_server(
        "a",
        current,
        forms,
        function() {
          if (blocked()) abort_suppose("Chat is still answering.")
        },
        author = function() "Ada",
        followup = function(message) asked(message),
        open_attached = function(kind, id) opened(c(kind, id))
      )
      click <- function(action, id = forms()[[shown()]]$id) {
        do.call(
          session$setInputs,
          stats::setNames(list(id), paste0("a-", action))
        )
      }
      shown <- function() input[["a-file"]] %||% artifact_first(forms())
      choose <- function(form) session$setInputs(`a-file` = form)
      html <- function(id) output[[paste0("a-", id)]]$html
      text <- function(id) {
        out <- output[[paste0("a-", id)]]
        gsub("\\s+", " ", gsub("<[^>]+>", " ", out$html %||% out))
      }
    },
    {{ code }}
  )
}

test_that("a person sees what a file holds and adds it with its origin", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  ran <- list(session_id = "console_1", execution_id = "cell-1")
  x <- keep_analysis(
    question_record(),
    fixture_execution(
      code = "fit <- brm(yield ~ oven)",
      session_id = ran$session_id,
      execution_id = ran$execution_id
    )
  )
  workspace <- fixture_workspace(running_at = function(time) ran)
  world <- suppose_projection_example()$world
  path <- workspace_file(workspace, world)
  drafts <- offer_artifacts(x, workspace, c(model_world = path))
  review_files(x, drafts, {
    expect_match(text("about"), world$title, fixed = TRUE)
    expect_match(text("about"), world$scope, fixed = TRUE)
    expect_match(text("findings"), world$limitations[[1]], fixed = TRUE)
    expect_match(text("origin"), "Keep the curved model.", fixed = TRUE)
    expect_match(text("origin"), drafts[[1]]$values$sha256, fixed = TRUE)
    expect_match(text("origin"), "brm(yield ~ oven)", fixed = TRUE)
    expect_match(output[["a-plot"]]$alt, "median expected outcome")
    # Looking changes nothing.
    expect_identical(current(), x)
    expect_null(output[["a-kept"]])

    blocked(TRUE)
    click("add")
    expect_match(output[["a-status"]], "still answering")
    expect_identical(current(), x)
    expect_length(forms(), 1)

    blocked(FALSE)
    click("add")
    expect_match(output[["a-status"]], "Added to your record")
    expect_length(forms(), 0)
    expect_match(text("waiting"), "No file is waiting")
    saved <- current()
    expect_identical(saved$model_worlds[[1]], world)
    entry <- saved$artifacts[[1]]
    expect_identical(entry$attached_id, world$id)
    expect_identical(entry$analysis_id, saved$analyses[[1]]$id)
    expect_identical(entry$file$sha256, drafts[[1]]$values$sha256)
    expect_identical(entry$author, "Ada")
    expect_identical(saved$revisions, x$revisions)
    expect_length(saved$projection_choices, 0)

    expect_match(text("kept"), world$title, fixed = TRUE)
    expect_match(text("kept"), "brm(yield ~ oven)", fixed = TRUE)
    session$setInputs(`a-open` = world$id)
    expect_identical(opened(), c("model_world", world$id))

    path <- withr::local_tempfile(fileext = ".json")
    write_record(saved, path)
    expect_identical(read_record(path)$artifacts, saved$artifacts)
  })
})

test_that("declining or asking for a change leaves the record alone", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- question_record()
  workspace <- fixture_workspace()
  world <- suppose_model_example("linear")
  path <- workspace_file(workspace, world)
  drafts <- offer_artifacts(x, workspace, c(model_world = path))
  review_files(x, drafts, {
    expect_match(text("origin"), "did not see which code", fixed = TRUE)
    click("change")
    expect_match(asked(), world$title, fixed = TRUE)
    expect_match(asked(), "made.json", fixed = TRUE)
    expect_length(forms(), 1)
    click("decline")
    expect_length(forms(), 0)
    expect_match(output[["a-status"]], "unchanged")
    expect_identical(current(), x)
    # Chat offers something else, so what was said about the last file goes.
    forms(offer_artifacts(x, workspace, c(model_world = path)))
    session$flushReact()
    expect_identical(output[["a-status"]], "")
  })
})

test_that("a model and the comparison about it are added one after the other", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- question_record()
  workspace <- fixture_workspace()
  pilot <- suppose_projection_example()
  paths <- c(
    model_world = workspace_file(workspace, pilot$world, "world.json"),
    projection = workspace_file(workspace, pilot$projection, "sizes.json"),
    model_world = workspace_file(workspace, pilot$submodel, "small.json")
  )
  drafts <- offer_artifacts(x, workspace, paths)
  review_files(x, drafts, {
    expect_match(text("waiting"), "3 files are waiting")
    # The first of the three, although the last one was offered later.
    expect_match(text("about"), pilot$world$title, fixed = TRUE)
    expect_no_match(text("about"), pilot$submodel$title, fixed = TRUE)
    choose(artifact_form(paths[[2]]))
    expect_match(text("about"), "Comparison of submodels", fixed = TRUE)
    expect_match(text("findings"), "Selecting a predictor does not show")
    expect_match(text("decide"), "has to come first")
    expect_no_match(text("decide"), "Add to my record")
    # Even if the button were pressed.
    click("add")
    expect_match(output[["a-status"]], "has to come first")
    expect_identical(current(), x)

    choose(artifact_form(paths[[1]]))
    click("add")
    choose(artifact_form(paths[[2]]))
    expect_no_match(text("decide"), "changed after")
    click("add")
    expect_identical(current()$projections[[1]]$id, pilot$projection$id)
    # The comparison only: what to do about it is a decision of its own.
    expect_length(current()$projection_choices, 0)
    session$setInputs(`a-open` = pilot$projection$id)
    expect_identical(opened(), c("projection", pilot$projection$id))
    choose(artifact_form(paths[[3]]))
    click("add")
    expect_length(current()$model_worlds, 2)
    expect_length(current()$artifacts, 3)
    expect_length(forms(), 0)
  })
})

test_that("a file from before the record changed is looked at again", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- question_record()
  workspace <- fixture_workspace()
  path <- workspace_file(workspace, suppose_model_example("linear"))
  drafts <- offer_artifacts(x, workspace, c(model_world = path))
  review_files(x, drafts, {
    y <- record_revision(
      x,
      revise_claim(
        x$revisions[[1]]$claim,
        author = "Ada",
        reason = "Narrow it",
        wording = "Do we need the probe?"
      ),
      reason = "Narrow it"
    )
    current(y)
    session$flushReact()
    expect_match(text("decide"), "record changed after")
    expect_no_match(text("decide"), "Add to my record")
    click("add")
    expect_match(output[["a-status"]], "record changed after")
    expect_identical(current(), y)
    blocked(TRUE)
    click("confirm")
    expect_match(text("decide"), "record changed after")
    blocked(FALSE)
    click("confirm", NULL)
    click("confirm")
    expect_match(text("decide"), "Add to my record")
    click("add")
    expect_length(current()$artifacts, 1)
  })
})

test_that("adding one file settles only what it changes for the others", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- question_record()
  workspace <- fixture_workspace()
  world <- suppose_model_example("linear")
  same <- c(
    model_world = workspace_file(workspace, world, "one.json"),
    model_world = workspace_file(workspace, world, "again.json")
  )
  other <- workspace_file(
    workspace,
    suppose_model_example("curved"),
    "old.json"
  )
  # Offered before the record said what it says now.
  earlier <- offer_artifacts(
    elicitation_record(claim("Is it linear?", author = "Ada")),
    workspace,
    c(model_world = other)
  )
  review_files(x, c(earlier, offer_artifacts(x, workspace, same)), {
    choose(artifact_form(same[[1]]))
    click("add")
    expect_length(current()$model_worlds, 1)
    choose(artifact_form(same[[2]]))
    expect_match(text("decide"), "already holds this model snapshot")
    click("add")
    expect_length(current()$artifacts, 1)
    choose(artifact_form(other))
    expect_match(text("decide"), "record changed after")
  })
})

test_that("a person corrects a table of predictors before adding it", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- measured_record()
  workspace <- fixture_workspace()
  csv <- c(
    "observation_id,humidity,flow",
    paste0("R", 1:6, ",", 41:46, ",", 6:1)
  )
  path <- workspace_file(workspace, csv, "more.csv")
  about <- list(predictor_units = c("%", "L/min"), source = "Hygrometer log")
  s <- offer_session(x, workspace)
  s$offer(path, "predictors", table = about)
  other <- workspace_file(
    workspace,
    c("observation_id,wind", paste0("R", 1:6, ",", 1:6)),
    "wind.csv"
  )
  s$offer(
    other,
    "predictors",
    table = list(predictor_units = "m/s", source = "Weather station")
  )
  s$session$finish(s$id, "Offered.")
  review_files(x, s$published$drafts, {
    type <- function(field, value) {
      id <- paste0("a-", artifact_input(forms()[[shown()]], field))
      do.call(session$setInputs, stats::setNames(list(value), id))
    }
    expect_match(text("about"), "Table of predictors: humidity, flow")
    expect_match(text("about"), "nothing simulated or filled in")
    expect_match(html("about"), "Hygrometer log", fixed = TRUE)
    expect_match(text("about"), "R6 46 1", fixed = TRUE)
    # A table of predictors has no plot.
    expect_error(output[["a-plot"]], class = "shiny.silent.error")
    # A correction that cannot work is no choice.
    type("predictor_units", "%")
    expect_match(text("decide"), "one unit for each predictor")
    expect_no_match(text("decide"), "Add to my record")
    click("add")
    expect_identical(current(), x)
    type("predictor_units", "%, mL/min")
    # Another file has fields of its own, and what was typed here stays.
    choose(artifact_form(other))
    expect_match(html("about"), "m/s", fixed = TRUE)
    expect_no_match(html("about"), "mL/min", fixed = TRUE)
    choose(artifact_form(path))
    expect_match(html("about"), "mL/min", fixed = TRUE)
    click("add")
    p <- current()$predictors[[1]]
    expect_identical(unlist(p$units), c(humidity = "%", flow = "mL/min"))
    expect_identical(p$source, "Hygrometer log")
    expect_identical(p$author, "Ada")
    expect_identical(p$evidence_id, x$observations[[1]]$id)
    entry <- current()$artifacts[[1]]
    expect_identical(entry$attached_id, p$id)
    expect_true(entry$edited)
    expect_match(text("kept"), "Changed by hand")
    expect_no_match(html("kept"), "<button")

    path <- withr::local_tempfile(fileext = ".json")
    write_record(current(), path)
    back <- read_record(path)
    expect_identical(back$artifacts, current()$artifacts)
    # The same table is not offered to the record twice.
    again <- offer_session(back, workspace)
    expect_error(
      again$offer(
        file.path(workspace$folder, "more.csv"),
        "predictors",
        table = about
      ),
      "already holds this table of predictors"
    )
  })
})

test_that("a click counts only for the version that was on screen", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- question_record()
  workspace <- fixture_workspace()
  offer <- function(name) {
    path <- workspace_file(workspace, suppose_model_example(name))
    offer_artifacts(x, workspace, c(model_world = path))
  }
  first <- offer("linear")
  review_files(x, first, {
    text("decide")
    forms(offer("curved"))
    session$flushReact()
    click("add", first[[1]]$id)
    expect_match(output[["a-status"]], "new version")
    expect_identical(current(), x)
    click("add")
    expect_identical(
      current()$model_worlds[[1]]$id,
      suppose_model_example("curved")$id
    )
  })
})

test_that("a saved conversation keeps the files that wait", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  x <- question_record()
  workspace <- fixture_workspace()
  world <- suppose_model_example("ordinal")
  path <- workspace_file(workspace, world)
  drafts <- offer_artifacts(x, workspace, c(model_world = path))
  saved <- encode_inquiry_history(x, NULL, list(), forms = drafts)
  # The folder goes with the conversation that made it.
  unlink(file.path(workspace$working_dir, workspace$folder), recursive = TRUE)
  back <- decode_inquiry_history(saved)
  review_files(back$record, back$forms, {
    expect_match(text("about"), world$title, fixed = TRUE)
    click("add")
    expect_identical(current()$model_worlds[[1]]$id, world$id)
    expect_identical(current()$artifacts[[1]]$file$path, path)
  })
  changed <- sub(world$title, "Something else", saved, fixed = TRUE)
  expect_error(decode_inquiry_history(changed), class = "suppose_integrity")
})

test_that("in the workbench, a file goes from code to the record through a person", {
  skip_if_no_app()
  skip_if_no_deputy()
  skip_if_not_installed("ellmer")
  folder <- withr::local_tempdir()
  world <- suppose_model_example("curved")
  console <- fake_console(function(arguments) {
    results <- list.files(
      file.path(folder, ".suppose/console"),
      "^results-",
      full.names = TRUE
    )
    artifact_file(results, world, "world.json")
    console_says("saved\n")
  })
  local_fake_console(console)
  url <- local_scripted_provider(
    c("send", "stage_console_artifact"),
    list(r = "save_world()"),
    more = list(list(
      path = "<results>/world.json",
      artifact_kind = "model_world",
      source_quote = "Keep the curved model",
      reason = "It is the model we discussed"
    ))
  )
  before <- elicitation_record(claim("Heat helps, then hurts", "Ada"))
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
      session$setInputs(inquiry_user_input = "Keep the curved model")
      deadline <- Sys.time() + 20
      while (!length(state$forms()) && Sys.time() < deadline) {
        later::run_now(0.05)
        session$flushReact()
      }
      # Chat could offer the file, and no more than that.
      expect_length(state$record()$model_worlds, 0)
      expect_length(state$record()$artifacts, 0)
      expect_match(state$status(), "Nothing is added until you add it")
      d <- state$forms()[[1]]
      expect_identical(d$values$execution_id, "cell-1")
      expect_match(output[["artifact-origin"]]$html, "save_world()")
      # The next response knows what waits.
      state$assistant$begin("What is waiting?")
      waiting <- state$assistant$request$form_state$artifacts$values$waiting
      expect_identical(waiting[[1]]$title, world$title)
      expect_null(waiting[[1]]$text)
      state$assistant$cancel()
      session$setInputs(`artifact-add` = d$id)
      x <- state$record()
      expect_identical(x$model_worlds[[1]]$id, world$id)
      expect_identical(x$artifacts[[1]]$analysis_id, x$analyses[[1]]$id)
      expect_identical(x$artifacts[[1]]$author, "Ada")
      expect_identical(x$revisions, before$revisions)
      expect_length(state$forms(), 0)
    }
  )
})
