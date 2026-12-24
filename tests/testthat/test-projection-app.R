pilot_record <- function(submodel = TRUE, projection = TRUE) {
  pilot <- suppose_projection_example()
  x <- elicitation_record(claim("Do we need every sensor?", author = "Ada"))
  x <- record_model_world(x, pilot$world)
  if (projection) {
    x <- record_projection(x, pilot$projection)
  }
  if (submodel) {
    x <- record_model_world(x, pilot$submodel)
  }
  x
}

# The same snapshot, as if someone had asked for the probe and not the oven.
probe_submodel <- function() {
  w <- unclass(suppose_projection_example()$submodel)
  w$id <- w$type <- NULL
  w$selected_terms <- c("probe", "(1 | site)")
  w$formula <- "yield ~ probe + (1 | site)"
  seal(w, "suppose_model_world")
}

review <- function(record, code) {
  shiny::testServer(
    function(input, output, session) {
      current <- shiny::reactiveVal(record)
      blocked <- shiny::reactiveVal(FALSE)
      name <- shiny::reactiveVal("Ada")
      opened <- shiny::reactiveVal(NULL)
      panel <- projection_server(
        "p",
        current,
        function() {
          if (blocked()) abort_suppose("Chat is still answering.")
        },
        author = function() name(),
        open_worlds = function(model, comparison) opened(c(model, comparison))
      )
      type <- function(...) {
        values <- list(...)
        names(values) <- paste0("p-", names(values))
        do.call(session$setInputs, values)
      }
      text <- function(id) {
        out <- output[[paste0("p-", id)]]
        gsub("<[^>]+>", " ", if (is.list(out)) out$html else out)
      }
    },
    {{ code }}
  )
}

test_that("each possible decision says what it gives up and what it leaves open", {
  x <- pilot_record()
  p <- x$projections[[1]]
  x <- record_model_world(x, probe_submodel())
  options <- projection_options(x, p)
  expect_named(
    options,
    c("keep_reference", paste0("size_", 0:3), probe_submodel()$id)
  )
  expect_identical(options$size_2$submodel, x$model_worlds[[2]])
  expect_null(options$size_1$submodel)
  expect_snapshot({
    for (option in options) {
      writeLines(c(option$label, projection_option_lines(p, option), ""))
    }
    writeLines(projection_diagnostic_lines(p))
  })
})

test_that("a comparison without costs or fold refits reads well too", {
  skip_if_not_installed("brms")
  fit <- yield_fit()
  world <- yield_world(fit)
  mock_projpred(
    suggested = NA,
    high_k = 3L,
    diagnostics = list(max_rhat = 1.2, min_bulk_ess = 40, divergences = 7L)
  )
  p <- compare_submodels(fit, world, "loo")
  x <- record_projection(
    record_model_world(
      elicitation_record(claim("Heat raises yield.", author = "Ada")),
      world
    ),
    p
  )
  expect_snapshot({
    writeLines(projection_diagnostic_lines(p))
    writeLines(projection_suggestion_text(p))
    writeLines(projection_option_lines(p, projection_options(x, p)$size_1))
  })
  review(x, {
    expect_no_match(text("body"), "What it costs")
    type(view = "cost")
    expect_match(text("caption"), "predict worse")
    expect_match(text("about"), "7 divergent transitions")
    expect_match(text("sizes"), "suggests no size")
    expect_no_match(text("sizes"), "total cost")
  })
})

test_that("a person decides in the drawer, and nobody decides for them", {
  x <- pilot_record()
  review(x, {
    expect_match(output[["p-body"]]$html, "Choose\u2026")
    expect_match(text("body"), "What it costs")
    expect_match(text("about"), "12 folds")
    expect_match(text("sizes"), "oven and probe move together")
    expect_match(text("sizes"), "rule of thumb")
    type(decision = "", reason = "", view = "loss")
    type(keep = 1)
    expect_match(text("status"), "Choose what you decide")
    type(decision = "size_2")
    expect_match(text("meaning"), "probe costs 2 instead of 40")
    type(keep = 2)
    expect_match(text("status"), "Say why")
    type(reason = "Flow does not improve the score.")
    type(keep = 3)
    expect_match(text("status"), "tick the box")
    expect_null(current()$projection_choices)

    type(reviewed = TRUE, keep = 4)
    choice <- current()$projection_choices[[1]]
    expect_equal(choice$selected_size, 2)
    expect_identical(choice$submodel_id, x$model_worlds[[2]]$id)
    expect_identical(choice$author, "Ada")
    expect_match(text("status"), "Decision kept")
    expect_match(text("kept"), "Ada chose size 2")
    expect_identical(current()$revisions, x$revisions)
    # A second click does not keep it twice.
    type(keep = 5)
    expect_length(current()$projection_choices, 1)

    type(reviewed = FALSE, decision = "keep_reference", reason = "New sites.")
    type(reviewed = TRUE, keep = 6)
    expect_identical(
      lapply(current()$projection_choices, `[[`, "choice"),
      list("submodel", "keep_reference")
    )
  })
})

test_that("a decision needs a review of what it now says", {
  review(pilot_record(), {
    type(decision = "size_1", reason = "It is simple.", reviewed = TRUE)
    # The browser may still show a tick that the server has withdrawn.
    type(decision = "size_0", keep = 1)
    expect_match(text("status"), "tick the box")
    type(reviewed = FALSE)
    type(reviewed = TRUE)
    name("Grace")
    type(keep = 2)
    expect_match(text("status"), "tick the box")
    type(reviewed = FALSE)
    type(reviewed = TRUE)
    blocked(TRUE)
    type(keep = 3)
    expect_match(text("status"), "Chat is still answering")
    expect_null(current()$projection_choices)
    blocked(FALSE)
    type(keep = 4)
    expect_identical(current()$projection_choices[[1]]$author, "Grace")
    expect_null(current()$projection_choices[[1]]$submodel_id)
  })
})

test_that("a cheaper stand-in can be chosen once its snapshot is in the record", {
  probe <- probe_submodel()
  review(record_model_world(pilot_record(), probe), {
    type(decision = probe$id, reason = "The probe costs $2.")
    expect_match(text("meaning"), "did not score")
    expect_match(text("meaning"), "costs 2 instead of 47")
    type(reviewed = TRUE, keep = 1)
    expect_identical(
      current()$projection_choices[[1]]$selected_terms,
      c("probe", "(1 | site)")
    )
    expect_match(text("kept"), "which the comparison did not score")
  })
})

test_that("one click compares a submodel with its reference model", {
  x <- pilot_record()
  ids <- vapply(x$model_worlds, `[[`, character(1), "id")
  review(x, {
    expect_match(output[["p-worlds"]]$html, ids[2])
    type(compare = "something else")
    expect_null(opened())
    type(compare = ids[2])
    expect_identical(opened(), ids)
  })
  review(pilot_record(submodel = FALSE), {
    expect_match(text("worlds"), "project_submodel()", fixed = TRUE)
  })
})

test_that("a record without a comparison says how to make one", {
  review(pilot_record(projection = FALSE), {
    expect_match(text("body"), "compare_submodels()", fixed = TRUE)
    current(NULL)
    session$flushReact()
    expect_match(text("body"), "compare_submodels()", fixed = TRUE)
    current(pilot_record())
    session$flushReact()
    expect_match(text("body"), "What do you decide?")
  })
})

test_that("Model worlds opens on the models it is asked for, and keeps what was typed", {
  skip_if_no_app()
  x <- pilot_record()
  ids <- vapply(x$model_worlds, `[[`, character(1), "id")
  linear <- suppose_model_example("linear")
  chosen <- function(html) {
    found <- regmatches(
      html,
      gregexpr('<option value="[^"]*" selected', html)
    )[[1]]
    gsub('^<option value="|" selected$', "", found)
  }
  shiny::testServer(
    model_world_server,
    args = list(
      current = shiny::reactiveVal(x),
      guard = function() NULL,
      model = linear
    ),
    {
      controller <- session$getReturned()
      # It opens on the first model when nobody asks.
      expect_identical(chosen(as.character(controller$ui()))[1], linear$id)
      asked <- list(model = ids[1], comparison = ids[2])
      expect_identical(chosen(as.character(controller$ui(asked))), ids)

      session$setInputs(
        model = linear$id,
        mounted = 1,
        scenario = 70,
        threshold = 60,
        realization = 3,
        comparison = "none",
        claim = "My own wording"
      )
      html <- as.character(controller$ui(asked))
      expect_identical(chosen(html), ids)
      expect_match(html, "My own wording")
      # A setting of one model means nothing to another.
      expect_match(html, 'type="number"[^>]*value="50"')
      session$setInputs(model = ids[1], comparison = ids[2], mounted = 2)
      session$setInputs(scenario = 180, threshold = 50, realization = 1)
      expect_identical(comparison()$id, ids[2])
    }
  )
})

# The same comparison, made a second time.
second_projection <- function() {
  p <- unclass(suppose_projection_example()$projection)
  p$id <- p$type <- NULL
  p$limitations <- c(p$limitations, "Made a second time.")
  seal(p, "suppose_projection")
}

test_that("the panel opens on the comparison it is asked for", {
  x <- pilot_record()
  other <- second_projection()
  ids <- c(x$projections[[1]]$id, other$id)
  selected <- function(id) sprintf('value="%s" selected', id)
  updated <- NULL
  local_mocked_bindings(
    updateSelectInput = function(session, inputId, ...) {
      if (inputId == "comparison") updated <<- list(...)$selected
    },
    .package = "shiny"
  )
  review(record_projection(x, other), {
    # Before the panel was ever open, it is drawn with the right one.
    panel$open(ids[1])
    session$flushReact()
    expect_match(output[["p-body"]]$html, selected(ids[1]))
    # Later, the controls are in the browser already.
    panel$open(ids[2])
    expect_identical(updated, ids[2])
    # A record that changed since then shows its latest comparison.
    panel$open(ids[1])
    current(x)
    session$flushReact()
    current(record_projection(x, other))
    session$flushReact()
    expect_match(output[["p-body"]]$html, selected(ids[2]))
  })
})

test_that("a comparison from the sandbox opens, and not a later one", {
  skip_if_no_app()
  x <- pilot_record()
  first <- x$projections[[1]]$id
  x <- record_artifact(
    record_projection(x, second_projection()),
    list(
      kind = "projection",
      path = "comparison.json",
      bytes = 10,
      sha256 = strrep("a", 64)
    ),
    first,
    "Keep the comparison.",
    "It is the one that you asked for.",
    "Ada"
  )
  updated <- NULL
  local_mocked_bindings(
    updateSelectInput = function(session, inputId, ...) {
      if (inputId == "comparison") updated <<- list(...)$selected
    },
    .package = "shiny"
  )
  shiny::testServer(
    function(input, output, session) inquiry_server(input, output, session, x),
    {
      session$setInputs(`artifact-open` = first)
      expect_identical(updated, first)
    }
  )
})

test_that("the workbench opens the panel and its comparison", {
  skip_if_no_app()
  x <- pilot_record()
  ids <- vapply(x$model_worlds, `[[`, character(1), "id")
  shown <- NULL
  local_mocked_bindings(
    showModal = function(ui, session) shown <<- as.character(ui),
    .package = "shiny"
  )
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, x)
    },
    {
      session$setInputs(author = "Ada")
      session$setInputs(`projection-compare` = ids[2])
      expect_match(shown, "The world implied by a model")
      expect_match(shown, sprintf('value="%s" selected', ids[1]))
      expect_match(shown, sprintf('value="%s" selected', ids[2]))
      session$setInputs(
        `projection-decision` = "keep_reference",
        `projection-reason` = "New sites may differ."
      )
      session$setInputs(`projection-reviewed` = TRUE)
      session$setInputs(`projection-keep` = 1)
      expect_identical(
        state$record()$projection_choices[[1]]$author,
        "Ada"
      )
    }
  )
})
