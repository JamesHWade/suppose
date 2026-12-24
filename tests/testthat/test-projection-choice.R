# A record that holds a model and a comparison of its submodels, and a submodel
# with a term that the search left for later.
decision_fixture <- function() {
  fit <- yield_fit()
  world <- yield_world(fit)
  comparison <- quick_comparison(
    fit,
    world,
    c("heat", "flow", "probe"),
    predictor_costs = c(heat = 40, flow = 5, probe = 2),
    cost_units = "USD"
  )
  mock_projpred(predict = some_predictions())
  x <- elicitation_record(claim(
    "Heat raises yield.",
    author = "Engineer",
    target = "Yield",
    scope = "Pilot runs"
  ))
  list(
    fit = fit,
    world = world,
    comparison = comparison,
    record = record_model_world(x, world),
    heat = project_submodel(fit, world, comparison, size = 1),
    probe = project_submodel(fit, world, comparison, terms = "probe")
  )
}

decide <- function(
  f,
  selected_size,
  submodel = NULL,
  x = f$record,
  reason = "It costs less.",
  author = "Engineer",
  reviewed = TRUE
) {
  record_projection(
    x,
    f$comparison,
    selected_size,
    reason,
    author,
    reviewed,
    submodel
  )
}

test_that("each decision is added, and nothing recorded before it changes", {
  skip_if_not_installed("brms")
  f <- decision_fixture()
  undecided <- record_projection(f$record, f$comparison)
  expect_null(undecided$projection_choices)

  first <- decide(f, 1, f$heat)
  expect_equal(first$schema_version, 18)
  expect_length(first$projections, 1)
  expect_identical(first$model_worlds, list(f$world, f$heat))
  expect_identical(first$revisions, f$record$revisions)
  second <- decide(f, "keep_reference", x = first, reason = "Sites differ.")
  third <- decide(f, 1, f$probe, x = second)
  expect_identical(third$projection_choices[1:2], second$projection_choices)
  expect_identical(third$projections, first$projections)
  expect_identical(third$model_worlds, list(f$world, f$heat, f$probe))

  choices <- third$projection_choices
  expect_identical(
    lapply(choices, `[[`, "choice"),
    list("submodel", "keep_reference", "submodel")
  )
  expect_identical(
    lapply(choices, `[[`, "selected_terms"),
    list("heat", NULL, "probe")
  )
  expect_identical(
    lapply(choices, `[[`, "submodel_id"),
    list(f$heat$id, NULL, f$probe$id)
  )

  path <- withr::local_tempfile(fileext = ".json")
  write_record(third, path)
  expect_equal(read_record(path)$projection_choices, choices)
})

test_that("choosing no predictors survives a trip through a file", {
  skip_if_not_installed("brms")
  f <- decision_fixture()
  x <- decide(f, 0)
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  back <- read_record(path)
  expect_identical(back$projection_choices[[1]]$selected_terms, character())
  expect_equal(
    decide(f, 0, x = back)$projection_choices[1],
    x$projection_choices
  )
})

test_that("a decision must be a person's own, reviewed, and about these submodels", {
  skip_if_not_installed("brms")
  f <- decision_fixture()
  other <- f
  other$comparison <- quick_comparison(
    f$fit,
    f$world,
    c("flow", "heat", "probe")
  )
  expect_snapshot(error = TRUE, {
    record_projection(f$record, f$comparison, reason = "It costs less.")
    record_projection(f$record, f$comparison, submodel = f$heat)
    decide(f, 1, reviewed = FALSE)
    decide(f, 1, reason = NULL)
    decide(f, 1, author = "")
    decide(f, 3)
    decide(f, 4)
    decide(f, "size 1")
    decide(f, 2, f$heat)
    decide(f, 1, f$world)
    decide(other, 1, f$heat)
  })
  # The snapshot that was compared can stay beside the decision to keep the model.
  kept <- decide(f, "keep_reference", f$heat)
  expect_identical(kept$projection_choices[[1]]$submodel_id, f$heat$id)
})

test_that("a decision that no longer fits its record is refused", {
  skip_if_not_installed("brms")
  f <- decision_fixture()
  x <- decide(f, 1, f$heat)
  with_choice <- function(...) {
    choice <- unclass(x$projection_choices[[1]])
    choice$id <- NULL
    y <- x
    y$projection_choices <- list(seal(
      utils::modifyList(choice, list(...)),
      "suppose_projection_choice"
    ))
    y
  }
  expect_no_error(validate_record(with_choice(reason = "Another reason.")))
  for (change in list(
    list(choice = "suggested"),
    list(choice = "keep_reference"),
    list(selected_size = 2L),
    list(selected_size = 3L, submodel_id = NULL),
    list(selected_terms = "flow"),
    list(submodel_id = NULL, selected_terms = "probe"),
    list(submodel_id = f$world$id),
    list(submodel_id = f$probe$id),
    list(projection_id = "missing"),
    list(reference_model_id = f$heat$id),
    list(author = ""),
    list(reviewed = FALSE)
  )) {
    expect_error(
      validate_record(do.call(with_choice, change)),
      class = "suppose_error",
      label = deparse1(change)
    )
  }

  y <- x
  y$projection_choices[[1]]$reason <- "Edited."
  expect_error(validate_record(y), class = "suppose_integrity")
  y <- x
  y$projection_choices <- rep(y$projection_choices, 2)
  expect_error(validate_record(y), "Duplicate decisions")
  y <- x
  y$projections <- NULL
  expect_error(validate_record(y), "not in the record")
  y <- x
  y$model_worlds <- y$model_worlds[1]
  expect_error(validate_record(y), class = "suppose_reference")
})

test_that("summaries keep a suggestion apart from a decision", {
  skip_if_not_installed("brms")
  f <- decision_fixture()
  undecided <- record_projection(f$record, f$comparison)
  local_mocked_bindings(now_utc = function() "2026-12-23T00:00:00Z")
  x <- decide(f, 1, f$heat)
  x <- decide(f, "keep_reference", x = x, reason = "Sites differ.")
  x <- decide(f, 1, f$probe, x = x)
  printed <- function(x) {
    lines <- cli::cli_fmt(print(x))
    at <- grep("Comparisons of submodels", lines)
    lines[at:(grep("Current interpretation", lines) - 1)]
  }
  expect_snapshot({
    writeLines(printed(undecided))
    writeLines(printed(x))
  })

  summary <- record_summary(x)
  expect_length(summary$projection_choices, 3)
  expect_identical(summary$projection_choices[[3]]$selected_terms, "probe")
  expect_identical(summary$model_worlds[[3]]$selected_terms, "probe")
  expect_identical(summary$model_worlds[[3]]$reference_model_id, f$world$id)

  item <- projection_inventory(x)[[1]]
  expect_equal(item$suggested_size, 1)
  expect_identical(
    vapply(item$decisions, `[[`, logical(1), "scored"),
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(
    lapply(item$sizes, `[[`, "total_cost"),
    list(0, 40, 45, 47)
  )
  expect_length(projection_inventory(undecided)[[1]]$decisions, 0)
})

test_that("chat and the host see comparisons, and who decided what", {
  skip_if_not_installed("brms")
  f <- decision_fixture()
  undecided <- record_projection(f$record, f$comparison)
  x <- decide(f, "keep_reference", x = undecided)
  x <- decide(f, 1, f$probe, x = x)
  store <- host_store(withr::local_tempdir())
  key <- host_key("ada", "yield", "c-1", "tab-1", NULL)
  host_record_write(store, key, "r-yield", undecided)
  host_open_record(store, key, "r-yield")
  doc <- host_state(store, key)
  expect_identical(doc$retained$projections, 1L)
  expect_identical(doc$retained$projections_decided, 0L)
  expect_false(identical(
    doc$last_decision$what,
    "decided between a model and its submodels"
  ))

  host_record_write(store, key, "r-yield", x)
  doc <- host_state(store, key)
  expect_identical(doc$retained$projections_decided, 1L)
  expect_identical(
    doc$last_decision[c("what", "outcome", "by")],
    list(
      what = "decided between a model and its submodels",
      outcome = "submodel",
      by = "Engineer"
    )
  )
  items <- host_read_inquiry(store, key, "projections", page_chars = 1e6)$items
  expect_identical(items[[1]]$decisions[[2]]$selected_terms, "probe")

  s <- new_proposal_session(function() x, general = TRUE)
  s$begin("Review the current record")
  context <- inquiry_context_summary(s$request)
  expect_equal(context$retained_counts[["projections"]], 1)
  expect_equal(context$retained_counts[["projection_choices"]], 2)
  expect_length(context$latest_projections[[1]]$decisions, 2)
  expect_match(context$methods, "rule of thumb", all = FALSE)
})
