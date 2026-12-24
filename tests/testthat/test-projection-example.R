test_that("the bundled comparison is genuine, and its parts belong together", {
  pilot <- suppose_projection_example()
  p <- pilot$projection
  expect_identical(p$provenance$engine, "projpred")
  expect_true(package_version(p$provenance$version) >= "3.1.0")
  expect_identical(pilot$world$provenance$engine, "brms")
  expect_match(pilot$world$source, "Synthetic")

  expect_identical(pilot$submodel$reference_model_id, pilot$world$id)
  expect_identical(pilot$submodel$projection_id, p$id)
  expect_identical(pilot$submodel$selected_terms, c("oven", "(1 | site)"))
  expect_true(world_comparable(pilot$world, pilot$submodel))
})

test_that("the bundled comparison shows why selecting is not explaining", {
  p <- suppose_projection_example()$projection
  # What the guide says about it.
  expect_equal(p$suggested_size, 2)
  expect_identical(p$concerns, character())
  expect_identical(
    p$correlated$pairs[[1]][c("first", "second")],
    list(first = "oven", second = "probe")
  )
  expect_gt(p$correlated$pairs[[1]]$value, 0.95)
  expect_equal(
    p$costs$predictors,
    list(oven = 40, flow = 5, probe = 2, site = 0)
  )
  expect_equal(fold_shares(p)[2], 1)
})

test_that("the bundled comparison can be plotted, decided on, and saved", {
  pilot <- suppose_projection_example()
  for (view in c("loss", "ranking", "cost")) {
    expect_no_error(ggplot2::ggplot_build(
      plot_projection(pilot$projection, view)
    ))
  }
  expect_no_error(ggplot2::ggplot_build(
    plot_model_world(pilot$world, comparison = pilot$submodel)
  ))
  x <- elicitation_record(claim("Do we need every sensor?", author = "Analyst"))
  x <- record_projection(
    record_model_world(x, pilot$world),
    pilot$projection,
    selected_size = 2,
    reason = "Flow does not improve the score.",
    author = "Analyst",
    reviewed = TRUE,
    submodel = pilot$submodel
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(x, path)
  expect_equal(read_record(path), x)
})
