test_that('the walkthrough retains exact scenario reviews without changing the main claim', {
  skip_if_no_app()
  w <- suppose_model_example()
  original <- elicitation_record(claim('My existing inquiry', 'A'))
  current <- shiny::reactiveVal(original)
  shiny::testServer(
    model_world_server,
    args = list(current = current, guard = function() NULL, model = w),
    {
      session$setInputs(
        model = w$id,
        mounted = 1,
        scenario = 70,
        threshold = 60,
        realization = 3,
        comparison = 'none'
      )
      session$setInputs(
        claim = 'This extrapolation needs a check.',
        position = 'challenge',
        reason = 'Outside the fitting range.',
        challenge = 'Measure at 60 degC.',
        author = 'B'
      )
      session$setInputs(reviewed = TRUE)
      session$setInputs(retain = 1)
      expect_length(current()$model_implications, 1)
      expect_equal(current()$revisions, original$revisions)
      r <- current()$model_implications[[1]]
      expect_equal(r$scenario, 36)
      expect_equal(r$realization, 3)
      expect_match(status(), 'retained')
      session$setInputs(retain = 2)
      expect_length(current()$model_implications, 1)
      expect_match(status(), 'just retained')
    }
  )
})

test_that('a model review can start a fresh inquiry and cannot bypass the guard', {
  skip_if_no_app()
  w <- suppose_model_example()
  current <- shiny::reactiveVal(NULL)
  blocked <- FALSE
  shiny::testServer(
    model_world_server,
    args = list(
      current = current,
      guard = function() {
        if (blocked) abort_suppose('Pending review must be resolved.')
      },
      model = w
    ),
    {
      session$setInputs(
        model = w$id,
        mounted = 1,
        scenario = 30,
        threshold = 60,
        realization = 1,
        comparison = 'none',
        claim = 'A conditional prediction.',
        position = 'qualify',
        reason = 'Bound the scope.',
        challenge = 'Independent measurements.',
        author = 'B'
      )
      session$setInputs(reviewed = TRUE)
      session$setInputs(retain = 1)
      expect_s3_class(current(), 'suppose_record')
      expect_length(current()$model_implications, 1)
      before <- current()
      blocked <<- TRUE
      session$setInputs(
        claim = 'Another implication.',
        reviewed = TRUE,
        retain = 2
      )
      expect_equal(current(), before)
      expect_match(status(), 'Pending review')
    }
  )
})

test_that('scenario slider marks fitted range and extrapolation without altering value output', {
  skip_if_not_installed('shiny')
  html_in <- as.character(world_range_input(
    'world-scenario',
    'temperature (degC)',
    min = 20,
    max = 70,
    value = 30,
    values = seq(20, 70, by = 10),
    training_range = c(20, 40)
  ))
  expect_match(html_in, 'data-range-min="20"', fixed = TRUE)
  expect_match(html_in, 'data-range-max="40"', fixed = TRUE)
  expect_match(html_in, 'Fitted: 20\u201340', fixed = TRUE)
  expect_match(
    html_in,
    'id="world-scenario-value" for="world-scenario">30<',
    fixed = TRUE
  )
  expect_no_match(html_in, 'is-extrapolating', fixed = TRUE)

  html_out <- as.character(world_range_input(
    'world-scenario',
    'temperature (degC)',
    min = 20,
    max = 70,
    value = 70,
    values = seq(20, 70, by = 10),
    training_range = c(20, 40)
  ))
  expect_match(html_out, 'is-extrapolating', fixed = TRUE)
  expect_match(html_out, '>70</output>', fixed = TRUE)
  expect_match(html_out, 'Extrapolation', fixed = TRUE)

  # High-precision discrete values keep full precision and never false-extrapolate
  vals <- c(0.05001, 0.25003, 0.94999)
  html_prec <- as.character(world_range_input(
    'world-prec',
    'share',
    min = min(vals),
    max = max(vals),
    value = vals[1],
    values = vals,
    training_range = c(0.05001, 0.94999)
  ))
  expect_match(html_prec, '0.05001', fixed = TRUE)
  expect_no_match(html_prec, 'is-extrapolating', fixed = TRUE)
})

test_that('world model choices group user models separately from bundled examples', {
  pilot <- suppose_projection_example()$world
  linear <- suppose_model_example('linear')
  worlds <- stats::setNames(list(pilot, linear), c(pilot$id, linear$id))
  grouped <- world_model_choices(worlds, example_ids = linear$id)
  expect_named(grouped, c('In your record', 'Bundled examples'))
  expect_identical(unname(grouped[['In your record']]), pilot$id)
  expect_identical(unname(grouped[['Bundled examples']]), linear$id)
})
