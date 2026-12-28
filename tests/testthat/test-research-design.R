test_that("BED links exact scores to retained models without changing scientific evidence", {
  f <- research_design_fixture()
  d <- research_design_test_preview(f)
  expect_s3_class(d, "suppose_research_design")
  expect_identical(d$recommended, "replicated")
  expect_equal(d$candidates[[5]]$eligible, FALSE)
  expect_equal(d$candidates[[5]]$outside_observed_range, TRUE)
  expect_gt(d$candidates[[4]]$benefit, d$candidates[[3]]$benefit)
  expect_identical(
    d$model_checks,
    lapply(f$record$regressions[[1]]$result$fits[[2]]$checks, function(c) {
      c[setdiff(names(c), "replicated")]
    })
  )
  x <- record_research_design(
    f$record,
    d,
    "replicated",
    "Reviewer",
    "Learn the fixed-time contrast; energy remains unresolved",
    TRUE
  )
  expect_identical(x$regressions, f$record$regressions)
  expect_identical(x$observations, f$record$observations)
  expect_length(x$commitments, 0)
  expect_length(x$research_designs, 1)
  path <- tempfile(fileext = ".json")
  write_record(x, path)
  expect_identical(json_data(read_record(path)), json_data(x))
  expect_s3_class(
    read_record(path)$research_designs[[1]]$design,
    "suppose_research_design"
  )
})

test_that("costs, feasibility and budgets allow no experiment", {
  f <- research_design_fixture()
  d <- research_design_test_preview(f, max_units = 1)
  expect_equal(d$candidates[[4]]$eligible, FALSE)
  f$candidates$cost <- 1e6
  d <- research_design_test_preview(f)
  expect_length(d$recommended, 0)
  expect_match(d$no_design_reason, "positive net")
  x <- record_research_design(
    f$record,
    d,
    "none",
    "Reviewer",
    "No experiment justifies its assumed cost",
    TRUE
  )
  path <- tempfile(fileext = ".json")
  write_record(x, path)
  expect_identical(json_data(read_record(path)), json_data(x))
})

test_that("decision preferences change value without being mistaken for data", {
  f <- research_design_fixture()
  estimate <- research_design_test_preview(f)
  decide <- research_design_test_preview(
    f,
    purpose = "decide",
    threshold = estimate$current$contrast_mean,
    preference = "Synthetic utility: indifferent at this stated outcome-equivalent penalty, no claim about energy"
  )
  far <- research_design_test_preview(
    f,
    purpose = "decide",
    threshold = 1000,
    preference = "Synthetic expensive second protocol"
  )
  expect_gt(decide$current_loss, far$current_loss)
  expect_gt(decide$candidates[[4]]$benefit, far$candidates[[4]]$benefit)
  expect_match(decide$loss_units, "equivalent utility")
  expect_match(estimate$loss_units, "squared")
  expect_identical(decide$fit_id, estimate$fit_id)
})

test_that("reviews reject stale, missing, ineligible and malformed inputs", {
  f <- research_design_fixture()
  d <- research_design_test_preview(f)
  expect_snapshot(
    error = TRUE,
    research_design_test_preview(f, purpose = "decide")
  )
  expect_snapshot(
    error = TRUE,
    record_research_design(f$record, d, "low", "Reviewer", "Reason")
  )
  expect_snapshot(
    error = TRUE,
    record_research_design(
      f$record,
      d,
      "unavailable",
      "Reviewer",
      "Reason",
      TRUE
    )
  )
  retained <- record_research_design(
    f$record,
    d,
    "none",
    "Reviewer",
    "Pause",
    TRUE
  )
  expect_snapshot(
    error = TRUE,
    record_research_design(retained, d, "low", "Reviewer", "Reason", TRUE)
  )
  f$candidates$repeats[1] <- 1.5
  expect_snapshot(error = TRUE, research_design_test_preview(f))
  f$candidates$repeats[1] <- 1
  f$candidates$temperature[1] <- NA_real_
  expect_snapshot(error = TRUE, research_design_test_preview(f))
})

test_that("bed_normal_contrast matches matrix precision updates and Student-t quadrature", {
  mu <- c(54, 4, 15)
  v <- matrix(
    c(0.12, -0.02, 0.01, -0.02, 0.08, -0.015, 0.01, -0.015, 0.09),
    3,
    3
  )
  shape <- 8
  rate <- 40
  c_vec <- c(0, 2, 0)
  candidates <- rbind(c(1, -1, 0.5), c(1, 1, -0.5))
  repeats <- c(1, 6)
  threshold <- 7.5
  out <- bed_normal_contrast(
    mu,
    v,
    shape,
    rate,
    candidates,
    c_vec,
    repeats,
    threshold
  )

  # Direct matrix precision update check for variance_gain
  v_inv <- solve(v)
  v_c <- drop(t(c_vec) %*% v %*% c_vec)
  expected_var <- rate / (shape - 1)
  expect_equal(out$current$contrast_mean, sum(c_vec * mu))
  expect_equal(out$current$contrast_variance, expected_var * v_c)
  for (i in seq_along(repeats)) {
    x_i <- candidates[i, ]
    v_new <- solve(v_inv + repeats[i] * tcrossprod(x_i))
    dv <- v_c - drop(t(c_vec) %*% v_new %*% c_vec)
    expect_equal(
      out$scores$variance_gain[i],
      expected_var * dv,
      tolerance = 1e-12
    )

    # Independent 1D Student-t quadrature for EVSI
    s_info <- sqrt(dv * rate / shape)
    evsi_quad <- stats::integrate(
      function(z) {
        pmax(0, sum(c_vec * mu) + s_info * z - threshold) *
          stats::dt(z, 2 * shape)
      },
      lower = -Inf,
      upper = Inf,
      rel.tol = 1e-12
    )$value -
      max(0, sum(c_vec * mu) - threshold)
    expect_equal(out$scores$decision_gain[i], evsi_quad, tolerance = 1e-10)
  }
})

test_that("student_t_eol and bed_normal_contrast guard edge cases and invalid inputs", {
  expect_error(student_t_eol(0, 1, 1), "greater than one")
  expect_error(student_t_eol(1, 1, 0.5), "greater than one")
  expect_identical(student_t_eol(NA_real_, 1, 5), 0)
  expect_equal(
    student_t_eol(0.5, 2, Inf),
    2 * (stats::dnorm(0.25) - 0.25 * stats::pnorm(0.25, lower.tail = FALSE)),
    tolerance = 1e-12
  )
  # Large-u shifted fallback accuracy
  exact_big <- stats::integrate(
    function(x) x * stats::dt(10000 + x, 5),
    lower = 0,
    upper = Inf,
    rel.tol = 1e-12
  )$value
  expect_equal(student_t_eol(10000, 1, 5), exact_big, tolerance = 1e-6)

  v_bad_sym <- matrix(c(1, 0.5, 0, 1), 2, 2)
  v_indef <- matrix(c(1, 2, 2, 1), 2, 2)
  expect_error(
    bed_normal_contrast(
      c(0, 0),
      v_bad_sym,
      3,
      2,
      matrix(c(1, 1), 1, 2),
      c(0, 1),
      1L
    ),
    "symmetric"
  )
  expect_error(
    bed_normal_contrast(
      c(0, 0),
      v_indef,
      3,
      2,
      matrix(c(1, 1), 1, 2),
      c(0, 1),
      1L
    ),
    "positive semi-definite"
  )
  expect_error(
    bed_normal_contrast(
      c(0, 0),
      matrix(TRUE, 2, 2),
      3,
      2,
      matrix(c(1, 1), 1, 2),
      c(0, 1),
      1L
    ),
    "numeric"
  )
  # Extreme scale avoids Inf / Inf = NaN
  huge <- bed_normal_contrast(
    c(0, 0),
    diag(2) * 1e200,
    shape = 3,
    rate = 2,
    candidates = matrix(c(1, 1), 1, 2),
    contrast = c(0, 1),
    repeats = 1L,
    threshold = 0
  )
  expect_true(all(is.finite(huge$scores$variance_gain)))
  expect_true(all(is.finite(huge$scores$decision_gain)))
})

test_that("a feasibility stop, a budget stop and a cost stop have different causes", {
  f <- research_design_fixture()
  f$candidates$feasible <- FALSE
  blocked <- research_design_test_preview(f)
  f$candidates$feasible <- TRUE
  f$candidates$repeats <- 6
  over <- research_design_test_preview(f, max_units = 5)
  f$candidates$cost <- 1e6
  costly <- research_design_test_preview(f, max_units = 6)
  expect_match(blocked$no_design_reason, "feasible")
  expect_match(over$no_design_reason, "budget")
  expect_match(costly$no_design_reason, "positive net")
  for (d in list(blocked, over, costly)) {
    expect_length(d$recommended, 0)
    x <- record_research_design(f$record, d, "none", "A", "Wait", TRUE)
    path <- withr::local_tempfile(fileext = ".json")
    write_record(x, path)
    saved <- read_record(path)$research_designs[[1]]
    expect_identical(saved$choice, "none")
    expect_identical(saved$design$no_design_reason, d$no_design_reason)
    expect_identical(
      json_data(saved$design$candidates),
      json_data(d$candidates)
    )
  }
  f$regression_id <- "unavailable"
  expect_condition(
    research_design_test_preview(f),
    class = "suppose_incomplete"
  )
})
