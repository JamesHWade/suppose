test_that("a fitted belief recovers the Beta distribution behind the answers", {
  shapes <- list(c(8, 32), c(1, 1), c(2.7, 0.6), c(0.4, 12), c(3000, 9000))
  for (shape in shapes) {
    for (probabilities in list(c(0.05, 0.95), c(0.1, 0.4, 0.5, 0.9))) {
      fit <- rate_prior(
        adoption_claim(),
        beta_judgment(shape[1], shape[2], probabilities = probabilities)
      )
      expect_equal(
        c(fit$offers[[1]]$alpha, fit$offers[[1]]$beta),
        shape,
        tolerance = 1e-4
      )
      expect_true(fit$fit_ok)
    }
  }
})

test_that("answers no Beta distribution can match report how far off it is", {
  j <- rate_judgment(
    "Migration at $5,000",
    values = c(0.10, 0.12, 0.80),
    probabilities = c(0.05, 0.50, 0.95),
    author = "Product lead",
    answer = "Probably 12%, but it might take off."
  )
  p <- rate_prior(adoption_claim(), j)
  fit <- p$offers[[1]]
  expect_false(p$fit_ok)
  expect_equal(p$max_error, max(abs(fit$implied - c(0.10, 0.12, 0.80))))
  expect_equal(
    fit$implied,
    stats::qbeta(c(0.05, 0.50, 0.95), fit$alpha, fit$beta)
  )
  # No nearby distribution does better.
  loss <- function(a, b) {
    sum((stats::qbeta(j$probabilities, a, b) - j$values)^2)
  }
  best <- loss(fit$alpha, fit$beta)
  for (step in c(0.98, 1.02)) {
    expect_gt(loss(fit$alpha * step, fit$beta), best)
    expect_gt(loss(fit$alpha, fit$beta * step), best)
  }
  # A belief with its peak at zero is pointed out.
  expect_match(p$notes, "close to 0%")
})

test_that("answers that are not probability statements are kept, never fitted", {
  range <- rate_judgment(
    "Migration at $5,000",
    values = c(0.1, 0.3),
    author = "Product lead",
    answer = "Somewhere from 10 to 30 percent."
  )
  words <- rate_judgment(
    "Migration at $5,000",
    author = "Product lead",
    answer = "Lower than last year."
  )
  expect_identical(c(range$kind, words$kind), c("range", "qualitative"))
  expect_error(
    rate_prior(adoption_claim(), range),
    "no probabilities",
    class = "suppose_judgment"
  )
  expect_error(rate_prior(adoption_claim(), words), class = "suppose_judgment")
})

test_that("impossible rates and probabilities, and empty intervals, are refused", {
  ask <- function(values, probabilities) {
    rate_judgment(
      "Migration at $5,000",
      values,
      probabilities,
      author = "Product lead",
      answer = "Synthetic"
    )
  }
  expect_error(ask(c(10, 30), c(0.05, 0.95)), "0.2", class = "suppose_rate")
  expect_error(ask(c(0, 0.3), c(0.05, 0.95)), class = "suppose_rate")
  for (p in list(c(0, 0.95), c(0.05, 1), c(5, 95), c(0.5, 0.5), 0.5)) {
    expect_error(ask(c(0.1, 0.3), p), class = "suppose_probability")
  }
  fit <- function(...) rate_prior(adoption_claim(), ask(...))
  expect_error(fit(c(0.2, 0.2), c(0.05, 0.95)), "must increase")
  expect_error(fit(c(0.3, 0.1), c(0.05, 0.95)), "must increase")
  expect_error(fit(0.2, 0.5), "At least two rates")
  # So narrow that it claims more than a hundred million earlier outcomes.
  expect_error(
    fit(c(0.2 - 1e-7, 0.2 + 1e-7), c(0.05, 0.95)),
    class = "suppose_fit"
  )
  # The order of the answers does not matter.
  expect_identical(ask(c(0.3, 0.1), c(0.95, 0.05))$values, c(0.1, 0.3))
})

test_that("a claim must say which rate would settle it", {
  j <- beta_judgment(8, 32)
  expect_error(
    rate_prior(claim("Many will buy.", "Product lead"), j),
    class = "suppose_incomplete"
  )
  expect_error(
    rate_prior(adoption_claim(threshold = 20), j),
    "0.2",
    class = "suppose_rate"
  )
  expect_error(rate_prior(adoption_claim(), list(j, j)), "different offers")
  expect_error(rate_prior(adoption_claim(), list(j, j, j)), "or two")
  expect_error(rate_prior(adoption_claim(), "about 20%"), "or two")
})

test_that("cohort predictions match exact Beta-Binomial references", {
  p <- adoption_prior(8, 32)
  size <- 40
  counts <- 0:size
  # The definition, one integral over the rate for each count.
  reference <- vapply(
    counts,
    function(k) {
      stats::integrate(
        function(r) stats::dbinom(k, size, r) * stats::dbeta(r, 8, 32),
        0,
        1,
        rel.tol = 1e-10
      )$value
    },
    numeric(1)
  )
  out <- predict_rate(p, size)$offers[[1]]
  expect_equal(out$cohort$expected_events, size * 8 / 40, tolerance = 1e-6)
  expect_equal(out$cohort$events_needed, 8)
  expect_equal(
    out$cohort$probability_at_least,
    sum(reference[counts >= 8]),
    tolerance = 1e-6
  )
  quantiles <- vapply(
    c(0.05, 0.5, 0.95),
    function(q) counts[which(cumsum(reference) >= q)[1]],
    numeric(1)
  )
  expect_equal(
    c(out$cohort$lower, out$cohort$median, out$cohort$upper),
    quantiles
  )
  expect_equal(
    out$cohort$interval_probability,
    sum(reference[counts >= quantiles[1] & counts <= quantiles[3]]),
    tolerance = 1e-6
  )
  expect_gte(out$cohort$interval_probability, 0.9)
  expect_equal(
    out$cohort$sd_of_rate,
    sqrt(sum(reference * (counts / size)^2) - (8 / 40)^2),
    tolerance = 1e-6
  )
  expect_equal(
    out$rate$probability_at_least,
    stats::pbeta(0.2, 8, 32, lower.tail = FALSE),
    tolerance = 1e-6
  )

  # If every rate is equally likely, so is every count.
  flat <- predict_rate(adoption_prior(1, 1), 9, threshold = 0.5)$offers[[1]]
  expect_equal(flat$cohort$probability_at_least, 0.5, tolerance = 1e-5)
})

test_that("chance variation shrinks as a cohort grows, and doubt about the rate stays", {
  p <- adoption_prior(8, 32)
  sizes <- c(1, 20, 400, 1e6)
  out <- lapply(sizes, function(n) predict_rate(p, n)$offers[[1]])
  rate_sd <- sqrt(8 * 32 / (40^2 * 41))
  spread <- vapply(out, function(o) o$cohort$sd_of_rate, 0)
  # Var(K / N) = Var(p) + E[p (1 - p)] / N
  expect_equal(
    spread^2,
    rate_sd^2 + (0.2 * 0.8 - rate_sd^2) / sizes,
    tolerance = 1e-6
  )
  share <- vapply(out, function(o) o$cohort$share_from_uncertain_rate, 0)
  expect_equal(share, rate_sd^2 / spread^2, tolerance = 1e-6)
  expect_true(all(diff(share) > 0))
  # A huge cohort shows the rate itself.
  expect_equal(
    out[[4]]$cohort$probability_at_least,
    out[[4]]$rate$probability_at_least,
    tolerance = 1e-4
  )
})

test_that("a cohort reaches a threshold when its own rate does", {
  # 100 * 0.29 and 100 * 0.07 are not whole numbers in floating point.
  expect_equal(events_needed(100, 0.29), 29)
  expect_equal(events_needed(100, 0.07), 7)
  expect_equal(events_needed(120, 0.2), 24)
  expect_equal(events_needed(121, 0.2), 25)
  expect_equal(events_needed(3, 1e-9), 1)
})

test_that("two offers are compared by difference and by lift", {
  p <- two_offer_prior()
  out <- predict_rate(p, 50, minimum_difference = 0.05)$comparison
  below <- function(limit) {
    stats::integrate(
      function(r) stats::dbeta(r, 8, 32) * stats::pbeta(limit(r), 9, 21),
      0,
      1,
      rel.tol = 1e-10
    )$value
  }
  d <- out$difference
  expect_equal(
    vapply(
      c(d$lower, d$median, d$upper),
      function(v) below(function(r) r + v),
      0
    ),
    c(0.05, 0.5, 0.95),
    tolerance = 1e-4
  )
  expect_equal(d$mean, 9 / 30 - 8 / 40, tolerance = 1e-6)
  expect_equal(
    d$probability_above_minimum,
    1 - below(function(r) r + 0.05),
    tolerance = 1e-4
  )
  l <- out$relative_lift
  expect_equal(
    vapply(
      c(l$lower, l$median, l$upper),
      function(v) below(function(r) r * (1 + v)),
      0
    ),
    c(0.05, 0.5, 0.95),
    tolerance = 1e-4
  )
  # P(B > A) has a closed form when the shape parameters are whole numbers.
  i <- 0:8
  closed <- sum(exp(
    lbeta(8 + i, 32 + 21) - log(21 + i) - lbeta(1 + i, 21) - lbeta(8, 32)
  ))
  expect_equal(out$probability_second_higher, closed, tolerance = 1e-4)

  # Swapping the offers gives the mirror image.
  swapped <- predict_rate(two_offer_prior(c(9, 21), c(8, 32)), 50)$comparison
  expect_equal(swapped$difference$lower, -d$upper, tolerance = 1e-4)
  expect_equal(
    swapped$relative_lift$lower,
    1 / (1 + l$upper) - 1,
    tolerance = 1e-4
  )
})

test_that("cohorts of different sizes are compared by their rates", {
  p <- two_offer_prior()
  # Named sizes go with their offers, in either order.
  out <- predict_rate(
    p,
    c("Migration at $3,500" = 20, "Migration at $5,000" = 30)
  )$comparison
  expect_equal(out$cohorts$sizes, c(30, 20))
  chance <- function(k, n, a, b) {
    choose(n, k) * beta(a + k, b + n - k) / beta(a, b)
  }
  joint <- outer(chance(0:30, 30, 8, 32), chance(0:20, 20, 9, 21))
  gap <- outer(0:30, 0:20, function(k, j) j * 30 - k * 20)
  expect_equal(
    out$cohorts$probability_second_higher,
    sum(joint[gap > 0]),
    tolerance = 1e-6
  )
  expect_equal(
    out$cohorts$probability_tied,
    sum(joint[gap == 0]),
    tolerance = 1e-6
  )
})

test_that("beliefs piled up at zero can still be compared", {
  out <- predict_rate(
    two_offer_prior(c(0.02, 1), c(0.03, 1)),
    10
  )$comparison
  numbers <- unlist(out[c("difference", "relative_lift", "cohorts")])
  expect_true(all(is.finite(numbers)))
  expect_gte(out$relative_lift$lower, -1)
})

test_that("rates packed close to 100% are compared as precisely as those near 0%", {
  compare <- function(first, second) {
    offer <- function(name, shape) {
      list(offer = name, alpha = shape[1], beta = shape[2])
    }
    compare_rates(offer("A", first), offer("B", second), c(20, 20), 0)
  }
  # Two offers with the same belief are equally likely to be the better one.
  for (shape in list(c(1, 0.03), c(0.03, 1), c(0.04, 0.04))) {
    same <- compare(shape, shape)
    expect_equal(same$probability_second_higher, 0.5, tolerance = 1e-4)
    expect_equal(same$difference$median, 0, tolerance = 1e-6)
  }
  # Counting refusals instead of purchases reverses the difference.
  high <- compare(c(1, 0.03), c(2, 0.05))
  low <- compare(c(0.03, 1), c(0.05, 2))
  expect_equal(
    high$probability_second_higher,
    1 - low$probability_second_higher,
    tolerance = 1e-4
  )
  expect_equal(high$difference$lower, -low$difference$upper, tolerance = 1e-4)
})

test_that("cohort sizes and comparisons that make no sense are refused", {
  p <- adoption_prior()
  for (size in list(0, 2.5, NA, 2e6, c(10, 20), "ten")) {
    expect_error(predict_rate(p, size), "whole number")
  }
  expect_error(predict_rate(p, 10, minimum_difference = 0.1), "two offers")
  expect_error(predict_rate(p, 10, threshold = 20), class = "suppose_rate")
  expect_error(
    predict_rate(two_offer_prior(), c(a = 10, b = 20)),
    "each offer"
  )
  p$offers[[1]]$alpha <- 100
  expect_error(predict_rate(p, 10), class = "suppose_integrity")
})

test_that("a scenario is conditional, and never a forecast", {
  p <- adoption_prior()
  same <- rate_scenario(p, "Pilot region", cohort_size = 25)
  expect_s3_class(same, "suppose_rate_scenario")
  expect_identical(
    same$cohort,
    predict_rate(p, 25)$offers[[1]]$cohort
  )
  expect_match(same$statement, "not a forecast", all = FALSE)
  expect_false(any(grepl("probability|deadline|commit", names(same))))

  # Stated conditions alone change nothing, and the result says so.
  priced <- rate_scenario(
    p,
    "Higher price",
    cohort_size = 25,
    conditions = c(price = "$6,500")
  )
  expect_identical(priced$cohort, same$cohort)
  expect_match(priced$statement, "does not know", all = FALSE)

  # With an assumed rate, only binomial variation is left.
  assumed <- rate_scenario(
    p,
    "Higher price",
    cohort_size = 25,
    conditions = c(price = "$6,500"),
    assumed_rate = 0.12
  )
  expect_equal(
    assumed$cohort$probability_at_least,
    stats::pbinom(4, 25, 0.12, lower.tail = FALSE)
  )
  expect_equal(assumed$cohort$sd_of_rate, sqrt(0.12 * 0.88 / 25))
  expect_equal(assumed$cohort$share_from_uncertain_rate, 0)

  # A scenario is an end point, not a belief to build on.
  expect_error(predict_rate(same, 25), "rate_prior")
})

test_that("a scenario names one offer and distinct conditions", {
  p <- two_offer_prior()
  expect_error(rate_scenario(p, "Pilot", 25), "Choose the")
  expect_error(rate_scenario(p, "Pilot", 25, offer = "Free"), "must be one")
  expect_identical(
    rate_scenario(p, "Pilot", 25, offer = "Migration at $3,500")$offer,
    "Migration at $3,500"
  )
  p <- adoption_prior()
  expect_error(rate_scenario(p, "Pilot", 25, conditions = "cheap"), "Name each")
  expect_error(
    rate_scenario(p, "Pilot", 25, conditions = c(a = "1", a = "2")),
    "Name each"
  )
  expect_error(rate_scenario(p, "Pilot", 25, assumed_rate = 12), "between 0")
})

test_that("an assumed rate of 0 or 1 leaves nothing to chance", {
  p <- adoption_prior()
  none <- rate_scenario(p, "Nobody", 25, assumed_rate = 0)$cohort
  expect_equal(c(none$lower, none$upper, none$probability_at_least), c(0, 0, 0))
  everyone <- rate_scenario(p, "Everyone", 25, assumed_rate = 1)$cohort
  expect_equal(c(everyone$lower, everyone$probability_at_least), c(25, 1))
  # The result can be saved: no value is missing or infinite.
  expect_true(all(is.finite(unlist(c(none, everyone)))))
})

test_that("rates read as percentages, and never round to certainty", {
  expect_identical(
    format_rate(c(0, 0.2, 1, 3.2, -0.05, 0.0002, 0.99996)),
    c("0.0%", "20.0%", "100.0%", "320.0%", "-5.0%", "0.020%", "99.9960%")
  )
  expect_identical(
    vapply(c(0, 0.0004, 0.4123, 0.9999, 1), format_chance, ""),
    c(
      "less than 0.001",
      "less than 0.001",
      "0.412",
      "more than 0.999",
      "more than 0.999"
    )
  )
})

test_that("printed beliefs, predictions and scenarios say what they mean", {
  stated <- function(offer, values) {
    rate_judgment(
      offer,
      values,
      c(0.05, 0.95),
      author = "Product lead",
      answer = "My 90% interval."
    )
  }
  first <- stated("Migration at $5,000", c(0.10, 0.30))
  second <- stated("Migration at $3,500", c(0.15, 0.40))
  one <- rate_prior(adoption_claim(), first)
  expect_snapshot({
    first
    one
    predict_rate(one, 120)
    predict_rate(rate_prior(adoption_claim(), list(first, second)), 120)
    rate_scenario(
      one,
      "Higher price",
      cohort_size = 120,
      conditions = c(price = "$6,500"),
      assumed_rate = 0.12
    )
  })
})

test_that("large counts are printed in full", {
  prior <- adoption_prior()
  results <- list(
    predict_rate(prior, 1e5),
    rate_scenario(prior, "Every account", cohort_size = 1e5)
  )
  for (x in results) {
    printed <- paste(cli::cli_fmt(print(x)), collapse = " ")
    expect_match(printed, "In a cohort of 100,000:")
    expect_match(printed, "at least 20,000,")
  }
  expect_error(predict_rate(prior, 1e7), "from 1 to 1,000,000")
})
