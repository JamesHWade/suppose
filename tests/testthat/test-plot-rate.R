skip_if_not_installed("ggplot2")

# Every label and interval, as drawn.
drawn <- function(p) {
  p$data[c("row", "drawn", "value", "lower", "upper", "above", "below")]
}

expect_draws <- function(p) {
  path <- withr::local_tempfile(fileext = ".png")
  expect_no_warning(ggplot2::ggsave(path, p, width = 7, height = 4, dpi = 72))
}

test_that("a prediction separates doubt about the rate from chance in a cohort", {
  prediction <- predict_rate(adoption_prior(), 120)
  p <- plot_rate(prediction)
  expect_draws(p)
  offer <- prediction$offers[[1]]
  rows <- drawn(p)
  expect_identical(
    as.character(rows$row),
    c("Underlying rate", "Cohort of 120")
  )
  expect_equal(rows$lower, c(offer$rate$lower, offer$cohort$lower / 120))
  expect_equal(rows$upper, c(offer$rate$upper, offer$cohort$upper / 120))
  expect_match(rows$below[1], format_chance(offer$rate$probability_at_least))
  expect_match(rows$below[2], format_chance(offer$cohort$probability_at_least))
  # Someone who hears the plot learns which interval it shows, too.
  expect_match(p$labels$alt, "Central 90% intervals.", fixed = TRUE)
  # A larger cohort narrows only its own interval.
  larger <- drawn(plot_rate(predict_rate(adoption_prior(), 1200)))
  width <- function(rows) rows$upper - rows$lower
  expect_equal(width(larger)[1], width(rows)[1])
  expect_lt(width(larger)[2], width(rows)[2])
})

test_that("rows are drawn from top to bottom in their stated order", {
  f <- forecast_fixture()
  a <- last_assessment(assess_june(f, june_orders()))
  p <- plot_forecast(f$record$forecasts[[1]], a)
  built <- ggplot2::ggplot_build(p)
  expect_identical(
    rev(built$layout$panel_params[[1]]$y$get_labels()),
    c("Underlying rate", "Cohort of 40", "What happened")
  )
  # Each offer has its own rows, and only those.
  sizes <- c("Migration at $5,000" = 120, "Migration at $3,500" = 60)
  p <- plot_rate(predict_rate(two_offer_prior(), sizes))
  expect_draws(p)
  built <- ggplot2::ggplot_build(p)
  labels <- lapply(built$layout$panel_params, function(s) rev(s$y$get_labels()))
  expect_identical(
    labels,
    list(
      c("Underlying rate", "Cohort of 120"),
      c("Underlying rate", "Cohort of 60")
    )
  )
  expect_match(p$labels$caption, "higher underlying rate")
})

test_that("a scenario never looks like a forecast", {
  f <- forecast_fixture()
  scenario <- rate_scenario(
    f$prior,
    "Higher price",
    40,
    conditions = c(price = "$6,500"),
    assumed_rate = 0.12
  )
  p <- plot_rate(scenario)
  expect_draws(p)
  expect_match(p$labels$title, "Scenario, not a forecast")
  expect_match(p$labels$caption, "price = $6,500", fixed = TRUE)
  expect_identical(unique(drawn(p)$drawn), "scenario")
  # With an assumed rate there is no doubt left to draw.
  expect_equal(drawn(p)$lower[1], drawn(p)$upper[1])
  expect_identical(drawn(p)$below[1], "")

  forecast <- plot_forecast(f$record$forecasts[[1]])
  expect_draws(forecast)
  expect_match(forecast$labels$title, "Frozen forecast")
  expect_false("scenario" %in% drawn(forecast)$drawn)
  # They differ without color, by shape and by line.
  for (aesthetic in c("shape", "linetype")) {
    scale <- p$scales$get_scales(aesthetic)
    expect_false(identical(
      scale$palette(6)[["scenario"]],
      scale$palette(6)[["forecast"]]
    ))
  }
})

test_that("an update shows both beliefs and the results between them", {
  orders <- cohort_import(cohort_rows())
  u <- update_rate(two_offer_prior(), orders, independent = TRUE)
  p <- plot_rate(u)
  expect_draws(p)
  first <- p$data[p$data$offer == "Migration at $5,000", ]
  expect_identical(
    as.character(first$row),
    c("Belief before", "Results", "Belief after")
  )
  offer <- u$offers[[1]]
  expect_equal(first$value[2], offer$events / offer$trials)
  expect_equal(
    first$lower[c(1, 3)],
    c(offer$prior_rate$lower, offer$rate$lower)
  )
  # An offer without results has none to show.
  second <- p$data[p$data$offer == "Migration at $3,500", ]
  expect_identical(as.character(second$row), c("Belief before", "Belief after"))
})

test_that("an update says what it left out and what to look at again", {
  look <- function(...) {
    orders <- cohort_import(cohort_rows(...))
    plot_rate(update_rate(adoption_prior(), orders, independent = TRUE))
  }
  p <- look(c(2, NA), c(10, 90))
  expect_draws(p)
  expect_identical(p$data$below[2], "90 not known yet, left out")
  for (text in p$labels[c("caption", "alt")]) {
    # The caption is wrapped into lines.
    text <- gsub("\n", " ", text)
    expect_match(text, "90 outcomes are not known yet and left out")
    expect_match(text, "only if they would turn out like the rest")
  }
  expect_no_match(look()$labels$alt, "left out")
  # Surprising results, and cohorts that disagree.
  text <- gsub("\n", " ", look(c(95, 30), c(100, 100))$labels$caption)
  expect_match(text, "surprising under the original belief")
  expect_match(text, "cohorts differ by more than chance")
})

test_that("unknown outcomes are drawn as a range with no point in it", {
  f <- forecast_fixture()
  forecast <- f$record$forecasts[[1]]
  result <- function(...) {
    a <- last_assessment(assess_june(f, june_orders(june_totals(...))))
    p <- plot_forecast(forecast, a)
    expect_draws(p)
    list(row = drawn(p)[3, ], text = p$labels$alt, assessment = a)
  }
  r <- result(c(6, NA), c(30, 10))
  expect_identical(r$row$drawn, "bounds")
  expect_true(is.na(r$row$value))
  expect_equal(c(r$row$lower, r$row$upper), c(6, 16) / 40)
  expect_match(r$text, "Worst case 15.0%, best case 40.0%")
  expect_match(r$text, "6 of 30 known, 10 not known")
  expect_match(r$text, "unknown outcomes decide")

  r <- result(NA, 40)
  expect_equal(c(r$row$lower, r$row$upper), c(0, 1))
  expect_match(r$text, "No outcome is known yet")

  r <- result(9)
  expect_identical(r$row$drawn, "observed")
  expect_equal(r$row$value, 9 / 40)
  expect_match(r$text, "Inside the prediction interval")

  # A different cohort is kept, named, and not compared.
  r <- result(12, offer = "Migration at $4,000")
  expect_identical(r$row$drawn, "shifted")
  expect_identical(as.character(r$row$row), "A different cohort")
  expect_match(r$text, "Offer: forecast for Migration at $5,000", fixed = TRUE)
  expect_no_match(r$text, "prediction interval")
  r <- result(c(6, NA), c(30, 10), offer = "Migration at $4,000")
  expect_identical(r$row$drawn, "shifted")
  expect_equal(c(r$row$lower, r$row$upper), c(6, 16) / 40)
})

test_that("rates near 0% and 100% stay inside the plot", {
  for (rate in c(0, 0.001, 0.999, 1)) {
    scenario <- rate_scenario(
      adoption_prior(),
      "Extreme",
      1e5,
      assumed_rate = rate,
      threshold = 0.5
    )
    p <- plot_rate(scenario)
    expect_draws(p)
    limits <- p$scales$get_scales("x")$limits
    expect_true(limits[1] >= 0 && limits[2] <= 1)
    expect_true(all(p$data$lean >= 0 & p$data$lean <= 1))
  }
})

test_that("only matching, sealed results are plotted", {
  f <- forecast_fixture()
  a <- last_assessment(assess_june(f, june_orders()))
  forecast <- f$record$forecasts[[1]]
  expect_error(plot_rate(f$prior), "predict_rate")
  expect_error(plot_rate(forecast), "predict_rate")
  expect_error(plot_forecast(f$prior), class = "suppose_error")
  other <- forecast_fixture(cohort_size = 50)$record$forecasts[[1]]
  expect_error(plot_forecast(other, a), class = "suppose_revision")
  forecast$prediction$upper <- 40
  expect_error(plot_forecast(forecast), class = "suppose_integrity")
})
