skip_if_not_installed("brms")

plotted_comparison <- function(..., costs = NULL) {
  fit <- yield_fit()
  mock_projpred(...)
  compare_submodels(
    fit,
    yield_world(fit),
    "loo",
    predictor_costs = costs,
    cost_units = if (!is.null(costs)) "USD for each run"
  )
}

# What one layer draws, in the order of the rows from the top.
layer_named <- function(plot, geom) {
  is <- vapply(plot$layers, function(l) inherits(l$geom, geom), logical(1))
  drawn <- ggplot2::layer_data(plot, which(is)[1])
  drawn[order(-as.numeric(drawn$y)), ]
}

test_that("the loss plot marks the suggested size by the rule behind it", {
  x <- plotted_comparison()
  plot <- plot_projection(x)
  expect_equal(layer_named(plot, "GeomPoint")$x, c(-30, -4, 0.5, 0))
  bars <- layer_named(plot, "GeomSegment")
  # Only from the suggested size on does a bar reach the reference model.
  expect_equal(bars$xend >= 0, c(FALSE, FALSE, TRUE, TRUE))
  # Shape tells the points apart without color.
  expect_equal(layer_named(plot, "GeomPoint")$shape, c(21, 21, 16, 15))
  expect_snapshot(writeLines(strwrap(ggplot2::get_alt_text(plot), 80)))

  none <- plotted_comparison("heat", c(-30, -20), c(6, 4), 1, matrix(1), FALSE)
  plot <- plot_projection(none)
  expect_equal(layer_named(plot, "GeomPoint")$shape, c(21, 21))
  expect_match(ggplot2::get_alt_text(plot), "No size is suggested.")

  every <- plotted_comparison("heat", c(-30, 0), c(6, 0), 1, matrix(1))
  expect_match(
    ggplot2::get_alt_text(plot_projection(every)),
    "the reference model, and the size projpred suggests"
  )
})

test_that("the ranking plot shows where each fold found each term", {
  # Rows are positions. Every fold found heat first, and one found probe second.
  shares <- rbind(c(1, 0, 0), c(0, 0.996, 0.004), c(0, 0, 0.9))
  x <- plotted_comparison(shares = shares)
  plot <- plot_projection(x, "ranking")
  tiles <- ggplot2::layer_data(plot, 1)
  # Terms are listed from the top, so heat is at 3 and probe at 1.
  expect_equal(as.numeric(tiles$x), c(1, 2, 2, 3))
  expect_equal(as.numeric(tiles$y), c(3, 2, 1, 1))
  text <- ggplot2::layer_data(plot, 2)
  expect_equal(text$label, c("100%", ">99%", "<1%", "90%"))
  expect_snapshot(writeLines(strwrap(ggplot2::get_alt_text(plot), 80)))
})

test_that("the cost plot sets the loss beside the cost, on scales of their own", {
  x <- plotted_comparison(costs = c(heat = 1200, flow = 0, probe = 8))
  plot <- plot_projection(x, "cost")
  expect_equal(layer_named(plot, "GeomCol")$x, c(0, 1200, 1200, 1208))
  panels <- ggplot2::layer_data(plot, 1)$PANEL
  expect_equal(nlevels(panels), 2)
  expect_match(
    ggplot2::get_alt_text(plot),
    "adds probe: 0.0, standard error 0.0; cost 1,208; the reference model",
    fixed = TRUE
  )
  expect_error(
    plot_projection(plotted_comparison(), "cost"),
    "has no costs",
    class = "suppose_error"
  )
})

test_that("each view warns against a causal reading, and passes on doubts", {
  x <- plotted_comparison(high_k = 3L, costs = c(heat = 1, flow = 1, probe = 1))
  for (view in c("loss", "ranking", "cost")) {
    caption <- gsub("\n", " ", plot_projection(x, view)$labels$caption)
    expect_match(caption, "heat and probe move together")
    expect_match(caption, "does not show that it is a cause")
    expect_match(caption, "unreliable for 3 of 40 observations")
  }
  changed <- x
  changed$path$elpd_diff[1] <- 0
  expect_error(plot_projection(changed), class = "suppose_integrity")
})
