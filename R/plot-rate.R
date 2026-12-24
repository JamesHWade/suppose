#' Plot what a belief about a rate implies
#'
#' Shows two kinds of uncertainty on one axis: how well the underlying rate is
#' known, and how far one cohort's own rate could fall from it by chance. A larger
#' cohort narrows only the second.
#'
#' A scenario is drawn with dashed intervals and open points, and its title says
#' that it is not a forecast. To plot a frozen forecast, use [plot_forecast()].
#' @param x A result of [predict_rate()], [rate_scenario()] or [update_rate()]. An
#'   update shows each belief before and after the results, and the rate observed.
#' @return An editable ggplot2 plot.
#' @export
#' @examples
#' adoption <- claim(
#'   "At least 20% of eligible accounts will buy the migration service.",
#'   author = "Product lead",
#'   target = "Share of eligible accounts that buy within 60 days",
#'   scope = "Accounts on the legacy plan, offered the service at $5,000",
#'   threshold = 0.2
#' )
#' prior <- rate_prior(adoption, rate_judgment(
#'   "Migration service at $5,000",
#'   values = c(0.10, 0.30),
#'   probabilities = c(0.05, 0.95),
#'   author = "Product lead",
#'   answer = "Between 10% and 30%, with 90% probability."
#' ))
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_rate(predict_rate(prior, cohort_size = 120))
#' }
plot_rate <- function(x) {
  type <- if (is.list(x)) x$type
  kinds <- paste0("suppose_rate_", c("prediction", "scenario", "update"))
  if (!rlang::is_string(type, kinds)) {
    abort_suppose(
      "{.arg x} must come from {.fn predict_rate}, {.fn rate_scenario} or {.fn update_rate}."
    )
  }
  check_seal(x, type)
  rlang::check_installed("ggplot2")
  switch(
    type,
    suppose_rate_prediction = rate_interval_plot(
      do.call(
        rbind,
        lapply(x$offers, function(o) {
          rate_prediction_rows(o$offer, o$rate, o$cohort, x$threshold)
        })
      ),
      threshold = x$threshold,
      title = "What the belief implies",
      caption = if (!is.null(x$comparison)) {
        sprintf(
          "Chance that %s has the higher underlying rate: %s.",
          x$comparison$second,
          format_chance(x$comparison$probability_second_higher)
        )
      }
    ),
    suppose_rate_scenario = rate_interval_plot(
      rate_prediction_rows(
        x$offer,
        x$rate,
        x$cohort,
        x$threshold,
        kind = "scenario",
        assumed = !is.null(x$assumed_rate)
      ),
      threshold = x$threshold,
      title = paste("Scenario, not a forecast:", x$label),
      caption = c(
        if (length(x$conditions)) {
          paste0(
            "Conditions: ",
            paste(
              names(x$conditions),
              unlist(x$conditions),
              sep = " = ",
              collapse = "; "
            ),
            "."
          )
        },
        unlist(x$statement)
      )
    ),
    suppose_rate_update = rate_interval_plot(
      do.call(rbind, lapply(x$offers, rate_update_rows, x$threshold)),
      threshold = x$threshold,
      title = "What the results changed",
      caption = c(
        rate_update_lines(x),
        "The update assumes one shared rate for each offer."
      )
    )
  )
}

#' Plot a frozen forecast and what happened
#'
#' The intervals are the ones that were frozen. They are never fitted again to the
#' results. Unknown outcomes are drawn as the range from the worst case to the best
#' case, with no point inside it. Results from a different cohort are drawn as a
#' gray cross, because they are not compared with the forecast.
#' @param x A forecast from [commit_forecast()].
#' @param assessment Optional result of [assess_forecast()] for the same forecast.
#' @return An editable ggplot2 plot.
#' @export
#' @seealso [plot_rate()] for beliefs, updates and scenarios.
#' @examples
#' adoption <- claim(
#'   "At least 20% of eligible accounts will buy the migration service.",
#'   author = "Product lead",
#'   target = "Share of eligible accounts that buy within 60 days",
#'   scope = "Accounts on the legacy plan, offered the service at $5,000",
#'   threshold = 0.2
#' )
#' prior <- rate_prior(adoption, rate_judgment(
#'   "Migration service at $5,000",
#'   values = c(0.10, 0.30),
#'   probabilities = c(0.05, 0.95),
#'   author = "Product lead",
#'   answer = "Between 10% and 30%, with 90% probability."
#' ))
#' record <- elicitation_record(adoption) |>
#'   record_rate(prior, "Product lead", "What we expect", reviewed = TRUE) |>
#'   commit_forecast(
#'     prior$id,
#'     eligible_population = "Accounts on the legacy plan",
#'     cohort_size = 120,
#'     source = "Orders export",
#'     protocol = "Paid orders within 60 days of the offer",
#'     horizon = "2099-03-31T00:00:00Z",
#'     author = "Product lead",
#'     reason = "The first full cohort",
#'     independent = TRUE,
#'     outcomes_unseen = TRUE
#'   )
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_forecast(record$forecasts[[1]])
#' }
plot_forecast <- function(x, assessment = NULL) {
  check_seal(x, "suppose_forecast")
  if (!is.null(assessment)) {
    check_seal(assessment, "suppose_forecast_assessment")
    if (!identical(assessment$commitment_id, x$id)) {
      abort_suppose("The assessment must be of this forecast.", "revision")
    }
  }
  rlang::check_installed("ggplot2")
  rows <- rate_prediction_rows(
    x$offer,
    x$prediction$rate,
    x$prediction,
    x$rule$threshold,
    kind = "forecast"
  )
  if (!is.null(assessment)) {
    rows <- rbind(rows, forecast_result_rows(x$offer, assessment))
  }
  rate_interval_plot(
    rows,
    threshold = x$rule$threshold,
    coverage = x$rule$coverage,
    title = paste("Frozen forecast:", x$offer),
    caption = if (is.null(assessment)) {
      sprintf("Frozen %s. Deadline %s.", x$created_at, x$horizon)
    } else {
      c(
        paste0(forecast_status_text(assessment), "."),
        forecast_verdict_text(assessment) %||%
          paste0(forecast_change_text(assessment), "."),
        assessment$interpretation
      )
    }
  )
}

# One row of the plot. `drawn` says how: "belief", "forecast", "scenario",
# "observed", "bounds" or "shifted".
rate_plot_row <- function(
  offer,
  row,
  drawn,
  value,
  lower,
  upper,
  above,
  below = ""
) {
  data.frame(
    offer = offer,
    row = row,
    drawn = drawn,
    value = value,
    lower = lower,
    upper = upper,
    above = above,
    below = below
  )
}

rate_prediction_rows <- function(
  offer,
  rate,
  cohort,
  threshold,
  kind = "belief",
  assumed = FALSE
) {
  rbind(
    rate_plot_row(
      offer,
      if (assumed) "Assumed rate" else "Underlying rate",
      if (kind == "forecast") "belief" else kind,
      rate$median,
      rate$lower,
      rate$upper,
      if (assumed) {
        format_rate(rate$median)
      } else {
        rate_interval_text(rate)
      },
      if (assumed) {
        ""
      } else {
        rate_chance_text(format_rate(threshold), rate$probability_at_least)
      }
    ),
    rate_plot_row(
      offer,
      paste("Cohort of", format_count(cohort$size)),
      kind,
      cohort$median / cohort$size,
      cohort$lower / cohort$size,
      cohort$upper / cohort$size,
      sprintf(
        "%s to %s events, median %s",
        format_count(cohort$lower),
        format_count(cohort$upper),
        format_count(cohort$median)
      ),
      rate_chance_text(
        format_count(cohort$events_needed),
        cohort$probability_at_least
      )
    )
  )
}

rate_update_rows <- function(offer, threshold) {
  belief <- function(row, rate) {
    rate_plot_row(
      offer$offer,
      row,
      "belief",
      rate$median,
      rate$lower,
      rate$upper,
      rate_interval_text(rate),
      rate_chance_text(format_rate(threshold), rate$probability_at_least)
    )
  }
  rbind(
    belief("Belief before", offer$prior_rate),
    if (offer$trials > 0) {
      observed <- offer$events / offer$trials
      rate_plot_row(
        offer$offer,
        "Results",
        "observed",
        observed,
        NA_real_,
        NA_real_,
        sprintf(
          "%s of %s (%s)",
          format_count(offer$events),
          format_count(offer$trials),
          format_rate(observed)
        ),
        if (offer$missing > 0) {
          sprintf(
            "%s not known yet, left out",
            format_count(offer$missing)
          )
        } else {
          ""
        }
      )
    },
    belief("Belief after", offer$rate)
  )
}

# What to know before relying on an update.
rate_update_lines <- function(x) {
  c(
    unlist(lapply(x$offers, function(o) {
      c(
        if (o$prior_predictive_conflict$status == "prior_data_conflict") {
          sprintf(
            "%s: the results are surprising under the original belief. Look again at both.",
            o$offer
          )
        },
        if (o$common_rate$status == "cohorts_differ") {
          sprintf(
            "%s: the cohorts differ by more than chance, so one shared rate may be too certain.",
            o$offer
          )
        }
      )
    })),
    unlist(x$notes)
  )
}

forecast_result_rows <- function(offer, a) {
  o <- a$observed
  shifted <- a$status == "population_shifted"
  row <- if (shifted) "A different cohort" else "What happened"
  known <- sprintf("%s of %s", format_count(o$events), format_count(o$resolved))
  if (o$unresolved == 0) {
    return(rate_plot_row(
      offer,
      row,
      if (shifted) "shifted" else "observed",
      o$rate,
      NA_real_,
      NA_real_,
      sprintf("%s (%s)", known, format_rate(o$rate))
    ))
  }
  rate_plot_row(
    offer,
    row,
    if (shifted) "shifted" else "bounds",
    NA_real_,
    a$bounds$worst$rate,
    a$bounds$best$rate,
    sprintf(
      "Worst case %s, best case %s",
      format_rate(a$bounds$worst$rate),
      format_rate(a$bounds$best$rate)
    ),
    if (o$resolved == 0) {
      "No outcome is known yet"
    } else {
      sprintf("%s known, %s not known", known, format_count(o$unresolved))
    }
  )
}

rate_interval_text <- function(rate) {
  sprintf(
    "%s to %s, median %s",
    format_rate(rate$lower),
    format_rate(rate$upper),
    format_rate(rate$median)
  )
}

rate_chance_text <- function(least, chance) {
  sprintf("Chance of at least %s: %s", least, format_chance(chance))
}

rate_interval_plot <- function(
  rows,
  threshold,
  title,
  caption = NULL,
  coverage = 0.9
) {
  ink <- "#3b163f"
  muted <- "#68606a"
  # Every kind differs in shape or line as well as in color.
  colors <- c(
    belief = "#8d719e",
    forecast = "#633b83",
    scenario = "#633b83",
    observed = "#b74d08",
    bounds = "#b74d08",
    shifted = muted
  )
  lines <- c(
    belief = "solid",
    forecast = "solid",
    scenario = "22",
    observed = "solid",
    bounds = "solid",
    shifted = "13"
  )
  shapes <- c(
    belief = 16,
    forecast = 15,
    scenario = 21,
    observed = 18,
    bounds = 18,
    shifted = 4
  )
  # The first row belongs at the top.
  rows$row <- factor(rows$row, levels = rev(unique(rows$row)))
  rows$offer <- factor(rows$offer, levels = unique(rows$offer))
  limits <- rate_plot_limits(c(
    rows$value,
    rows$lower,
    rows$upper,
    threshold
  ))
  # Text leans inward near an edge, so that it stays inside the panel.
  middle <- ifelse(
    is.na(rows$lower),
    rows$value,
    (rows$lower + rows$upper) / 2
  )
  rows$middle <- middle
  rows$lean <- (middle - limits[1]) / diff(limits)
  spans <- rows[!is.na(rows$lower), ]
  capped <- rows[!is.na(rows$lower) & is.na(rows$value), ]
  points <- rows[!is.na(rows$value), ]
  background <- "#fbf8ff"
  # Text sits on the background color, so that no line runs through it. The
  # argument that hides its border changed in ggplot2 4.0.0.
  no_border <- if (utils::packageVersion("ggplot2") >= "4.0.0") {
    list(border.colour = NA)
  } else {
    list(label.size = 0)
  }
  text <- function(field, nudge, color) {
    do.call(
      ggplot2::geom_label,
      c(
        list(
          ggplot2::aes(
            x = .data$middle,
            label = .data[[field]],
            hjust = .data$lean
          ),
          data = rows[nzchar(rows[[field]]), ],
          nudge_y = nudge,
          size = 3.3,
          colour = color,
          fill = background,
          label.padding = ggplot2::unit(0.1, "lines")
        ),
        no_border
      )
    )
  }
  intervals <- sprintf("Central %s%% intervals.", format(100 * coverage))
  plot <- ggplot2::ggplot(
    rows,
    ggplot2::aes(y = .data$row, colour = .data$drawn)
  ) +
    # Fixes the order of the rows before a layer draws only some of them.
    ggplot2::geom_blank() +
    ggplot2::geom_vline(
      xintercept = threshold,
      linetype = 2,
      colour = muted
    ) +
    text("above", 0.27, ink) +
    text("below", -0.27, muted) +
    ggplot2::geom_segment(
      data = spans,
      ggplot2::aes(
        x = .data$lower,
        xend = .data$upper,
        yend = .data$row,
        linetype = .data$drawn
      ),
      linewidth = 1.3
    ) +
    ggplot2::geom_point(
      data = data.frame(
        offer = rep(capped$offer, 2),
        row = rep(capped$row, 2),
        drawn = rep(capped$drawn, 2),
        end = c(capped$lower, capped$upper)
      ),
      ggplot2::aes(x = .data$end),
      shape = 124,
      size = 5
    ) +
    ggplot2::geom_point(
      data = points,
      ggplot2::aes(x = .data$value, shape = .data$drawn),
      size = 3.4,
      stroke = 1.1,
      fill = background
    ) +
    ggplot2::scale_colour_manual(values = colors) +
    ggplot2::scale_linetype_manual(values = lines) +
    ggplot2::scale_shape_manual(values = shapes) +
    ggplot2::scale_x_continuous(
      limits = limits,
      labels = function(at) paste0(format(100 * at, trim = TRUE), "%")
    ) +
    ggplot2::labs(
      title = rate_plot_wrap(title, 70),
      subtitle = sprintf(
        "%s Dashed line: threshold, %s.",
        intervals,
        format_rate(threshold)
      ),
      x = "Rate",
      y = NULL,
      caption = rate_plot_wrap(caption),
      alt = rate_plot_alt(rows, title, intervals, threshold, caption)
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = background, colour = NA),
      plot.title = ggplot2::element_text(face = "bold", colour = "#633b83"),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(colour = ink),
      plot.caption = ggplot2::element_text(hjust = 0, colour = muted),
      plot.caption.position = "plot",
      strip.text = ggplot2::element_text(hjust = 0, face = "bold", colour = ink)
    )
  if (nlevels(rows$offer) > 1L) {
    plot <- plot +
      ggplot2::facet_wrap(
        ggplot2::vars(.data$offer),
        ncol = 1,
        scales = "free_y"
      )
  }
  plot
}

# Room around what is drawn, without leaving 0% to 100%.
rate_plot_limits <- function(values) {
  shown <- range(values, na.rm = TRUE)
  room <- max(0.08 * diff(shown), 0.005)
  c(max(0, shown[1] - room), min(1, shown[2] + room))
}

rate_plot_wrap <- function(lines, width = 100) {
  if (length(lines)) {
    paste(strwrap(paste(lines, collapse = " "), width), collapse = "\n")
  }
}

rate_plot_alt <- function(rows, title, intervals, threshold, caption) {
  names <- as.character(rows$row)
  if (nlevels(rows$offer) > 1L) {
    names <- paste0(rows$offer, ", ", tolower(names))
  }
  described <- paste0(
    names,
    ": ",
    rows$above,
    ".",
    ifelse(nzchar(rows$below), paste0(" ", rows$below, "."), "")
  )
  paste(
    c(
      paste0(title, "."),
      intervals,
      described,
      paste0("Threshold: ", format_rate(threshold), "."),
      caption
    ),
    collapse = " "
  )
}
