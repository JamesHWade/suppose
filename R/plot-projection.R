#' Plot a comparison of submodels
#'
#' Three views of a [compare_submodels()] result:
#'
#' * `"loss"`: how much worse each submodel predicts than the reference model. A
#'   bar reaches one standard error each way. projpred suggests the smallest size
#'   whose bar reaches the reference model.
#' * `"ranking"`: how often the search found each term at each position, when it was
#'   repeated without each fold. If the folds disagree, so may another sample.
#' * `"cost"`: the loss beside what the predictors cost to measure. It needs a
#'   comparison made with `predictor_costs`.
#'
#' None of them shows that a predictor is a cause. Each plot carries a text
#' description of everything in it; read it with [ggplot2::get_alt_text()].
#' @param x A result of [compare_submodels()].
#' @param view `"loss"`, `"ranking"` or `"cost"`.
#' @return An editable ggplot2 plot.
#' @export
#' @examples
#' \dontrun{
#' comparison <- compare_submodels(fit, world, validation_scheme = "loo")
#' plot_projection(comparison)
#' plot_projection(comparison, "ranking")
#' }
plot_projection <- function(x, view = c("loss", "ranking", "cost")) {
  validate_projection(x)
  view <- rlang::arg_match(view)
  if (view == "cost" && is.null(x$costs)) {
    abort_suppose(
      "This comparison has no costs. Give them to {.fn compare_submodels} with {.arg predictor_costs}."
    )
  }
  rlang::check_installed("ggplot2")
  if (view == "ranking") {
    projection_ranking_plot(x)
  } else {
    projection_loss_plot(x, costs = view == "cost")
  }
}

# One row for each size on the path.
projection_rows <- function(x) {
  path <- x$path
  shares <- stats::setNames(fold_shares(x), x$ranking$terms)[path$term]
  # Every fold finds every term once all of them are in, which says nothing.
  shares[path$size %in% x$reference_size] <- NA
  role <- ifelse(
    path$size %in% x$reference_size,
    "reference",
    ifelse(path$size %in% x$suggested_size, "suggested", "other")
  )
  out <- data.frame(
    size = path$size,
    adds = path$term,
    difference = path$elpd_diff,
    se = path$elpd_diff_se,
    found_by = unname(shares),
    role = role
  )
  out$cost <- path$cumulative_cost
  out
}

projection_loss_plot <- function(x, costs) {
  rows <- projection_rows(x)
  rows$label <- paste0(
    rows$size,
    "  ",
    ifelse(rows$size == 0, "no predictors", paste("+", rows$adds))
  )
  # Size 0 belongs at the top.
  rows$label <- factor(rows$label, rev(rows$label))
  suggested <- rows$size %in% x$suggested_size
  rows$note <- ifelse(suggested, "suggested by projpred", "")
  rows$note[rows$role == "reference"] <- "the reference model"
  rows$note[rows$role == "reference" & suggested] <-
    "the reference model, and the size projpred suggests"
  panels <- c(
    projection_loss_label,
    if (costs) paste("Total cost,", x$costs$units)
  )
  rows$panel <- factor(panels[1], panels)
  title <- if (costs) {
    "What does each predictor add, and what does it cost?"
  } else {
    "How much is lost with fewer predictors?"
  }
  subtitle <- "Points left of the dashed line predict worse than the reference model. Bars show one standard error each way."
  caption <- projection_caption(x)
  left <- min(rows$difference - rows$se, 0)
  right <- max(rows$difference + rows$se, 0)
  # Room for the notes, which sit under the points.
  room <- 0.12 * max(right - left, 1e-6)
  rows$lean <- (rows$difference - left + room) / (right - left + 2 * room)
  colors <- c(other = "#8d719e", suggested = "#633b83", reference = "#68606a")
  plot <- ggplot2::ggplot(
    rows,
    ggplot2::aes(y = .data$label, colour = .data$role)
  ) +
    ggplot2::geom_blank() +
    ggplot2::geom_vline(
      data = data.frame(panel = rows$panel[1], at = 0),
      ggplot2::aes(xintercept = .data$at),
      linetype = 2,
      colour = "#68606a"
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(
        x = .data$difference - .data$se,
        xend = .data$difference + .data$se,
        yend = .data$label
      ),
      linewidth = 1.3
    ) +
    plot_label(
      ggplot2::aes(
        x = .data$difference,
        label = .data$note,
        hjust = .data$lean
      ),
      data = rows[nzchar(rows$note), ],
      nudge_y = -0.3,
      colour = "#3b163f"
    ) +
    ggplot2::geom_point(
      ggplot2::aes(x = .data$difference, shape = .data$role),
      size = 3.4,
      stroke = 1.1,
      fill = plot_background
    ) +
    # Which point is which must not rest on color.
    ggplot2::scale_shape_manual(
      values = c(other = 21, suggested = 16, reference = 15)
    ) +
    ggplot2::scale_colour_manual(values = colors) +
    ggplot2::labs(
      title = title,
      subtitle = rate_plot_wrap(subtitle, 95),
      x = if (costs) NULL else projection_loss_label,
      y = NULL,
      caption = rate_plot_wrap(caption),
      alt = projection_loss_alt(x, rows, title, subtitle, caption, costs)
    ) +
    plot_theme() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(hjust = 0))
  if (!costs) {
    return(plot + ggplot2::expand_limits(x = c(left - room, right + room)))
  }
  bars <- rows
  bars$panel <- factor(panels[2], panels)
  plot +
    ggplot2::geom_col(
      data = bars,
      ggplot2::aes(x = .data$cost, fill = .data$role),
      width = 0.35,
      colour = NA
    ) +
    plot_label(
      ggplot2::aes(
        x = .data$cost,
        label = format(.data$cost, trim = TRUE, big.mark = ",")
      ),
      data = bars,
      hjust = -0.15,
      colour = "#3b163f"
    ) +
    ggplot2::scale_fill_manual(values = colors) +
    ggplot2::scale_x_continuous(
      labels = function(at) format(at, trim = TRUE, big.mark = ","),
      # Room for the last label, which starts where its bar ends.
      expand = ggplot2::expansion(mult = c(0.02, 0.26))
    ) +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel), scales = "free_x") +
    # Room for an axis label at the very end.
    ggplot2::theme(plot.margin = ggplot2::margin(5.5, 20, 5.5, 5.5))
}

projection_loss_label <- "Difference in expected log predictive density"

projection_ranking_plot <- function(x) {
  terms <- x$ranking$terms
  shares <- do.call(rbind, x$ranking$shares)
  cells <- data.frame(
    term = factor(rep(terms, each = length(terms)), rev(terms)),
    position = rep(seq_along(terms), length(terms)),
    share = as.vector(shares)
  )
  cells <- cells[cells$share > 0, ]
  title <- "Do the folds find the predictors in the same order?"
  subtitle <- "The number is the share of folds whose own search put the term at that position. Terms are in the order found with all the data."
  caption <- projection_caption(x)
  ggplot2::ggplot(
    cells,
    ggplot2::aes(x = .data$position, y = .data$term, fill = .data$share)
  ) +
    # The gap between tiles is the background showing through.
    ggplot2::geom_tile(width = 0.96, height = 0.9) +
    ggplot2::geom_text(
      ggplot2::aes(
        label = format_share(.data$share),
        colour = .data$share > 0.5
      ),
      size = 3.3
    ) +
    ggplot2::scale_fill_gradient(
      low = "#efe6f5",
      high = "#633b83",
      limits = c(0, 1)
    ) +
    ggplot2::scale_colour_manual(
      values = c(`TRUE` = "#ffffff", `FALSE` = "#3b163f")
    ) +
    ggplot2::scale_x_continuous(
      breaks = seq_along(terms),
      limits = c(0.5, length(terms) + 0.5),
      position = "top"
    ) +
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::labs(
      title = title,
      subtitle = rate_plot_wrap(subtitle, 95),
      x = "Position in the search",
      y = NULL,
      caption = rate_plot_wrap(caption),
      alt = projection_ranking_alt(x, shares, title, caption)
    ) +
    plot_theme() +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(hjust = 0)
    )
}

format_share <- function(share) {
  out <- paste0(round(100 * share), "%")
  # Rounding must not turn a rare event into none, or a common one into all.
  out[share > 0 & share < 0.005] <- "<1%"
  out[share < 1 & share >= 0.995] <- ">99%"
  out
}

projection_caption <- function(x) {
  pairs <- vapply(
    x$correlated$pairs,
    function(pair) {
      sprintf(
        "%s and %s move together (%s %.2f), so either may stand in for the other.",
        pair$first,
        pair$second,
        pair$kind,
        pair$value
      )
    },
    character(1)
  )
  c(
    pairs,
    "Selecting a predictor does not show that it is a cause.",
    if (length(x$concerns)) paste("Check:", x$concerns)
  )
}

projection_loss_alt <- function(x, rows, title, subtitle, caption, costs) {
  described <- sprintf(
    "Size %d, %s: %.1f, standard error %.1f%s%s.",
    rows$size,
    ifelse(rows$size == 0, "no predictors", paste("adds", rows$adds)),
    rows$difference,
    rows$se,
    if (costs) {
      paste("; cost", format(rows$cost, trim = TRUE, big.mark = ","))
    } else {
      ""
    },
    ifelse(nzchar(rows$note), paste0("; ", rows$note), "")
  )
  paste(
    c(
      title,
      subtitle,
      described,
      if (costs) sprintf("Cost is counted in %s.", x$costs$units),
      if (is.null(x$suggested_size)) "No size is suggested.",
      caption
    ),
    collapse = " "
  )
}

projection_ranking_alt <- function(x, shares, title, caption) {
  described <- vapply(
    seq_along(x$ranking$terms),
    function(j) {
      at <- which(shares[, j] > 0)
      paste0(
        x$ranking$terms[j],
        ": ",
        if (length(at)) {
          paste(
            sprintf("position %d in %s", at, format_share(shares[at, j])),
            collapse = ", "
          )
        } else {
          "never found by a fold"
        },
        "."
      )
    },
    character(1)
  )
  paste(c(title, "Share of folds.", described, caption), collapse = " ")
}
