regression_default_focal <- function(spec) {
  all_preds <- regression_spec_source_predictors(spec)
  if (length(all_preds) <= 2L) {
    return(all_preds)
  }
  models <- regression_spec_models(spec)
  if (length(models) >= 2L) {
    base <- models[[1]]
    ext <- models[[2]]
    inter <- Filter(
      function(f) identical(f$kind, "interaction"),
      ext$derived %||% list()
    )
    if (length(inter)) {
      return(inter[[1]]$predictors)
    }
    base_derived_terms <- vapply(
      base$derived %||% list(),
      `[[`,
      character(1),
      "term"
    )
    new_derived <- Filter(
      function(f) !f$term %in% base_derived_terms,
      ext$derived %||% list()
    )
    priority <- unique(c(
      unlist(lapply(new_derived, `[[`, "predictors"), use.names = FALSE),
      setdiff(ext$predictors, base$predictors),
      setdiff(base$predictors, ext$predictors),
      all_preds
    ))
    return(utils::head(priority[priority %in% all_preds], 2L))
  }
  utils::head(all_preds, 2L)
}

wrap_label <- function(text, width) {
  paste(strwrap(text, width = width), collapse = "\n")
}

regression_held_caption <- function(spec, held) {
  if (!length(held)) {
    return(NULL)
  }
  parts <- vapply(
    names(held),
    function(nm) {
      sprintf(
        "%s = %s %s",
        nm,
        format(held[[nm]], digits = 4, trim = TRUE),
        predictor_transform_for(spec$transforms, nm)$units
      )
    },
    character(1)
  )
  paste0(
    "Held constant at reference values: ",
    paste(parts, collapse = "; "),
    "."
  )
}

regression_search_caption <- function(x) {
  sh <- x$search_history
  if (is.null(sh)) {
    return(NULL)
  }
  if (isTRUE(sh$repeated_search)) {
    sprintf(
      "Exploratory search ledger: review #%d (%d models, %d LOO comparisons on this dataset). Repeated LOO search introduces selection bias; an improved score is not a discovered mechanism.",
      sh$reviews,
      sh$models_fitted,
      sh$comparisons
    )
  } else {
    sprintf(
      "Exploratory review #%d on this dataset (%d fitted models).",
      sh$reviews,
      sh$models_fitted
    )
  }
}

#' Inspect regression priors, predictions, checks, comparisons, and disagreement
#'
#' Visualizes reviewed regression specifications and fitted results across
#' `1–5` predictors and derived features. In `"disagreement"` view, compares
#' baseline and extended predictions across a feasible grid over 1 or 2 focal
#' predictors while holding any remaining predictors in 3–5D models at their
#' declared reference values, or at the middle of their measured range when a
#' derived feature cannot be computed there, and captioning those settings.
#'
#' @param x A result from [regression_prior()] or [fit_regression()].
#' @param view One of `"prior"`, `"prediction"`, `"checks"`, `"residuals"`,
#'   `"comparison"`, or `"disagreement"`. A prior specification supports only
#'   `"prior"`.
#' @param focal Optional character vector of 1 or 2 source predictor names for
#'   `"disagreement"` view. Defaults to the extended or interacting predictors
#'   (up to 2).
#' @param grid_n Number of grid points per focal predictor for `"disagreement"`
#'   view (5 to 22 for two focal predictors, 5 to 100 for one; default 20).
#' @return A ggplot object. Predictive intervals contain central 90%
#'   probability.
#' @export
plot_regression <- function(
  x,
  view = if (identical(x$type, "suppose_regression_spec")) {
    "prior"
  } else {
    "prediction"
  },
  focal = NULL,
  grid_n = 20L
) {
  rlang::check_installed("ggplot2")
  view <- rlang::arg_match(
    view,
    c(
      "prior",
      "prediction",
      "checks",
      "residuals",
      "comparison",
      "disagreement"
    )
  )
  is_prior <- identical(x$type, "suppose_regression_spec")
  check_seal(
    x,
    if (is_prior) "suppose_regression_spec" else "suppose_regression"
  )
  if (is_prior && view != "prior") {
    abort_suppose(
      "Fit the reviewed specification before plotting fitted results."
    )
  }
  spec <- if (is_prior) x else x$spec
  search_note <- if (is_prior) NULL else regression_search_caption(x)
  ot_notes <- if (is_prior) {
    unlist(lapply(spec$models, function(m) {
      ot <- m$outcome_transform %||% outcome_transform("none")
      if (!outcome_transform_is_active(ot)) {
        return(NULL)
      }
      if (isTRUE(ot$learned)) {
        sprintf(
          "%s: %s (modeled scale before lambda is estimated at fit time).",
          m$label,
          ot$label
        )
      } else {
        sprintf(
          "%s: %s (back-transformed to %s via draws).",
          m$label,
          ot$label,
          spec$units
        )
      }
    }))
  } else {
    unlist(lapply(x$fits, function(f) {
      ot <- regression_fit_outcome_transform(f)
      if (!outcome_transform_is_active(ot)) {
        return(NULL)
      }
      paste(
        c(
          sprintf(
            "%s: %s (original units: %s).",
            f$label,
            ot$label,
            spec$units
          ),
          f$domain_warning,
          f$prior_scale_warning
        ),
        collapse = " "
      )
    }))
  }
  ot_note <- if (length(ot_notes)) paste(ot_notes, collapse = " ") else NULL
  prior_domain_note <- if (is_prior && length(spec$prior_domain_warnings)) {
    paste(unlist(spec$prior_domain_warnings), collapse = " ")
  } else {
    NULL
  }
  join_caption <- function(...) {
    parts <- Filter(function(s) !is.null(s) && nzchar(s), list(...))
    paste(vapply(parts, wrap_label, "", width = 100), collapse = "\n")
  }
  if (view %in% c("prior", "prediction")) {
    predictions <- if (view == "prior") {
      spec$prior_predictions
    } else {
      lapply(x$fits, `[[`, "predictions")
    }
    any_modeled_only <- is_prior &&
      any(vapply(
        spec$models,
        function(m) isTRUE((m$outcome_transform %||% list())$learned),
        logical(1)
      ))
    data <- do.call(
      rbind,
      lapply(seq_along(predictions), function(k) {
        do.call(
          rbind,
          lapply(seq_along(predictions[[k]]), function(i) {
            p <- predictions[[k]][[i]]
            data.frame(
              model = spec$priors[[k]]$label,
              row = i,
              mean = p$mean,
              lower = p$outcome_lower,
              upper = p$outcome_upper,
              mean_lower = p$mean_lower,
              mean_upper = p$mean_upper,
              observed = if (view == "prior") {
                NA_real_
              } else {
                x$observed[[p$observation_id]]
              }
            )
          })
        )
      })
    )
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = .data$row, y = .data$mean)) +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
        color = "#94aaa7",
        linewidth = 1.5,
        na.rm = TRUE
      ) +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = .data$mean_lower, ymax = .data$mean_upper),
        color = "#245b55",
        linewidth = 3,
        na.rm = TRUE
      ) +
      ggplot2::facet_wrap(
        ~model,
        ncol = 1,
        scales = if (any_modeled_only) "free_y" else "fixed"
      ) +
      ggplot2::labs(
        x = "Measurement row (using its recorded predictor values)",
        y = if (any_modeled_only) {
          paste(
            "Outcome (original",
            spec$units,
            "or modeled scale for learned Box-Cox)"
          )
        } else {
          paste("Outcome", spec$units)
        },
        title = if (view == "prior") {
          "Review predictions before fitting"
        } else {
          "Predictions and observed outcomes"
        },
        subtitle = "Central 90% intervals: light = new outcome; dark = uncertain mean",
        caption = join_caption(
          if (view == "prior") {
            "New regression assumptions; outcome values did not set these priors."
          } else {
            "Points are fitted data, not held-out validation. Measurement noise remains uncertain."
          },
          ot_note,
          prior_domain_note,
          search_note
        )
      )
    if (view == "prediction") {
      plot <- plot +
        ggplot2::geom_point(
          ggplot2::aes(y = .data$observed),
          shape = 4,
          na.rm = TRUE
        )
    }
  } else if (view == "checks") {
    rows <- do.call(
      rbind,
      lapply(x$fits, function(f) {
        do.call(
          rbind,
          lapply(f$checks, function(c) {
            data.frame(
              model = f$label,
              statistic = gsub("_", " ", c$statistic),
              value = c$replicated,
              observed = c$observed
            )
          })
        )
      })
    )
    lines <- unique(rows[c("model", "statistic", "observed")])
    n_facets <- nrow(lines)
    plot <- ggplot2::ggplot(rows, ggplot2::aes(x = .data$value)) +
      ggplot2::geom_histogram(bins = 25, fill = "#94aaa7", color = "white") +
      ggplot2::geom_vline(
        data = lines,
        ggplot2::aes(xintercept = .data$observed),
        linetype = "dashed",
        color = "#9a4d26"
      ) +
      ggplot2::facet_wrap(
        ~ model + statistic,
        scales = "free",
        ncol = if (n_facets > 8L) 3L else 2L
      ) +
      ggplot2::labs(
        x = "Replicated discrepancy",
        y = "Replicates",
        title = "What does the fitted model fail to reproduce?",
        caption = join_caption(
          "Dashed: observed discrepancy (median over parameter draws when parameter-dependent). Reported tail areas compare paired observed and replicated discrepancies.",
          search_note
        )
      )
  } else if (view == "residuals") {
    pred_names <- names(x$predictor_values)
    rows <- do.call(
      rbind,
      lapply(x$fits, function(f) {
        fitted <- vapply(f$predictions, `[[`, numeric(1), "mean")
        do.call(
          rbind,
          lapply(pred_names, function(name) {
            data.frame(
              model = f$label,
              predictor = paste(name, spec$predictor_units[[name]]),
              value = x$predictor_values[[name]],
              residual = unlist(x$observed, use.names = FALSE) - fitted
            )
          })
        )
      })
    )
    plot <- ggplot2::ggplot(
      rows,
      ggplot2::aes(x = .data$value, y = .data$residual)
    ) +
      ggplot2::geom_hline(
        yintercept = 0,
        linetype = "dashed",
        color = "grey50"
      ) +
      ggplot2::geom_point(color = "#245b55", na.rm = TRUE) +
      ggplot2::facet_grid(model ~ predictor, scales = "free_x") +
      ggplot2::labs(
        x = "Recorded predictor value",
        y = paste("Observed minus fitted", spec$units),
        title = "Look for residual patterns, curvature, or omitted predictors",
        caption = join_caption(
          "Uses fitted observations across all recorded predictors; residual patterns guide model criticism, not causal identification.",
          ot_note,
          search_note
        )
      )
  } else if (view == "comparison") {
    if (is.null(x$comparison)) {
      abort_suppose("Fit an extended model before comparing models.")
    }
    data <- data.frame(
      row = seq_along(x$comparison$pointwise),
      difference = unlist(x$comparison$pointwise, use.names = FALSE)
    )
    comp_label <- if (identical(spec$comparison_type, "non_nested")) {
      "non-nested"
    } else {
      "nested"
    }
    plot <- ggplot2::ggplot(
      data,
      ggplot2::aes(x = .data$row, y = .data$difference)
    ) +
      ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
      ggplot2::geom_point(color = "#245b55") +
      ggplot2::labs(
        x = "Held-out measurement row",
        y = "Extended minus baseline log predictive score",
        title = "Which held-out observations benefit from the revised model?",
        subtitle = sprintf(
          "Total difference %.2f; approximate paired SE %.2f (%s comparison)",
          x$comparison$extended_minus_baseline,
          x$comparison$paired_se,
          comp_label
        ),
        caption = join_caption(
          "Each prediction refits without that outcome. Fixed priors and transforms; an improved LOO score is not a discovered mechanism.",
          search_note
        )
      )
  } else {
    # view == "disagreement"
    if (length(x$fits) != 2L) {
      abort_suppose(
        "Fit both a baseline and extended model before plotting model disagreement."
      )
    }
    source_predictors <- regression_spec_source_predictors(spec)
    if (is.null(focal)) {
      focal <- regression_default_focal(spec)
    } else {
      check_strings(focal, "focal")
      if (
        !length(focal) ||
          length(focal) > 2L ||
          anyDuplicated(focal) ||
          !all(focal %in% source_predictors)
      ) {
        abort_suppose(
          "Choose 1 or 2 distinct focal predictors from {.val {source_predictors}}."
        )
      }
    }
    check_count(grid_n, "grid_n", 5, if (length(focal) == 2L) 22L else 100L)
    held <- setdiff(source_predictors, focal)
    derived <- unlist(
      lapply(regression_spec_models(spec), `[[`, "derived"),
      recursive = FALSE
    )
    held <- stats::setNames(
      lapply(held, function(nm) {
        regression_reference_value(
          spec,
          derived,
          nm,
          x$predictor_values[[nm]]
        )
      }),
      held
    )
    held_note <- regression_held_caption(spec, held)
    grid_axes <- lapply(focal, function(nm) {
      limits <- range(x$predictor_values[[nm]])
      seq(limits[1], limits[2], length.out = grid_n)
    })
    names(grid_axes) <- focal
    grid_df <- if (length(focal) == 1L) {
      stats::setNames(data.frame(grid_axes[[1]]), focal)
    } else {
      expand.grid(grid_axes, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    }
    for (nm in names(held)) {
      grid_df[[nm]] <- held[[nm]]
    }
    base_fields <- regression_fit_source_predictors(x$fits[[1]])
    ext_fields <- regression_fit_source_predictors(x$fits[[2]])
    pred_base <- predict_regression(
      x,
      grid_df[base_fields],
      model = "baseline"
    )
    pred_ext <- predict_regression(
      x,
      grid_df[ext_fields],
      model = "extended"
    )
    base_mean <- vapply(pred_base$rows, `[[`, numeric(1), "mean")
    base_lo <- vapply(pred_base$rows, `[[`, numeric(1), "mean_lower")
    base_hi <- vapply(pred_base$rows, `[[`, numeric(1), "mean_upper")
    ext_mean <- vapply(pred_ext$rows, `[[`, numeric(1), "mean")
    ext_lo <- vapply(pred_ext$rows, `[[`, numeric(1), "mean_lower")
    ext_hi <- vapply(pred_ext$rows, `[[`, numeric(1), "mean_upper")
    diff_mean <- ext_mean - base_mean
    disagree_domain_note <- join_caption(
      pred_base$domain_warning,
      pred_ext$domain_warning
    )
    finite_diff <- which(is.finite(diff_mean))
    peak_i <- if (length(finite_diff)) {
      finite_diff[which.max(abs(diff_mean[finite_diff]))]
    } else {
      1L
    }
    if (length(focal) == 1L) {
      f1 <- focal[1]
      u1 <- spec$predictor_units[[f1]]
      frame <- rbind(
        data.frame(
          x = grid_df[[f1]],
          mean = base_mean,
          lower = base_lo,
          upper = base_hi,
          model = "baseline"
        ),
        data.frame(
          x = grid_df[[f1]],
          mean = ext_mean,
          lower = ext_lo,
          upper = ext_hi,
          model = "extended"
        )
      )
      plot <- ggplot2::ggplot(
        frame,
        ggplot2::aes(
          x = .data$x,
          y = .data$mean,
          color = .data$model,
          fill = .data$model,
          linetype = .data$model
        )
      ) +
        ggplot2::geom_ribbon(
          ggplot2::aes(ymin = .data$lower, ymax = .data$upper),
          alpha = 0.2,
          color = NA
        ) +
        ggplot2::geom_line(linewidth = 1) +
        ggplot2::scale_color_manual(
          values = c(baseline = "#9a4d26", extended = "#197a75")
        ) +
        ggplot2::scale_fill_manual(
          values = c(baseline = "#9a4d26", extended = "#197a75")
        ) +
        ggplot2::scale_linetype_manual(
          values = c(baseline = "dashed", extended = "solid")
        ) +
        ggplot2::labs(
          x = sprintf("%s (%s)", f1, u1),
          y = sprintf("Expected outcome (%s)", spec$units),
          title = "Where do baseline and extended predictions disagree?",
          subtitle = sprintf(
            "Peak mean disagreement: %+.3g %s (extended minus baseline) at %s = %.3g %s; bands are 90%% mean intervals",
            diff_mean[peak_i],
            spec$units,
            f1,
            grid_df[[f1]][peak_i],
            u1
          ),
          caption = join_caption(
            held_note,
            ot_note,
            disagree_domain_note,
            "Disagreement highlights where future measurements distinguish models; it does not establish a true mechanism.",
            search_note
          )
        )
    } else {
      f1 <- focal[1]
      f2 <- focal[2]
      u1 <- spec$predictor_units[[f1]]
      u2 <- spec$predictor_units[[f2]]
      surface <- data.frame(
        x = grid_df[[f1]],
        y = grid_df[[f2]],
        diff = diff_mean
      )
      obs_pts <- data.frame(
        x = x$predictor_values[[f1]],
        y = x$predictor_values[[f2]]
      )
      peak_pt <- data.frame(
        x = grid_df[[f1]][peak_i],
        y = grid_df[[f2]][peak_i]
      )
      plot <- ggplot2::ggplot(
        surface,
        ggplot2::aes(x = .data$x, y = .data$y, fill = .data$diff)
      ) +
        ggplot2::geom_tile() +
        ggplot2::geom_point(
          data = obs_pts,
          ggplot2::aes(x = .data$x, y = .data$y),
          inherit.aes = FALSE,
          shape = 21,
          fill = "white",
          color = "#222222",
          size = 1.8,
          alpha = 0.75
        ) +
        ggplot2::geom_point(
          data = peak_pt,
          ggplot2::aes(x = .data$x, y = .data$y),
          inherit.aes = FALSE,
          shape = 4,
          color = "#111111",
          size = 3.5,
          stroke = 1.2
        ) +
        ggplot2::scale_fill_gradient2(
          low = "#9a4d26",
          mid = "#f7f5f0",
          high = "#197a75",
          midpoint = 0,
          name = sprintf("Extended - baseline (%s)", spec$units)
        ) +
        ggplot2::labs(
          x = sprintf("%s (%s)", f1, u1),
          y = sprintf("%s (%s)", f2, u2),
          title = "Where do baseline and extended predictions disagree?",
          subtitle = sprintf(
            "Peak mean disagreement (X): %+.3g %s at %s = %.3g %s, %s = %.3g %s; circles mark observed settings",
            diff_mean[peak_i],
            spec$units,
            f1,
            grid_df[[f1]][peak_i],
            u1,
            f2,
            grid_df[[f2]][peak_i],
            u2
          ),
          caption = join_caption(
            held_note,
            ot_note,
            disagree_domain_note,
            "Disagreement highlights where future measurements distinguish models; it does not establish a true mechanism.",
            search_note
          )
        )
    }
  }
  plot$labels$subtitle <- wrap_label(plot$labels$subtitle, width = 80)
  plot +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}
