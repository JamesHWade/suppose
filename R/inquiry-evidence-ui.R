# No model or file-supplied HTML. All actions ask the server to read its record
# again. Only an explicit interaction can set the next turn's exploration.
evidence_button <- function(view, label, staffed = NULL) {
  shiny::tags$button(
    type = "button",
    class = "evidence-action",
    `data-view` = view,
    `data-staffed` = staffed,
    label
  )
}

evidence_table <- function(head, rows) {
  t <- shiny::tags
  t$table(
    t$thead(t$tr(lapply(head, function(x) t$th(scope = "col", x)))),
    t$tbody(lapply(rows, function(row) {
      t$tr(t$th(scope = "row", row[[1]]), lapply(row[-1], t$td))
    }))
  )
}

evidence_number <- function(x, digits = 2) {
  if (is.null(x)) {
    return("\u2014")
  }
  sprintf("%.*f", digits, x)
}

staffing_pct <- function(p) {
  if (is.null(p)) "unknown" else sprintf("%g%%", p * 100)
}

# Launch scores are affine in staffing probability. Plot the endpoints and
# mark the cases being compared. No interpolation of sampled model estimates.
staffing_plot <- function(z) {
  t <- shiny::tags
  score <- function(p) {
    unlist(migration_actions(z$adoption, p, z$preferences)$points)
  }
  left <- score(0)
  right <- score(1)
  bounds <- range(left, right)
  y <- function(v) 128 - (v - bounds[1]) / diff(bounds) * 106
  x <- function(p) 58 + 280 * p
  mark <- function(p, preview = FALSE) {
    if (is.null(p)) {
      return(NULL)
    }
    t$g(
      t$line(
        x1 = x(p),
        x2 = x(p),
        y1 = 12,
        y2 = 133,
        stroke = "#77687c",
        'stroke-dasharray' = "3 4"
      ),
      t$circle(
        cx = x(p),
        cy = y(score(p)["launch"]),
        r = 4.8,
        fill = if (preview) "#633b83" else "white",
        stroke = if (preview) "white" else "#633b83",
        'stroke-width' = 1.6
      )
    )
  }
  gap <- right["launch"] - right["pilot"]
  delta <- right["launch"] - left["launch"]
  threshold <- if (delta > 0) 1 - gap / delta
  caption <- if (!is.null(threshold) && threshold > 0 && threshold < 1) {
    sprintf(
      "Pilot leads below %.1f%% staffing confidence. Launch leads above it.",
      100 * threshold
    )
  } else if (left["launch"] > left["pilot"]) {
    "Launch leads throughout the staffing range."
  } else {
    "Compare the scores across the full staffing range."
  }
  t$figure(
    t$figcaption(caption),
    if (!is.null(z$preview)) {
      t$small(
        if (!is.null(z$saved$staffed)) {
          paste0("\u25cb Saved ", staffing_pct(z$saved$staffed), "   ")
        },
        paste0("\u25cf Preview ", staffing_pct(z$preview$staffed))
      )
    },
    t$svg(
      viewBox = "0 0 365 160",
      role = "img",
      'aria-label' = paste(
        "Expected utility points by staffing confidence.",
        caption
      ),
      lapply(c(bounds, if (min(abs(y(bounds) - y(0))) > 14) 0), function(v) {
        t$text(x = 51, y = y(v) + 4, 'text-anchor' = "end", sprintf("%.3g", v))
      }),
      lapply(c(0, 0.25, 0.5, 0.75, 1), function(p) {
        t$text(x = x(p), y = 151, 'text-anchor' = "middle", staffing_pct(p))
      }),
      t$line(x1 = x(0), x2 = x(1), y1 = y(0), y2 = y(0), stroke = "#b3a6b5"),
      t$line(
        x1 = x(0),
        x2 = x(1),
        y1 = y(left["pilot"]),
        y2 = y(right["pilot"]),
        stroke = "#007667",
        'stroke-dasharray' = "6 3",
        'stroke-width' = 2.5
      ),
      t$line(
        x1 = x(0),
        x2 = x(1),
        y1 = y(left["launch"]),
        y2 = y(right["launch"]),
        stroke = "#633b83",
        'stroke-width' = 2.5
      ),
      mark(z$saved$staffed),
      mark(z$preview$staffed, TRUE)
    ),
    t$small(
      t$b(class = "launch-line", "Launch"),
      " \u00b7 ",
      t$b(class = "pilot-line", "Pilot"),
      " \u00b7 Defer earns 0 points"
    )
  )
}

staffing_ui <- function(z) {
  t <- shiny::tags
  case <- function(label, d) {
    p <- d$current$points
    list(
      paste(label, staffing_pct(d$staffed)),
      evidence_number(p$launch),
      evidence_number(p$pilot)
    )
  }
  scenarios <- list(case("Saved", z$saved))
  if (!is.null(z$preview)) {
    scenarios[[2]] <- case("Preview", z$preview)
  }
  p <- z$preview$staffed %||% z$saved$staffed
  shiny::tagList(
    t$h3("What would change the choice?"),
    staffing_plot(z),
    evidence_table(c("Staffing", "Launch", "Pilot"), scenarios),
    t$small(sprintf(
      "Expected points with a %g-point penalty for launching short of staff. Staffing is an assumption, independent of demand.",
      z$preferences$penalty
    )),
    t$div(
      class = "evidence-range",
      t$label(
        t$span("Try a staffing assumption"),
        t$output(staffing_pct(p %||% 0.5)),
        t$input(
          type = "range",
          min = 0,
          max = 100,
          step = "1",
          value = 100 * (p %||% 0.5)
        )
      ),
      evidence_button("compare", "Compare")
    ),
    evidence_button("checks", "Is a check worth it?", z$preview$staffed)
  )
}

checks_ui <- function(z) {
  t <- shiny::tags
  d <- z$preview %||% z$saved
  relative <- !is.null(z$preview)
  labels <- c(
    "Check",
    if (relative) "Saved gain",
    if (relative) "Preview gain" else "Gain",
    "Hours"
  )
  rows <- lapply(names(d$rows), function(k) {
    row <- d$rows[[k]]
    list(
      migration_names(k),
      if (relative) evidence_number(z$saved$rows[[k]]$gross) else NULL,
      evidence_number(row$gross),
      paste0(row$hours, if (!row$feasible) " (over budget)")
    )
  })
  if (!relative) {
    rows <- lapply(rows, function(row) row[-2])
  }
  shiny::tagList(
    t$h3("What could we learn?"),
    if (is.null(d$current)) {
      t$p(
        "No staffing assumption was saved. Gains are unavailable until you try one."
      )
    },
    t$p(paste0(
      if (relative) {
        if (is.null(z$saved$staffed)) {
          "Preview at "
        } else {
          paste0("Saved at ", staffing_pct(z$saved$staffed), ". Preview at ")
        }
      } else if (!is.null(d$staffed)) {
        "Staffing confidence is "
      },
      if (!is.null(d$staffed)) paste0(staffing_pct(d$staffed), ". "),
      sprintf("%g staff hours available.", z$design$hours)
    )),
    evidence_table(labels, rows),
    if (!is.null(z$preferences$points_per_hour)) {
      shiny::tagList(
        evidence_table(
          c("Check", "Cost", if (relative) "Saved net", "Net"),
          lapply(names(d$rows), function(k) {
            row <- d$rows[[k]]
            c(
              migration_names(k),
              evidence_number(row$cost),
              if (relative) evidence_number(z$saved$rows[[k]]$net),
              evidence_number(row$net)
            )
          })
        ),
        if (relative) t$p(t$b("Saved "), migration_conclusion(z$saved)),
        t$p(if (relative) t$b("Preview "), migration_conclusion(d))
      )
    },
    t$small(
      "Gain is the expected improvement in utility points before costs. ",
      if (is.null(z$preferences$points_per_hour)) {
        "No hourly price was saved, so there is no net ranking."
      } else {
        sprintf(
          "The saved cost is %g %s per hour. Cost and net gain are in utility points.",
          z$preferences$points_per_hour,
          if (z$preferences$points_per_hour == 1) "point" else "points"
        )
      }
    ),
    if (!is.null(d$signals)) {
      t$p(
        "Either staffing check could give these signals. ",
        paste0(
          paste(
            vapply(
              d$signals,
              function(s) {
                sprintf(
                  "%s (%s) \u2192 %s",
                  s$label,
                  staffing_pct(round(s$probability, 4)),
                  migration_names(s$best)
                )
              },
              ""
            ),
            collapse = ". "
          ),
          "."
        )
      )
    },
    evidence_button("staffing", "Explore staffing", z$preview$staffed)
  )
}

evidence_review_ui <- function(z) {
  t <- shiny::tags
  r <- z$review
  shiny::tagList(
    t$h3(
      if (z$view == "migration" && identical(r$action, "defer")) {
        "Defer the launch"
      } else {
        r$label
      }
    ),
    t$p(class = "evidence-reason", r$reason),
    t$small(
      r$author,
      " \u00b7 ",
      substr(r$created_at, 1, 10),
      " \u00b7 Review ",
      z$number
    ),
    if (!is.null(z$previous)) {
      t$p(
        class = "evidence-before",
        t$b("Previously \u00b7 ", z$previous$label),
        " \u2014 ",
        z$previous$reason,
        paste0(" (", z$previous$author, ")")
      )
    },
    switch(
      z$view,
      migration = shiny::tagList(
        t$p(
          if (!is.null(z$saved$current)) {
            shiny::tagList(
              "At ",
              staffing_pct(z$saved$staffed),
              " staffing confidence, the best immediate action without another check was ",
              t$b(paste0(migration_names(z$saved$current$best), ". "))
            )
          } else {
            "No staffing probability was saved. "
          },
          sprintf(
            "The pilot recorded %d paid orders from %d accounts. It measured demand. Staffing remains an assumption.",
            z$pilot$events,
            z$pilot$trials
          )
        ),
        if (
          !is.null(z$preferences$points_per_hour) ||
            z$saved$status == "infeasible"
        ) {
          t$p(migration_conclusion(z$saved))
        },
        evidence_button("staffing", "What could change this?"),
        evidence_button("checks", "Compare checks")
      ),
      batch = shiny::tagList(
        if (!is.null(z$source_plan)) {
          t$p(
            "This batch used an earlier plan. ",
            z$source_plan$label,
            ". ",
            z$source_plan$reason,
            " (",
            z$source_plan$author,
            ")"
          )
        },
        if (isTRUE(z$has_readings)) {
          evidence_button("readings", "Inspect readings")
        },
        evidence_button("alternatives", "Compare batches"),
        evidence_button(
          "plan",
          if (is.null(z$source_plan)) {
            "Show the study plan"
          } else {
            "Show the latest plan"
          }
        )
      ),
      plan = shiny::tagList(
        if (isTRUE(z$has_batches)) {
          evidence_button("batch", "Show the batch decision")
        },
        if (isTRUE(z$has_readings) && is.null(z$readings)) {
          evidence_button("readings", "Inspect readings from earlier plans")
        },
        if (!is.null(z$readings)) {
          shiny::tagList(
            t$p("Attached after review \u00b7 ", z$readings),
            evidence_button("readings", "Inspect readings")
          )
        },
        evidence_button("candidates", "Compare designs")
      )
    )
  )
}

evidence_comparison_ui <- function(z) {
  t <- shiny::tags
  batch <- z$view == "alternatives"
  d <- z$comparison
  rows <- lapply(z$rows, function(r) {
    label <- if (batch) batch_label(r) else r$candidate_id
    if (identical(r$eligible, FALSE)) {
      label <- paste(
        label,
        if (isFALSE(r$feasible)) "(infeasible)" else "(ineligible)"
      )
    }
    list(
      label,
      evidence_number(r$benefit, 5),
      evidence_number(r$cost, 5),
      evidence_number(if (batch) r$net else r$net_benefit, 5)
    )
  })
  top <- if (batch) {
    vapply(Filter(function(r) r$id %in% d$recommended, z$rows), batch_label, "")
  } else {
    d$recommended
  }
  shiny::tagList(
    t$h3("The saved comparison"),
    t$p(
      "Chosen \u00b7 ",
      t$b(z$review$label),
      if (
        !batch && z$review$choice != "none" && z$review$choice != z$review$label
      ) {
        paste0(" (", z$review$choice, ")")
      }
    ),
    if (!length(top) && !is.null(d$no_design_reason)) t$p(d$no_design_reason),
    if (isTRUE(d$uncertain)) {
      t$p("The simulation could not resolve the ranking.")
    } else if (length(top)) {
      t$p("Model recommendation \u00b7 ", paste(top, collapse = " or "))
    },
    evidence_table(
      c(if (batch) "Batch" else "Design", "Gain", "Cost", "Net"),
      rows
    ),
    t$small(
      "Values in ",
      d$cost_units %||% d$loss_units,
      ". A dash means unavailable."
    ),
    evidence_button(if (batch) "batch" else "plan", "Show the reason")
  )
}

inquiry_evidence_ui <- function(z) {
  t <- shiny::tags
  t$section(
    class = "inquiry-evidence",
    'data-basis' = z$basis,
    'data-result' = z$view,
    t$div(
      class = "evidence-source",
      z$record_id,
      " \u00b7 ",
      if (!is.null(z$preview)) {
        "Temporary comparison"
      } else {
        switch(
          z$view,
          claim = "Interpretation",
          readings = "Reported measurements",
          plan = "Saved plan",
          "Saved decision"
        )
      }
    ),
    if (isFALSE(z$matches_current_claim)) {
      t$p(
        "The claim has since changed. This comparison uses the reviewed version."
      )
    },
    switch(
      z$view,
      claim = shiny::tagList(
        inquiry_fields(z$claim),
        t$p(
          z$claim$author,
          " \u00b7 Revision ",
          z$revision,
          if (z$reviewed) " \u00b7 Reviewed" else " \u00b7 Unreviewed"
        )
      ),
      staffing = staffing_ui(z),
      checks = checks_ui(z),
      readings = lapply(z$groups, function(group) {
        shiny::tagList(
          t$h3(group$summary),
          t$small(
            "Plan ",
            group$review,
            " \u00b7 ",
            substr(group$review_id, 1, 8)
          ),
          evidence_table(
            c("Preparation", "Reading", "Strength", "Status"),
            lapply(group$versions, function(r) {
              list(
                r$preparation,
                r$reading,
                if (is.null(r$value)) {
                  "Missing"
                } else {
                  sprintf("%g MPa", r$value / 1000)
                },
                if (!r$active) {
                  "Superseded"
                } else if (!is.null(r$supersedes)) {
                  "Corrected"
                } else {
                  "Active"
                }
              )
            })
          ),
          lapply(group$versions, function(r) {
            if (!is.null(r$supersedes)) {
              t$p(
                paste0(r$preparation, " / ", r$reading, " correction. "),
                r$explanation
              )
            }
          }),
          t$small("Repeated readings from one preparation count once.")
        )
      }),
      candidates = ,
      alternatives = evidence_comparison_ui(z),
      evidence_review_ui(z)
    )
  )
}
