workspace_design <- function(x, threshold) {
  values <- coating_design_values(x)
  values$threshold <- threshold
  values$preference <- sprintf(
    "Require %g MPa more for protocol B under linear utility.",
    threshold
  )
  research_design_form_preview(x, values)
}

workspace_batches <- function(x, setups) {
  plan <- workspace_latest(x$research_designs)
  compare_batches(
    x,
    plan$id,
    plan$design$threshold,
    0.01,
    "MPa",
    list(temperature = c(140, 160), repeats = c(3, 3), cost = 0.01 * setups),
    simulations = 100000
  )
}

workspace_label <- function(choice) {
  switch(
    choice,
    "low-6" = "6 at 140 \u00b0C",
    "high-6" = "6 at 160 \u00b0C",
    "split" = "3 at each",
    none = "Stop for now",
    stop = "Stop",
    choice
  )
}

workspace_switch <- function(action, labels, values, selected) {
  shiny::tags$div(
    class = "segments",
    lapply(seq_along(labels), function(i) {
      workspace_button(
        action,
        labels[i],
        as.character(values[i]),
        pressed = values[i] == selected
      )
    })
  )
}

workspace_decision <- function(d, editable) {
  t <- shiny::tags
  estimate <- d$current$contrast_mean
  threshold <- d$threshold
  lo <- min(6, floor(estimate), floor(threshold))
  hi <- max(9, ceiling(estimate), ceiling(threshold))
  position <- function(v) sprintf("left:%.4f%%", 100 * (v - lo) / (hi - lo))
  measure <- length(d$recommended) > 0
  shiny::tagList(
    t$div(
      class = "spread",
      t$h2("How much stronger must it be?"),
      if (editable) {
        workspace_switch("threshold", c("7 MPa", "8 MPa"), 7:8, threshold)
      } else {
        t$span(class = "badge-study", sprintf("Saved \u00b7 %g MPa", threshold))
      }
    ),
    t$p("Minimum gain needed to choose 160 \u00b0C over 140 \u00b0C."),
    t$div(
      class = "scale-study",
      t$span(
        class = "estimate",
        style = position(estimate),
        t$b(sprintf("Estimate %.3f MPa", estimate))
      ),
      t$span(
        class = "need",
        style = position(threshold),
        t$b(sprintf("Need %g MPa", threshold))
      ),
      t$small(lo),
      t$small(hi)
    ),
    t$hr(),
    t$div(
      role = "status",
      t$span(
        class = "eyebrow",
        if (measure) "Measure again" else "Stop for now"
      ),
      t$h2(
        if (measure) {
          "Another batch is worthwhile."
        } else if (estimate >= threshold) {
          "Keep the hotter cure for now."
        } else {
          "Keep the cooler cure for now."
        }
      ),
      t$p(
        if (measure) {
          paste0(
            "Best net value after costs from ",
            paste(
              vapply(d$recommended, workspace_label, ""),
              collapse = " or "
            ),
            "."
          )
        } else {
          "Another batch costs more than its expected benefit."
        }
      )
    ),
    t$details(
      t$summary("How the recommendation works"),
      t$p(d$rationale),
      t$p(paste(
        "Model",
        d$model,
        "with independent preparation noise. Net values in MPa equivalent."
      )),
      lapply(d$candidates, function(r) {
        t$p(sprintf(
          "%s \u00b7 %+.5f after %.5f cost",
          workspace_label(r$candidate_id),
          r$net_benefit,
          r$cost
        ))
      })
    )
  )
}

workspace_options <- function(d, selected) {
  t <- shiny::tags
  ids <- if (is.null(d$rows)) {
    c("low-6", "high-6", "none")
  } else {
    c("low-6", "high-6", "split", "stop")
  }
  lapply(ids, function(id) {
    row <- Filter(function(r) r$id == id, d$rows)
    workspace_button(
      "choose",
      shiny::tagList(
        t$span(class = "dot"),
        if (length(row)) {
          r <- row[[1]]
          colors <- if (id == "stop") {
            rep("empty", 6)
          } else {
            ifelse(rep(r$temperature, r$repeats) == 140, "cool", "hot")
          }
          t$span(
            class = "beads",
            `aria-hidden` = "true",
            lapply(colors, function(color) t$i(class = color))
          )
        },
        t$strong(workspace_label(id)),
        if (length(row) && id %in% d$recommended) {
          t$span(
            class = "badge-study",
            if (length(d$recommended) > 1) "Tied" else "Best"
          )
        },
        if (length(row)) t$b(class = "net", sprintf("%+.5f", row[[1]]$net))
      ),
      id,
      d$id,
      "option",
      identical(id, selected)
    )
  })
}

workspace_scores <- function(d, selected) {
  t <- shiny::tags
  shiny::tagList(
    t$div(
      class = "spread",
      t$h2("Complete batches"),
      t$span(class = "badge-study", "6 preparations")
    ),
    t$div(
      class = "spread",
      t$p(sprintf("Required gain %g MPa", d$threshold)),
      t$p("Net value \u00b7 MPa equivalent")
    ),
    t$div(
      class = "mobile-cost",
      t$strong("Split cost"),
      workspace_switch(
        "setups",
        c("One setup", "Two setups"),
        1:2,
        round(d$rows[[5]]$cost / 0.01)
      )
    ),
    workspace_options(d, selected),
    t$p(
      role = "status",
      class = "takeaway",
      if (d$uncertain) {
        "The ranking is unresolved at this precision."
      } else {
        paste(
          "Best after costs",
          paste(vapply(d$recommended, workspace_label, ""), collapse = " or ")
        )
      }
    ),
    t$details(
      t$summary("How certain is the ranking?"),
      t$p(sprintf(
        "100,000 shared cases. Noise SD %.3f MPa. The ranking is unresolved within 1.96 standard errors. The table includes smaller batches.",
        d$noise_sd
      )),
      t$div(class = "table-study", batch_table(d, TRUE))
    ),
    t$details(
      t$summary("All benefits and costs"),
      t$div(class = "table-study", batch_table(d))
    )
  )
}

workspace_review <- function(ns, d, selected, reviewing, batch) {
  t <- shiny::tags
  if (reviewing) {
    return(shiny::tagList(
      t$h2(workspace_label(selected)),
      t$p(
        if (
          selected %in%
            d$recommended ||
            (!batch && !length(d$recommended) && selected == "none")
        ) {
          "Matches the recommendation."
        } else {
          "You are choosing a different option. Explain the tradeoff."
        }
      ),
      shiny::textAreaInput(
        ns("reason"),
        "Why choose this option?",
        width = "100%",
        rows = 2
      ),
      shiny::checkboxInput(
        ns("confirmed"),
        "I reviewed feasibility, costs, independent preparations and model limitations."
      ),
      workspace_button(
        "commit",
        if (batch) "Save batch review" else "Save decision",
        key = d$id,
        class = "primary"
      ),
      workspace_button("cancel", "Back"),
      t$p("Saves here only. Nothing is shared or scheduled.")
    ))
  }
  shiny::tagList(
    if (!batch) {
      shiny::tagList(
        t$span(class = "eyebrow", "Your next measurement"),
        t$h2("Choose one option"),
        workspace_options(d, selected),
        t$p(sprintf(
          "Best net value %.5f MPa equivalent. Stopping costs nothing.",
          max(0, vapply(d$candidates, function(r) r$net_benefit, numeric(1)))
        ))
      )
    },
    if (is.null(selected)) {
      t$p("Select one option to review.")
    } else {
      t$p(paste("Selected", workspace_label(selected)))
    },
    t$button(
      type = "button",
      class = "primary full",
      disabled = if (is.null(selected)) NA,
      `data-study` = "review",
      `data-key` = d$id,
      "Review choice",
      shiny::icon("arrow-right")
    )
  )
}
