history_assessment <- function(result) {
  old <- result$original
  new <- result$correction
  if (result$status == "none") {
    return("No correction was recorded.")
  }
  if (is.null(new)) {
    return(
      "The correction could not be verified. Reassessment needs the corrected evidence."
    )
  }
  if (old$original_acceptance != new$corrected_acceptance) {
    return("Reassess the choice. The correction changed method acceptance.")
  }
  assignments <- !is.null(result$missing) && !is.null(result$corrected)
  if (
    old$original_resolution_b != new$corrected_resolution_b ||
      (assignments && !setequal(result$missing, result$corrected))
  ) {
    return(
      "Reassess the choice. The evidence changed even though method acceptance stayed the same."
    )
  }
  if (!assignments) {
    return(
      "Resolution and acceptance are unchanged. Check the missing assignments before ruling out reassessment."
    )
  }
  "The reported criteria are unchanged. They give no new reason to reassess the choice."
}

history_workspace <- function(state, ns, saved) {
  t <- shiny::tags
  if (is.null(state)) {
    return(NULL)
  }
  if (state$status %in% c("live", "saved")) {
    result <- state$result
    live <- state$status == "live"
    return(t$div(
      class = "study-grid",
      t$section(
        class = "sheet",
        t$span(
          class = "eyebrow",
          if (live) "Verified at selection" else "Offline copy"
        ),
        t$h2("Original choice"),
        decision_history_summary(
          result$original,
          result$correction,
          review = result
        ),
        t$p(
          if (live) {
            "The planner confirmed access and the decision matched its receipt. The evidence service checked the original records."
          } else {
            paste(
              "Offline review. The decision matches the enclosed receipt.",
              "The file checks for accidental edits. Live access and source records were not checked."
            )
          }
        )
      ),
      t$aside(
        class = "sheet next-step",
        t$h2("Does the choice need another look?"),
        t$p(role = "status", history_assessment(result)),
        decision_history_timing(result$original, expanded = TRUE),
        if (live) workspace_button("history", "Refresh history"),
        if (live) {
          shiny::downloadButton(
            ns("offline"),
            "Save investigation for offline review"
          )
        }
      )
    ))
  }
  t$div(
    class = "study-grid",
    t$section(
      class = "sheet",
      t$h2("Decisions in this investigation"),
      if (state$status == "index" && length(state$items)) {
        shiny::tagList(
          t$p(
            "Select a preview to check the original evidence and look for a correction."
          ),
          lapply(seq_along(state$items), function(i) {
            item <- state$items[[i]]
            scope <- item$receipt$scope
            workspace_button(
              "select-history",
              t$span(
                t$strong(decision_option(item$choice)),
                t$small(sprintf(
                  "Campaign revision %d \u00b7 %s \u00b7 Decision revision %d",
                  scope$campaign_revision,
                  scope$action_id,
                  scope$decision_revision
                )),
                t$span(item$reason)
              ),
              as.character(i),
              state$key,
              class = "option history-preview"
            )
          }),
          if (!is.null(state$cursor)) {
            workspace_button(
              "more-history",
              "Show older decisions",
              key = state$key
            )
          }
        )
      } else {
        t$p(
          role = "status",
          switch(
            state$status,
            offline = "Offline. There is no live history link for this investigation.",
            index = "No decisions have been recorded for this campaign yet.",
            unavailable = "Access denied or history unavailable. Check your connection and campaign access.",
            mismatch = "History mismatch. The investigation, campaign or decision could not be verified."
          )
        )
      },
      workspace_button("history", "Refresh history")
    ),
    t$aside(
      class = "sheet next-step",
      t$h2("Other ways to review"),
      if (saved) workspace_button("offline-review", "View saved offline copy"),
      t$details(
        t$summary("Examples and local reports"),
        workspace_button("demo", "Try the chromatography example"),
        workspace_button("report", "Open a local report in Record")
      )
    )
  )
}
