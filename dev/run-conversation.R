# A portable, reviewed record in the real workbench. No provider required.
# Run from the package root with Rscript --vanilla dev/run-conversation.R
pkgload::load_all(quiet = TRUE)

conversation_example <- function() {
  x <- suppose_worked_example("migration")
  d <- compare_migration(
    x,
    penalty = 30,
    hours = 2,
    points_per_hour = NULL,
    author = "Tutorial product lead",
    reason = "Reward reach, cover pilot setup and protect against overbooking.",
    staffed = 0.9
  )
  record_migration_choice(
    x,
    d,
    choice = "none",
    action = "defer",
    author = "Operations reviewer",
    reason = "Wait for the staffing review on Friday before promising any slots.",
    reviewed = TRUE
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  study <- if (length(args)) args[[1L]] else conversation_example()
  shiny::runApp(
    suppose_app(study),
    host = "127.0.0.1",
    port = as.integer(Sys.getenv("SUPPOSE_DEMO_PORT", "19467")),
    launch.browser = FALSE
  )
}
