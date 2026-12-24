#' Install the package's Rapp launcher
#'
#' For an isolated package environment, use the external `ir tool install`
#' command instead. This helper installs a launcher using the current R library.
#' @param destdir Destination directory for the executable launcher.
#' @return The result of [Rapp::install_pkg_cli_apps()], invisibly.
#' @export
install_suppose_cli <- function(destdir = NULL) {
  invisible(Rapp::install_pkg_cli_apps("suppose", destdir = destdir))
}

#' Summarize a record as plain data
#'
#' Collects a record's identity, its latest interpretation, judgments and
#' computed prediction summary, and every retained collection, as plain lists
#' ready for [jsonlite::toJSON()]. `suppose inspect --json` prints this summary.
#' @param x An elicitation record.
#' @return A named list of plain data. Collections the record doesn't contain
#'   are `NULL` or empty.
#' @export
record_summary <- function(x) {
  validate_record(x)
  e <- utils::tail(x$revisions, 1)[[1]]
  list(
    record_id = x$record_id,
    revisions = length(x$revisions),
    latest = e$prediction$summary,
    interpretation = plain(e$claim),
    judgments = plain(e$judgments),
    model_references = plain(x$model_references),
    review = plain(e$acceptance),
    observations = plain(x$observations),
    updates = plain(x$updates),
    analyses = plain(lapply(x$analyses, analysis_view)),
    commitments = plain(x$commitments),
    assessments = plain(x$assessments),
    sensitivities = plain(x$sensitivities),
    model_extensions = plain(x$model_extensions),
    predictor_datasets = plain(x$predictors),
    regressions = plain(x$regressions),
    regression_search_history = plain(regression_search_history(x)),
    research_designs = plain(x$research_designs),
    regression_tests = plain(regression_test_inventory(x)),
    regression_test_data = plain(x$regression_test_data),
    regression_sensitivities = plain(x$regression_sensitivities),
    model_worlds = lapply(x$model_worlds, world_inventory),
    model_implications = plain(x$model_implications),
    projections = plain(x$projections),
    projection_choices = plain(x$projection_choices),
    artifacts = artifact_inventory(x),
    cohorts = plain(x$cohorts),
    rates = plain(x$rates),
    forecasts = plain(x$forecasts),
    forecast_assessments = plain(x$forecast_assessments)
  )
}
