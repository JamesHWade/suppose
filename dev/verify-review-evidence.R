# Independent check of the saved browser output in a new offline process.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
pkgload::load_all(quiet = TRUE)
before <- read_record(file.path(args[1], "record.json"))
after <- read_record(file.path(args[3], "attached.json"))
files <- list.files(args[2], pattern = "^0[1-6]-.*\\.json$", full.names = TRUE)
stopifnot(length(files) == 6L)
packets <- lapply(files, jsonlite::read_json)
entries <- after$review_evidence
stopifnot(length(entries) == 4L, identical(packets[[1]], packets[[2]]))
for (i in seq_along(entries)) {
  e <- entries[[i]]
  expected <- packets[[c(1, 3, 4, 5)[i]]]
  stopifnot(
    identical(e$packet, expected),
    identical(e$attachment$data$role, "update"),
    identical(e$attachment$data$exposure, "explored")
  )
}
for (field in c(
  "record_id",
  "revisions",
  "observations",
  "research_designs",
  "regressions",
  "regression_assessments",
  "updates",
  "predictors"
)) {
  stopifnot(identical(before[[field]], after[[field]]))
}
rows <- lapply(entries, function(e) {
  jsonlite::parse_json(e$packet$members[[1]]$json)
})
superseded <- unlist(lapply(rows, `[[`, "supersedes"))
active <- Filter(function(r) !r$result_id %in% superseded, rows)
stopifnot(
  length(active) == 3L,
  identical(superseded, rows[[1]]$result_id),
  identical(rows[[1]]$measurement_id, rows[[2]]$measurement_id),
  identical(vapply(active, `[[`, "", "preparation"), c("P01", "P01", "P02")),
  identical(vapply(active, `[[`, numeric(1), "value"), c(49200, 49300, 50100))
)
cat(
  "4 saved versions, 3 active readings, 2 preparations. Original fit, review and observations unchanged.\n"
)
if (file.exists(file.path(args[1], "receipt.json"))) {
  scope <- jsonlite::read_json(file.path(args[1], "scope.json"))
  receipt <- jsonlite::read_json(file.path(args[1], "receipt.json"))
  matched <- do.call(
    inspect_planner_receipt,
    c(
      list(after, tail(after$research_designs, 1)[[1]]$id),
      scope,
      list(receipt = receipt)
    )
  )
  stopifnot(identical(
    matched$review_sha256,
    digest::digest(file = file.path(args[1], "review.json"), algo = "sha256")
  ))
  cat("The original receipt still verifies offline after reprocessing.\n")
}
