# Synthetic client for an optional planner. The caller supplies a private
# directory with scope.json from an authorized read. No network access here.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L, args[1] %in% c("prepare", "inspect"))
pkgload::load_all(quiet = TRUE)
path <- function(name) file.path(args[2], name)
scope <- jsonlite::read_json(path("scope.json"))
record_path <- path("record.json")
review_path <- path("review.json")
if (args[1] == "prepare") {
  stopifnot(!file.exists(review_path))
  x <- suppose_worked_example("regression", seed = 1)
  plan <- design_regression(
    x,
    tail(x$regressions, 1)[[1]]$id,
    data.frame(
      candidate_id = c("low-1", "high-1", "low-6", "high-6"),
      temperature = c(140, 160, 140, 160),
      duration = 60,
      repeats = c(1, 1, 6, 6),
      cost = 0.01,
      feasible = TRUE
    ),
    data.frame(temperature = c(140, 160), duration = 60),
    purpose = "decide",
    threshold = 8,
    max_units = 6,
    rationale = "Compare independent preparations after 60 minutes.",
    preference = "Require 8 MPa more strength for the hotter protocol."
  )
  stopifnot(setequal(plan$recommended, c("low-6", "high-6")))
  reviewed <- record_research_design(
    x,
    plan,
    "low-6",
    "Synthetic reviewer",
    "Prefer the cooler setting in a tie.",
    TRUE
  )
  write_record(reviewed, record_path)
  request <- do.call(
    planner_review,
    c(list(reviewed, tail(reviewed$research_designs, 1)[[1]]$id), scope)
  )
  writeBin(charToRaw(request$review_json), review_path)
  cat(request$review_sha256, "\n")
} else {
  x <- read_record(record_path)
  entry <- tail(x$research_designs, 1)[[1]]
  receipt <- jsonlite::read_json(path("receipt.json"))
  matched <- do.call(
    inspect_planner_receipt,
    c(list(x, entry$id), scope, list(receipt = receipt))
  )
  stopifnot(
    identical(
      matched$review_sha256,
      digest::digest(file = review_path, algo = "sha256")
    ),
    identical(entry$choice, "low-6"),
    setequal(entry$design$recommended, c("low-6", "high-6")),
    identical(read_record(record_path), x)
  )
  cat(
    "Recovered the link for low-6. Both recommendations remain in the record.\n"
  )
}
