# Inspect the downloaded record independently of the browser. Supply the
# walkthrough 7 directory and the directory written by verify-batches.cjs.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2L)
pkgload::load_all(quiet = TRUE)
before <- read_record(file.path(args[1], "browser", "attached.json"))
after <- read_record(file.path(args[2], "reviewed.json"))
entries <- after$batch_reviews
stopifnot(
  after$schema_version == 21,
  length(entries) == 3,
  identical(
    vapply(entries, function(e) e$choice, ""),
    c("split", "stop", "low-6")
  ),
  identical(
    entries[[1]]$reason,
    "Both ovens are ready. I want a direct comparison."
  ),
  identical(entries[[2]]$comparison$recommended, "stop"),
  identical(entries[[3]]$comparison$recommended, c("low-6", "high-6"))
)
d <- entries[[1]]$comparison
split <- d$rows[[5]]
stopifnot(
  identical(d$recommended, c("low-6", "high-6")),
  abs(d$rows[[3]]$net - 0.12070066) < 1e-8,
  abs(split$net - 0.11826761) < 1e-8,
  all(split$temperature == c(140, 160)),
  all(split$repeats == c(3, 3)),
  split$gap > 1.96 * split$gap_se,
  d$simulations == 100000,
  identical(d$plan_id, before$research_designs[[1]]$id)
)
prior <- after
prior$batch_reviews <- NULL
prior$schema_version <- before$schema_version
stopifnot(identical(before, prior))
receipt <- jsonlite::read_json(file.path(args[1], "receipt.json"))
scope <- jsonlite::read_json(file.path(args[1], "scope.json"))
linked <- do.call(
  inspect_planner_receipt,
  c(list(after, d$plan_id), scope, list(receipt = receipt))
)
stopifnot(identical(
  linked$review_sha256,
  digest::digest(file = file.path(args[1], "review.json"), algo = "sha256")
))
cat(
  "Three separate choices survived. The original record and planner receipt still match.\n"
)
cat(sprintf(
  "Paired lead %.7f, Monte Carlo SE %.7f.\n",
  split$gap,
  split$gap_se
))
