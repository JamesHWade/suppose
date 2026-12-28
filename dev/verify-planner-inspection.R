# Two independent synthetic questions. Read only local JSON from measure-service.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1L) {
  stop("Run Rscript dev/verify-planner-inspection.R /path/to/measure-service")
}
source_dir <- normalizePath(args[[1]], mustWork = TRUE)
pkgload::load_all(quiet = TRUE)

# Recover an external decision for review. This fixture checks a known report,
# without implementing a second measurement registry or a general JSON verifier.
inspect <- function(request, report) {
  d <- report$decision
  scope <- request$receipt$scope
  review <- request$review
  old <- d$evidence
  new <- report$correction
  member <- old$members[[1]]
  replacement <- new$members[[1]]
  stopifnot(
    identical(review$permitted_operation, "inspect"),
    identical(review$intent_revision, scope$intent_revision),
    identical(d$version, "measurement-decision/2"),
    identical(d$scope, scope),
    identical(report$decision_sha256, request$receipt$decision_sha256),
    identical(d$origin, "simulator_latent"),
    identical(d$policy, "require-all-analytes/1"),
    identical(d$choice, "review_evidence"),
    d$choice %in% d$alternatives,
    d$remaining_min == 12,
    length(d$inputs) == 1L,
    length(old$members) == 1L,
    length(new$members) == 1L,
    d$inputs[[1]]$observation_id == member$observation_id,
    old$contract_id == new$contract_id,
    old$snapshot_id != new$snapshot_id,
    old$snapshot_sha256 != new$snapshot_sha256,
    member$observation_id != replacement$observation_id,
    member$attempt_id == replacement$attempt_id,
    member$attempt_revision == replacement$attempt_revision,
    report$original_result == report$supersedes_result,
    report$original_result != report$corrected_result,
    report$intended[[1]]$unit == "min",
    report$actual[[1]]$unit == "min",
    report$intended[[1]]$value == review$intended_min,
    report$actual[[1]]$value == 9,
    report$original_resolution_b >= review$minimum_resolution,
    report$corrected_resolution_b == 0,
    report$original_acceptance == "unknown",
    report$corrected_acceptance == "not_accepted"
  )
  list(question = review$question, decision = d, later_evidence = new)
}

request <- jsonlite::read_json("dev/planner-review.json")
path <- file.path(source_dir, "docs", "reference-data", "decision-history.json")
stopifnot(identical(
  digest::digest(file = path, algo = "sha256"),
  request$receipt$report_sha256
))
report <- jsonlite::read_json(path)
# Both installed parts must reassemble the exact service report. In particular,
# a later result cannot be substituted when the decision is first opened.
parts <- c(
  decision_example_read("original"),
  decision_example_read("correction")
)
stopifnot(
  length(parts) == length(report),
  identical(parts[names(report)], report)
)
view <- inspect(request, report)
stopifnot(
  identical(view$decision, report$decision),
  identical(view$later_evidence, report$correction),
  identical(request, jsonlite::read_json("dev/planner-review.json")),
  identical(report, jsonlite::read_json(path))
)
for (field in c(
  "planner",
  "campaign_revision",
  "intent_revision",
  "decision_id"
)) {
  other <- request
  other$receipt$scope[[field]] <- "different"
  stopifnot(inherits(try(inspect(other, report), silent = TRUE), "try-error"))
}
cat(
  "Simulated chromatography review preserved the original snapshot and later correction.\n"
)

# Recalculate the coating options with the local model. The external fixture
# supplies reference values only. No chromatography result enters this model.
fixture <- jsonlite::read_json(file.path(
  source_dir,
  "examples",
  "coating_decision.json"
))
stopifnot(
  identical(fixture$version, "coating-decision/v1"),
  identical(fixture$outcome_unit, "MPa"),
  fixture$preparations_available == 6,
  identical(
    vapply(fixture$cases, `[[`, "", "id"),
    c("estimate-free", "estimate-costly", "decide-7", "decide-8")
  )
)
record <- suppose_worked_example("regression", seed = 1)
regression <- tail(record$regressions, 1)[[1]]
contrast <- data.frame(temperature = c(140, 160), duration = c(60, 60))
candidates <- data.frame(
  candidate_id = c("low-1", "high-1", "low-6", "high-6"),
  temperature = c(140, 160, 140, 160),
  duration = 60,
  repeats = c(1, 1, 6, 6),
  feasible = TRUE
)
for (case in fixture$cases) {
  deciding <- case$purpose == "decide"
  candidates$cost <- case$total_cost
  plan <- design_regression(
    record,
    regression$id,
    candidates,
    contrast,
    purpose = case$purpose,
    threshold = if (deciding) case$penalty_MPa else 0,
    max_units = 6,
    rationale = "Compare independent preparations at a fixed duration.",
    preference = if (deciding) "Penalty for the hotter protocol in MPa." else ""
  )
  gross <- vapply(plan$candidates, `[[`, numeric(1), "benefit")
  net <- vapply(plan$candidates, `[[`, numeric(1), "net_benefit")
  expected <- unlist(case$gross)[vapply(
    plan$candidates,
    `[[`,
    "",
    "candidate_id"
  )]
  stopifnot(
    length(expected) == 4,
    all(abs(gross - expected) < 1e-9),
    all(abs(net - (expected - case$total_cost)) < 1e-9),
    setequal(plan$recommended, as.character(unlist(case$recommended)))
  )
}
reviewed <- record_research_design(
  record,
  plan,
  "low-6",
  "Synthetic reviewer",
  "Both tie. Choose the lower temperature for this review.",
  reviewed = TRUE
)
check_review <- function() {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path))
  write_record(reviewed, path)
  reopened <- read_record(path)
  entry <- tail(reopened$research_designs, 1)[[1]]
  stopifnot(
    entry$choice == "low-6",
    setequal(entry$design$recommended, c("low-6", "high-6")),
    entry$design$regression_id == regression$id,
    entry$design$fit_id == regression$result$id,
    identical(
      research_design_settings(reopened, entry$id)$source_plan_id,
      entry$id
    ),
    identical(reviewed$observations, record$observations),
    identical(reviewed$regressions, record$regressions),
    !length(reviewed$regression_commitments)
  )
}
check_review()
cat(
  "Matched 16 coating benefits and four recommendations. Reopened one reviewed choice.\n"
)
