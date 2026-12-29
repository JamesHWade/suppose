# One synthetic blind NMR step, seen from Suppose. Two stages in separate R
# processes, so the belief is on disk before any choice or outcome exists.
#   Rscript --vanilla dev/verify-candidate-support.R freeze DIR   offer.json -> belief.json, commitment.json
#   Rscript --vanilla dev/verify-candidate-support.R update DIR   choice.json, outcome.json -> support.json, record.json
#   Rscript --vanilla dev/verify-candidate-support.R inspect DIR  reopen record.json and test duplicate refusal
#   Rscript --vanilla dev/verify-candidate-support.R demo DIR     both stages with stand-in files
# The simulator owns offer.json and outcome.json. The planner owns choice.json.
# `demo` writes all three itself, so it checks Suppose and not the other packages.
suppressMessages(pkgload::load_all(quiet = TRUE))
args <- commandArgs(TRUE)
stopifnot(length(args) == 2L, dir.exists(args[2]))
file <- function(name) file.path(args[2], name)
# Digests cover exact bytes: read and write without touching line endings.
get <- function(name) {
  text <- rawToChar(readBin(file(name), "raw", file.size(file(name))))
  Encoding(text) <- "UTF-8"
  text
}
put <- function(text, name) {
  if (file.exists(file(name))) {
    stop(name, " already exists. Use a new directory.", call. = FALSE)
  }
  writeBin(charToRaw(enc2utf8(text)), file(name))
}

freeze <- function() {
  if (any(file.exists(file(c("choice.json", "outcome.json"))))) {
    stop(
      "A choice or outcome already exists. Too late to freeze a belief.",
      call. = FALSE
    )
  }
  offer <- get("offer.json")
  h <- blind_offer(offer)$hypotheses
  frozen <- commit_support(
    offer,
    stats::setNames(rep(1 / length(h), length(h)), h),
    author = "Synthetic check",
    reason = "Equal starting weights. No earlier evidence is used."
  )
  put(frozen$belief_json, "belief.json")
  put(json_data(frozen), "commitment.json")
  cat("Frozen", format(Sys.time()), "belief", frozen$belief_sha256, "\n")
}

update <- function() {
  frozen <- jsonlite::fromJSON(
    get("commitment.json"),
    simplifyDataFrame = FALSE
  )
  stopifnot(
    identical(get("offer.json"), frozen$offer_json),
    identical(get("belief.json"), frozen$belief_json)
  )
  fit <- update_support(frozen, get("choice.json"), get("outcome.json"))
  # Bayes' rule again, from the published files alone.
  b <- jsonlite::fromJSON(get("belief.json"))
  s <- jsonlite::fromJSON(get("outcome.json"))
  if (identical(s$status, "completed")) {
    joint <- vapply(
      names(b$prior),
      function(h) {
        b$prior[[h]] * b$probability[[s$experiment]][[h]][[s$outcome]]
      },
      0
    )
    stopifnot(isTRUE(all.equal(
      unlist(fit$support),
      joint / sum(joint),
      tolerance = 1e-12
    )))
  }
  path <- file("record.json")
  record <- if (file.exists(path)) {
    read_record(path)
  } else {
    elicitation_record(
      claim(
        "One of the listed structures generated the simulated plane.",
        "Synthetic check"
      ),
      record_id = "One blind NMR step"
    )
  }
  record <- record_support(
    record,
    frozen,
    fit,
    "Synthetic check",
    "Keep the first result for this offer."
  )
  write_record(record, path)
  put(json_data(fit), "support.json")
}

inspect <- function() {
  saved <- read_record(file("record.json"))
  stopifnot(length(saved$support_updates) == 1L, is.null(saved$observations))
  entry <- saved$support_updates[[1]]
  stopifnot(
    identical(entry$commitment$offer_json, get("offer.json")),
    identical(entry$commitment$belief_json, get("belief.json")),
    identical(entry$result$choice_json, get("choice.json")),
    identical(entry$result$outcome_json, get("outcome.json")),
    identical(as.character(json_data(entry$result)), get("support.json"))
  )
  rejected <- tryCatch(
    record_support(
      saved,
      entry$commitment,
      entry$result,
      "Synthetic check",
      "Retry"
    ),
    suppose_duplicate = function(e) TRUE
  )
  stopifnot(isTRUE(rejected))
  print(entry$result)
  cat("Reopened record.json and refused a second result for the same offer.\n")
}

demo <- function() {
  source("tests/testthat/helper-candidate-support.R")
  stage <- function(name) {
    status <- system2(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", "dev/verify-candidate-support.R", name, shQuote(args[2]))
    )
    stopifnot(status == 0L)
  }
  put(blind_offer_fixture(), "offer.json")
  stage("freeze")
  frozen <- jsonlite::fromJSON(
    get("commitment.json"),
    simplifyDataFrame = FALSE
  )
  put(blind_choice_fixture(frozen), "choice.json")
  put(blind_outcome_fixture(frozen, get("choice.json")), "outcome.json")
  stage("update")
  stage("inspect")
}

switch(
  args[1],
  freeze = freeze(),
  update = update(),
  inspect = inspect(),
  demo = demo(),
  stop("Choose freeze, update, inspect or demo.")
)
