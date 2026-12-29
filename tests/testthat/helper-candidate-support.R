# Invented files. No spectrum, structure or rate here comes from a real sample.
blind_json <- function(x) {
  as.character(jsonlite::toJSON(
    x,
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  ))
}

# Replaces whole fields; NULL drops one. modifyList() would merge nested lists
# and ignore unnamed ones.
blind_replace <- function(x, changes) {
  for (field in names(changes)) {
    x[[field]] <- changes[[field]]
  }
  blind_json(x)
}

blind_offer_fixture <- function(...) {
  row <- function(...) stats::setNames(list(...), c("H1", "H2", "unresolved"))
  offer <- list(
    version = "nmr-blind-offer/1",
    synthetic = TRUE,
    hypotheses = list(
      list(id = "H1", structure = "invented A"),
      list(id = "H2", structure = "invented B")
    ),
    experiments = list(
      list(id = "HMBC", minutes = 60),
      list(id = "COSY", minutes = 10)
    ),
    outcomes = list("H1", "H2", "unresolved"),
    counts = list(
      HMBC = list(H1 = row(160, 0, 40), H2 = row(10, 150, 40)),
      COSY = list(H1 = row(0, 0, 200), H2 = row(0, 0, 200))
    ),
    assumptions = list(note = "invented rates"),
    commitments = list(HMBC = strrep("a", 64), COSY = strrep("b", 64))
  )
  blind_replace(offer, list(...))
}

blind_choice_fixture <- function(frozen, experiment = "HMBC", ...) {
  choice <- list(
    version = "nmr-blind-choice/1",
    offer_sha256 = evidence_hash(frozen$offer_json),
    belief_sha256 = frozen$belief_sha256,
    experiment = experiment,
    policy = "test stand-in",
    reason = "invented"
  )
  blind_replace(choice, list(...))
}

blind_outcome_fixture <- function(
  frozen,
  choice,
  outcome = "H1",
  status = "completed",
  experiment = "HMBC",
  ...
) {
  x <- list(
    version = "nmr-blind-outcome/1",
    synthetic = TRUE,
    offer_sha256 = evidence_hash(frozen$offer_json),
    choice_sha256 = evidence_hash(choice),
    experiment = experiment,
    status = status
  )
  x["outcome"] <- list(outcome)
  blind_replace(x, list(...))
}

blind_frozen_fixture <- function(weights = c(H1 = 0.5, H2 = 0.5), ...) {
  commit_support(blind_offer_fixture(...), weights, "Test analyst", "Invented")
}
