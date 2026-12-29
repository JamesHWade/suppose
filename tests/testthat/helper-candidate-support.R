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
    version = "blind-measurement-offer/1",
    synthetic = TRUE,
    question = "Which synthetic candidate matches the sample?",
    hypotheses = list(
      list(id = "H1", label = "Invented A", structure = "invented A"),
      list(id = "H2", label = "Invented B", structure = "invented B")
    ),
    experiments = list(
      list(
        id = "HMBC",
        resources = list(minutes = 60),
        feasible = TRUE,
        outcomes = list("H1", "H2", "unresolved")
      ),
      list(
        id = "COSY",
        resources = list(minutes = 10),
        feasible = TRUE,
        outcomes = list("H1", "H2", "unresolved")
      )
    ),
    counts = list(
      HMBC = list(H1 = row(160, 0, 40), H2 = row(10, 150, 40)),
      COSY = list(H1 = row(0, 0, 200), H2 = row(0, 0, 200))
    ),
    assumptions = list(note = "invented rates"),
    commitments = list(
      HMBC = strrep("a", 64),
      COSY = strrep("b", 64),
      answer = strrep("c", 64)
    )
  )
  blind_replace(offer, list(...))
}

batch_identity_offer_fixture <- function(...) {
  hrms <- function(...) {
    stats::setNames(list(...), c("mass_F1", "mass_F2", "ion_suppression"))
  }
  ftir <- function(...) {
    stats::setNames(list(...), c("ester_band", "acid_oh_band", "broad_overlap"))
  }
  raman <- function(...) {
    stats::setNames(
      list(...),
      c("ester_ring", "acid_ring", "byproduct_ring", "fluorescence_masked")
    )
  }
  offer <- list(
    version = "blind-measurement-offer/1",
    synthetic = TRUE,
    question = "Which candidate matches synthetic batch B-42?",
    hypotheses = list(
      list(id = "target_ester", label = "Target ester (formula F1)"),
      list(id = "acid_isomer", label = "Hydrolysis acid isomer (formula F1)"),
      list(id = "byproduct_f2", label = "Ester byproduct (formula F2)")
    ),
    experiments = list(
      list(
        id = "HRMS",
        resources = list(mg = 1, minutes = 10),
        feasible = TRUE,
        outcomes = list("mass_F1", "mass_F2", "ion_suppression")
      ),
      list(
        id = "FTIR",
        resources = list(mg = 2, minutes = 5),
        feasible = TRUE,
        outcomes = list("ester_band", "acid_oh_band", "broad_overlap")
      ),
      list(
        id = "Raman",
        resources = list(mg = 5, minutes = 15),
        feasible = TRUE,
        outcomes = list(
          "ester_ring",
          "acid_ring",
          "byproduct_ring",
          "fluorescence_masked"
        )
      )
    ),
    counts = list(
      HRMS = list(
        target_ester = hrms(900, 20, 80),
        acid_isomer = hrms(900, 20, 80),
        byproduct_f2 = hrms(40, 880, 80)
      ),
      FTIR = list(
        target_ester = ftir(880, 40, 80),
        acid_isomer = ftir(40, 880, 80),
        byproduct_f2 = ftir(840, 40, 120)
      ),
      Raman = list(
        target_ester = raman(850, 20, 30, 100),
        acid_isomer = raman(20, 850, 30, 100),
        byproduct_f2 = raman(30, 20, 850, 100)
      )
    ),
    assumptions = list(reading = "declared_label", note = "invented counts"),
    commitments = list(
      HRMS = strrep("1", 64),
      FTIR = strrep("2", 64),
      Raman = strrep("3", 64),
      answer = strrep("4", 64)
    )
  )
  blind_replace(offer, list(...))
}

blind_choice_fixture <- function(frozen, experiment = "HMBC", ...) {
  choice <- list(
    version = "blind-measurement-choice/1",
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
    version = "blind-measurement-outcome/1",
    synthetic = TRUE,
    offer_sha256 = evidence_hash(frozen$offer_json),
    choice_sha256 = evidence_hash(choice),
    review_sha256 = strrep("e", 64),
    receipt_id = "00000000-0000-0000-0000-000000000001",
    experiment = experiment,
    status = status
  )
  x["outcome"] <- list(outcome)
  blind_replace(x, list(...))
}

blind_frozen_fixture <- function(weights = c(H1 = 0.5, H2 = 0.5), ...) {
  commit_support(blind_offer_fixture(...), weights, "Test analyst", "Invented")
}
