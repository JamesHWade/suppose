# This is a replay of the April decision in worked_migration(). Identify the
# retained pilot update, never a scenario, a forecast or the latest sale.
migration_example <- function(x) {
  if (
    !identical(x$record_id, "Migration service") ||
      length(x$rates) < 2L ||
      length(x$cohorts) < 2L
  ) {
    return(FALSE)
  }
  update <- x$rates[[2]]$result
  pilot <- x$cohorts[[2]]$data
  adoption <- x$revisions[[1]]$claim
  identical(x$rates[[2]]$kind, "update") &&
    identical(update$claim_id, adoption$id) &&
    identical(
      adoption$scope,
      "Accounts on the legacy plan, offered the service at $5,000"
    ) &&
    identical(
      adoption$target,
      "Share of eligible accounts that buy within 60 days"
    ) &&
    identical(update$cohort_ids, pilot$id) &&
    identical(pilot$source, "Pilot orders") &&
    identical(pilot$protocol, "Paid orders within 60 days") &&
    identical(pilot$rows$eligible_population, "Accounts on the legacy plan") &&
    identical(pilot$rows$cohort_id, "pilot") &&
    identical(pilot$rows$offer, "Migration service at $5,000") &&
    identical(update$threshold, 0.2) &&
    length(update$offers) == 1L
}

# An additional claim in the example, not a revision of the adoption claim.
migration_capacity <- function() {
  at_story_time(
    "2025-04-01T10:00:00Z",
    claim(
      "The team can staff at least 20 migration slots in 60 days.",
      "Tutorial operations lead",
      target = "Staffed slots",
      threshold = 20,
      scope = "The next 80 eligible legacy accounts at $5,000",
      assumptions = c(
        "The pilot uses a separate small team.",
        "Staff availability is independent of purchase propensity for this offer."
      )
    )
  )
}

migration_best <- function(values) {
  names(values)[abs(values - max(values)) < 1e-10]
}

# A is the event that the underlying rate reaches the target. C is the
# availability of staff, not a second estimate of orders in the same cohort.
migration_actions <- function(p, ready, preference) {
  value <- function(payoff) (1 - p) * payoff$below + p * payoff$meets
  scores <- c(
    launch = value(preference$launch) - (1 - ready) * preference$penalty,
    pilot = value(preference$pilot),
    defer = 0
  )
  list(points = as.list(scores), best = migration_best(scores))
}

migration_information <- function(rate, model, preference, accounts) {
  p <- model$adoption
  ready <- model$staffed
  current <- migration_actions(p, ready, preference)
  outcome <- function(label, probability, adoption, capacity) {
    after <- migration_actions(adoption, capacity, preference)
    # Under the same outcome, compare the best response with sticking to
    # the original choice (an equal mixture if several choices tied).
    fixed <- mean(unlist(after$points[current$best]))
    list(
      label = label,
      probability = probability,
      adoption = adoption,
      staffed = capacity,
      best = after$best,
      gain = max(unlist(after$points)) - fixed
    )
  }
  # A fresh cohort may give any count from zero to n. Use the pilot
  # posterior as the starting distribution exactly once.
  mass <- cohort_probabilities(rate, accounts)
  orders <- lapply(0:accounts, function(k) {
    updated <- stats::pbeta(
      model$target,
      rate$alpha + k,
      rate$beta + accounts - k,
      lower.tail = FALSE
    )
    outcome(
      if (k == 1) "1 order" else paste(k, "orders"),
      mass[k + 1L],
      updated,
      ready
    )
  })
  # Both staffing checks are alternatives with the same error model.
  # A warning can be false. Condition on the signal, not on perfect knowledge.
  warning_ready <- ready * model$false_alarm
  warning <- warning_ready + (1 - ready) * model$sensitivity
  staffing <- list(
    outcome("Warning", warning, p, warning_ready / warning),
    outcome("Clear", 1 - warning, p, (ready - warning_ready) / (1 - warning))
  )
  list(
    current = current,
    below = migration_actions(0, ready, preference)$best,
    meets = migration_actions(1, ready, preference)$best,
    orders = orders,
    staffing = staffing
  )
}

migration_rank <- function(design, info, tradeoff) {
  row <- function(hours, outcomes) {
    cost <- if (!is.null(tradeoff)) hours * tradeoff
    gross <- if (length(outcomes)) {
      gain <- sum(vapply(outcomes, \(o) o$probability * o$gain, numeric(1)))
      if (abs(gain) < 1e-10) 0 else gain
    }
    list(
      hours = hours,
      feasible = hours <= design$hours,
      gross = gross,
      cost = cost,
      net = if (!is.null(cost) && !is.null(gross)) gross - cost
    )
  }
  rows <- list(
    orders = row(design$accounts / 5, info$orders),
    roster = row(2, info$staffing),
    call = row(2, info$staffing)
  )
  feasible <- Filter(\(r) r$feasible, rows)
  recommended <- character()
  if (!length(feasible)) {
    status <- "infeasible"
    recommended <- "none"
  } else if (is.null(info)) {
    status <- "missing_model"
  } else if (is.null(tradeoff)) {
    status <- "missing_tradeoff"
  } else {
    net <- vapply(feasible, \(r) r$net, numeric(1))
    if (max(net) <= 1e-10) {
      status <- "no_net_benefit"
      recommended <- "none"
    } else {
      recommended <- migration_best(net)
      status <- if (length(recommended) > 1L) "tie" else "recommended"
    }
  }
  list(rows = rows, status = status, recommended = recommended)
}

#' Review the synthetic migration service decision
#'
#' Replay the April pilot in `suppose_worked_example("migration")`. The
#' comparison uses the original Beta update once. Later forecasts, interviews
#' and price scenarios are excluded. The two staffing checks are alternatives.
#' Each has an assumed 90 percent chance of warning about a shortage and a
#' 10 percent false alarm rate. All payoffs are illustrative utility points.
#'
#' @param x The migration worked record.
#' @param penalty Points lost for launching without 20 staffed slots.
#' @param points_per_hour Opportunity cost of an hour in the same points.
#'   Leave `NULL` to omit net scores and the economic ranking.
#' @param author,reason Who chose the preferences and why, or who reviewed
#'   the comparison and why they chose that course.
#' @param staffed Assumed probability of sufficient staffing, independent
#'   of adoption. Use `NULL` if this model lacks support.
#' @param hours Available staff hours for one check.
#' @param accounts Size of a fresh order cohort, at five accounts per hour.
#' @param comparison A comparison from this unchanged record.
#' @param choice A feasible check (`"orders"`, `"roster"` or `"call"`) or
#'   `"none"` to decide without another check.
#' @param action For `"none"` only, one of `"launch"`, `"pilot"` or `"defer"`.
#' @param reviewed Have you reviewed the assumptions and confirmed the choice?
#' @return A comparison with expected points for deciding now, gross sample
#'   information values, costs, net values and recommendations, or a new
#'   record with an entry in `migration_reviews`. No choice creates a draft.
#' @export
compare_migration <- function(
  x,
  penalty,
  points_per_hour = NULL,
  author,
  reason,
  staffed = 0.9,
  hours = 2,
  accounts = 10L
) {
  validate_record(x)
  if (!migration_example(x)) {
    abort_suppose(
      "Open the migration service worked example first.",
      "reference"
    )
  }
  if (
    length(x$revisions) != 1L ||
      any(vapply(
        x$rates[-(1:2)],
        \(e) e$kind %in% c("belief", "update"),
        logical(1)
      ))
  ) {
    abort_suppose(
      "The claim or belief changed. Use the original example to replay April.",
      "stale"
    )
  }
  check_text(author, "preference author")
  check_text(reason, "preference reason")
  check_number(penalty, "penalty", 0)
  if (!is.null(points_per_hour)) {
    check_number(points_per_hour, "points_per_hour", 0)
  }
  if (!is.null(staffed)) {
    check_number(staffed, "staffed", 0, 1)
  }
  check_number(hours, "hours", 0)
  check_count(accounts, "accounts", 1, 80)
  update <- x$rates[[2]]$result
  rate <- update$offers[[1]]
  model <- seal(
    list(
      claim_id = update$claim_id,
      prior_id = update$prior_id,
      update_id = update$id,
      cohort_id = update$cohort_ids,
      target = update$threshold,
      adoption = stats::pbeta(
        update$threshold,
        rate$alpha,
        rate$beta,
        lower.tail = FALSE
      ),
      capacity = migration_capacity(),
      staffed = staffed,
      source = "Synthetic staffing assumption. No staffing observations.",
      sensitivity = 0.9,
      false_alarm = 0.1
    ),
    "suppose_migration_model"
  )
  preference <- seal(
    list(
      author = author,
      reason = reason,
      launch = list(below = 5, meets = 12),
      pilot = list(below = -2, meets = 6),
      penalty = penalty,
      points_per_hour = points_per_hour
    ),
    "suppose_migration_preference"
  )
  design <- list(hours = hours, accounts = accounts)
  info <- if (!is.null(staffed)) {
    migration_information(rate, model, preference, accounts)
  }
  seal(
    c(
      list(
        record_id = x$record_id,
        basis_id = proposal_basis_id(x),
        model = model,
        preference = preference,
        design = design,
        information = info
      ),
      migration_rank(design, info, points_per_hour)
    ),
    "suppose_migration_comparison"
  )
}

check_migration_choice <- function(comparison, choice, action) {
  check_text(choice, "choice")
  if (choice == "none") {
    check_text(action, "action")
    if (action %in% c("launch", "pilot", "defer")) return(invisible(NULL))
  } else if (is.null(action) && isTRUE(comparison$rows[[choice]]$feasible)) {
    return(invisible(NULL))
  }
  abort_suppose(
    "Choose one feasible check or decide now with one action.",
    "reference"
  )
}

#' @rdname compare_migration
#' @export
record_migration_choice <- function(
  x,
  comparison,
  choice,
  author,
  reason,
  action = NULL,
  reviewed = FALSE
) {
  validate_record(x)
  check_seal(comparison, "suppose_migration_comparison")
  if (!isTRUE(reviewed)) {
    abort_suppose("Confirm your review before saving.", "review")
  }
  if (!identical(comparison$basis_id, proposal_basis_id(x))) {
    abort_suppose("The record changed. Compare again before saving.", "stale")
  }
  check_text(author, "author")
  check_text(reason, "reason")
  check_migration_choice(comparison, choice, action)
  review <- seal(
    list(
      comparison = comparison,
      choice = choice,
      action = action,
      author = author,
      reason = reason,
      created_at = now_utc()
    ),
    "suppose_migration_review"
  )
  x$migration_reviews <- c(x$migration_reviews, list(review))
  x$schema_version <- max(x$schema_version, 23L)
  validate_record(x)
  x
}

validate_migration_reviews <- function(x) {
  if (is.null(x$migration_reviews)) {
    return(invisible(x))
  }
  if (
    x$schema_version < 23L ||
      !is.list(x$migration_reviews) ||
      !migration_example(x)
  ) {
    abort_suppose("Invalid migration decision history.", "record")
  }
  update <- x$rates[[2]]$result
  for (review in x$migration_reviews) {
    check_seal(review, "suppose_migration_review")
    d <- review$comparison
    check_seal(d, "suppose_migration_comparison")
    check_seal(d$model, "suppose_migration_model")
    check_seal(d$model$capacity, "suppose_claim")
    check_seal(d$preference, "suppose_migration_preference")
    check_text(review$author, "reviewer")
    check_text(review$reason, "review reason")
    check_text(d$preference$author, "preference author")
    check_text(d$preference$reason, "preference reason")
    if (
      !identical(d$record_id, x$record_id) ||
        !identical(d$model$claim_id, update$claim_id) ||
        !identical(d$model$prior_id, update$prior_id) ||
        !identical(d$model$update_id, update$id) ||
        !identical(d$model$cohort_id, update$cohort_ids)
    ) {
      abort_suppose(
        "The migration review has a different adoption basis.",
        "reference"
      )
    }
    check_migration_choice(d, review$choice, review$action)
  }
  invisible(x)
}
