# Historical replay is deliberately narrow. Never infer a new budget or refit
# from the number of readings attached since the design was reviewed.
batch_case <- function(x, plan_id) {
  plan <- research_plan(x, plan_id)
  d <- plan$design
  target <- list(
    list(temperature = 140, duration = 60),
    list(temperature = 160, duration = 60)
  )
  if (
    !identical(d$purpose, "decide") ||
      !identical(d$units, "MPa") ||
      !identical(
        d$predictor_units,
        list(temperature = "degC", duration = "minutes")
      ) ||
      !identical(json_data(d$target), json_data(target)) ||
      d$max_units != 6 ||
      !identical(x$observations[[1]]$data$source, "synthetic:worked-example")
  ) {
    abort_suppose(
      "Use the reviewed synthetic coating decision with six preparations at 60 minutes.",
      "reference"
    )
  }
  e <- research_regression(x, d$regression_id)
  fit <- Filter(function(f) identical(f$label, e$choice), e$result$fits)[[1]]
  p <- fit$posterior
  if (
    outcome_transform_is_active(regression_fit_outcome_transform(fit)) ||
      !isTRUE(p$rate > 0) ||
      !isTRUE(p$shape > 2)
  ) {
    abort_suppose(
      "Use an untransformed fit with reviewed preparation noise and finite fourth moments.",
      "fit"
    )
  }
  list(plan = plan, entry = e, posterior = p)
}

batch_options <- function(cost, split) {
  check_number(cost, "total cost", 0)
  option <- function(id, temperature, repeats, total) {
    list(id = id, temperature = temperature, repeats = repeats, cost = total)
  }
  designs <- list(
    option("low-1", 140, 1, cost),
    option("high-1", 160, 1, cost),
    option("low-6", 140, 6, cost),
    option("high-6", 160, 6, cost)
  )
  if (!is.null(split)) {
    if (
      !is.list(split) ||
        !identical(sort(names(split)), c("cost", "repeats", "temperature")) ||
        !is.numeric(split$temperature) ||
        length(split$temperature) != 2L ||
        any(
          !is.finite(split$temperature) |
            split$temperature < 140 |
            split$temperature > 160
        ) ||
        anyDuplicated(split$temperature)
    ) {
      abort_suppose(
        "Enter two distinct temperatures from 140 to 160 degrees C."
      )
    }
    n <- split$repeats
    if (
      !is.numeric(n) ||
        length(n) != 2L ||
        any(!is.finite(n) | n < 1 | n != floor(n))
    ) {
      abort_suppose("Use positive whole numbers of independent preparations.")
    }
    if (sum(n) > 6) {
      abort_suppose(
        "{sum(n)} requested, 6 available. Reduce the counts or remove the split.",
        "budget"
      )
    }
    check_number(split$cost, "total split cost", 0)
    designs[[5]] <- option("split", split$temperature, n, split$cost)
  }
  designs
}

# All alternatives see the same latent coefficients, residual scale and
# potential readings. Overlapping preparations share their noise draw too.
batch_worlds <- function(p, v, temperatures, n, seed) {
  withr::with_seed(
    seed,
    {
      sigma <- sqrt(p$rate / stats::rgamma(n, p$shape))
      normals <- function(k) matrix(stats::rnorm(n * k), n, k)
      beta <- (normals(length(p$mean)) %*% chol(v)) * sigma
      noise <- lapply(temperatures, function(t) normals(6L) * sigma)
      list(beta = beta, noise = noise)
    },
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion"
  )
}

# One joint update on the vector of setting means. Its noise covariance
# conditional on sigma is sigma^2 diag(1 / repeats). The shared part X V X'
# generally has nonzero cross terms even for independent preparations.
batch_score <- function(option, model, worlds, loss) {
  idx <- match(option$temperature, model$temperatures)
  X <- model$X[idx, , drop = FALSE]
  cross <- drop(X %*% model$v %*% model$contrast)
  weights <- solve(
    X %*% model$v %*% t(X) + diag(1 / option$repeats, nrow(X)),
    cross
  )
  gain <- sum(cross * weights)
  margin <- model$margin
  updated <- margin + drop(worlds$beta %*% drop(t(X) %*% weights))
  for (j in seq_along(idx)) {
    errors <- worlds$noise[[idx[j]]][, seq_len(option$repeats[j]), drop = FALSE]
    updated <- updated + weights[j] * rowMeans(errors)
  }
  # Under either loss the posterior of the advantage is symmetric about
  # its mean. Switch when that mean crosses zero. For linear loss, integrate
  # out the unknown true advantage given the readings to reduce MC variance.
  if (loss == "linear") {
    scale <- sqrt(max(0, gain) * model$rate / model$shape)
    exact <- student_t_eol(margin, scale, 2 * model$shape)
    avoided <- pmax(0, if (margin > 0) -updated else updated)
  } else {
    truth <- margin + drop(worlds$beta %*% model$contrast)
    avoided <- ((updated > 0) - (margin > 0)) * truth * abs(truth)
    exact <- NULL
  }
  list(gain = gain, exact = exact, draws = avoided - option$cost)
}

batch_rank <- function(options, scores) {
  n <- length(scores[[1]]$draws)
  scores <- c(scores, list(list(gain = 0, exact = 0, draws = numeric(n))))
  options <- c(options, list(list(id = "stop", cost = 0)))
  draws <- do.call(cbind, lapply(scores, function(s) s$draws))
  net <- vapply(
    seq_along(scores),
    function(i) {
      s <- scores[[i]]
      if (is.null(s$exact)) mean(s$draws) else s$exact - options[[i]]$cost
    },
    0
  )
  # Identical information and cost imply the same joint distribution of
  # truth and posterior mean. Pool their simulations, never their budgets.
  groups <- vapply(
    seq_along(scores),
    function(i) {
      which(vapply(
        seq_along(scores),
        function(j) {
          abs(scores[[j]]$gain - scores[[i]]$gain) <= 1e-12 &&
            options[[j]]$cost == options[[i]]$cost
        },
        FALSE
      ))[1]
    },
    1L
  )
  for (g in unique(groups)) {
    same <- which(groups == g)
    if (length(same) > 1L) {
      net[same] <- mean(net[same])
      draws[, same] <- rowMeans(draws[, same, drop = FALSE])
    }
  }
  best <- which.max(net)
  se <- function(v) stats::sd(v) / sqrt(n)
  rows <- lapply(seq_along(options), function(i) {
    delta <- draws[, best] - draws[, i]
    c(
      options[[i]],
      list(
        benefit = net[i] + options[[i]]$cost,
        net = net[i],
        mc_net = mean(draws[, i]),
        mc_se = se(draws[, i]),
        gap = mean(delta),
        gap_se = se(delta),
        tied = groups[best] == groups[i]
      )
    )
  })
  uncertain <- any(vapply(
    rows,
    function(r) !r$tied && r$gap <= 1.96 * r$gap_se,
    FALSE
  ))
  winners <- vapply(rows[groups == groups[best]], function(r) r$id, "")
  list(
    rows = rows,
    leaders = winners,
    uncertain = uncertain,
    recommended = if (uncertain) character() else winners
  )
}

#' Compare complete batches in a reviewed coating decision
#'
#' Replay the original synthetic six-preparation, 60-minute decision. The
#' objective is to reduce regret from choosing the wrong cure. Compare one or
#' six independent preparations at either temperature and an optional split
#' with stopping. Later measurements stay separate. No action is dispatched.
#'
#' @param x A record with a reviewed synthetic coating decision.
#' @param plan_id ID of the original reviewed design.
#' @param threshold Required strength advantage for the hotter cure, in MPa.
#' @param cost Total cost of each single-temperature batch.
#' @param split Optional list with two distinct numeric \code{temperature}
#'   values (140 to 160 degrees C), two positive integer \code{repeats}
#'   counts totaling at most six and one total \code{cost}.
#' @param loss Either \code{"linear"} for absolute missed advantage or
#'   \code{"quadratic"} for squared missed advantage.
#' @param cost_units Explicit cost scale, \code{"MPa"} for linear regret or
#'   \code{"MPa^2"} for quadratic regret, in equivalent utility units.
#' @param simulations Number of paired posterior predictive cases.
#' @param seed Seed for the shared draws.
#' @param comparison Result of \code{compare_batches()} on the unchanged record.
#' @param choice One alternative ID or \code{"stop"}.
#' @param author,reason Reviewer and reason for this choice.
#' @param reviewed Explicit confirmation of the comparison and assumptions.
#' @return A sealed comparison, or a new record with a separate batch review.
#'   Linear scores use exact Student-t integrals. Quadratic scores use paired
#'   simulations. Monte Carlo standard errors concern numerical precision,
#'   not prediction intervals. No recommendation is made when a paired lead
#'   is within 1.96 standard errors of zero. This is a pointwise diagnostic.
#' @export
compare_batches <- function(
  x,
  plan_id,
  threshold,
  cost,
  cost_units,
  split = NULL,
  loss = "linear",
  simulations = 100000L,
  seed = 1L
) {
  validate_record(x)
  case <- batch_case(x, plan_id)
  check_number(threshold, "required advantage", 0)
  check_count(simulations, "simulations", 100, 500000)
  check_count(seed, "seed", 0, .Machine$integer.max)
  check_text(loss, "loss")
  if (!loss %in% c("linear", "quadratic")) {
    abort_suppose("Choose linear or quadratic decision loss.")
  }
  units <- if (loss == "linear") "MPa" else "MPa^2"
  if (!identical(cost_units, units)) {
    abort_suppose(
      "Review all costs in {units} equivalent units for this loss.",
      "units"
    )
  }
  options <- batch_options(cost, split)
  temperatures <- sort(unique(unlist(lapply(options, function(r) {
    r$temperature
  }))))
  X <- regression_design_matrix(
    data.frame(temperature = temperatures, duration = 60),
    case$entry$result$spec,
    case$entry$choice
  )
  contrast <- X[nrow(X), ] - X[1, ]
  p <- case$posterior
  v <- do.call(rbind, p$v)
  model <- list(
    temperatures = temperatures,
    X = X,
    contrast = contrast,
    v = v,
    rate = p$rate,
    shape = p$shape,
    margin = sum(p$mean * contrast) - threshold
  )
  worlds <- batch_worlds(p, v, temperatures, simulations, seed)
  scores <- lapply(
    options,
    batch_score,
    model = model,
    worlds = worlds,
    loss = loss
  )
  ranked <- batch_rank(options, scores)
  if (loss == "linear" && !is.null(split)) {
    # The two counterfactual one-group benefits are explanatory only.
    ranked$separate <- bed_normal_contrast(
      p$mean,
      v,
      p$shape,
      p$rate,
      X[match(split$temperature, temperatures), , drop = FALSE],
      contrast,
      split$repeats,
      threshold
    )$scores$decision_gain
  }
  seal(
    c(
      list(
        record_id = x$record_id,
        basis_id = proposal_basis_id(x),
        plan_id = plan_id,
        fit_id = case$plan$design$fit_id,
        threshold = threshold,
        loss = loss,
        cost_units = units,
        simulations = simulations,
        seed = seed,
        noise_sd = sqrt(p$rate / (p$shape - 1))
      ),
      ranked
    ),
    "suppose_batch_comparison"
  )
}

#' @rdname compare_batches
#' @export
record_batch_choice <- function(
  x,
  comparison,
  choice,
  author,
  reason,
  reviewed = FALSE
) {
  validate_record(x)
  check_seal(comparison, "suppose_batch_comparison")
  if (!isTRUE(reviewed)) {
    abort_suppose("Review the batch assumptions before saving.", "review")
  }
  if (!identical(comparison$basis_id, proposal_basis_id(x))) {
    abort_suppose("The record changed. Compare again before saving.", "stale")
  }
  check_text(choice, "choice")
  check_text(author, "author")
  check_text(reason, "reason")
  if (!choice %in% vapply(comparison$rows, function(r) r$id, "")) {
    abort_suppose("Choose one compared batch or stop.", "reference")
  }
  review <- seal(
    list(
      comparison = comparison,
      choice = choice,
      author = author,
      reason = reason,
      created_at = now_utc()
    ),
    "suppose_batch_review"
  )
  x$batch_reviews <- c(x$batch_reviews, list(review))
  x$schema_version <- max(x$schema_version, 21L)
  validate_record(x)
  x
}

validate_batch_reviews <- function(x) {
  if (is.null(x$batch_reviews)) {
    return(invisible(x))
  }
  if (x$schema_version < 21L || !is.list(x$batch_reviews)) {
    abort_suppose("Invalid batch reviews.", "record")
  }
  for (review in x$batch_reviews) {
    check_seal(review, "suppose_batch_review")
    d <- review$comparison
    check_seal(d, "suppose_batch_comparison")
    case <- batch_case(x, d$plan_id)
    ids <- vapply(d$rows, function(r) r$id, "")
    if (
      !identical(d$record_id, x$record_id) ||
        !identical(d$fit_id, case$plan$design$fit_id) ||
        !review$choice %in% ids ||
        !all(d$recommended %in% ids)
    ) {
      abort_suppose(
        "The batch review and original decision disagree.",
        "reference"
      )
    }
  }
  invisible(x)
}
