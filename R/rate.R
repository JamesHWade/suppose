# Beliefs about a rate: the share of an eligible group that does something. The
# rate has a Beta distribution, and a cohort's events are binomial given the
# rate, so nothing here is simulated.

rate_max_cohort <- 1e6

#' Record what someone expects of a rate
#'
#' Keeps the answer in the person's own words, with any numbers they gave. A
#' range without probabilities, or an answer in words only, is kept as it is and
#' never read as a probability interval.
#'
#' Rates are proportions, so write 20 percent as `0.2`.
#' @param offer What people are offered, such as `"Migration service at $5,000"`.
#' @param values Rates between 0 and 1, or `NULL` for an answer in words.
#' @param probabilities The probability that the rate is below each value, or
#'   `NULL` if none was given.
#' @param author,answer Who answered, and what they said.
#' @param rationale,source Optional reasons and background for the answer.
#' @param observed What the person had already seen, or `NULL` if unknown.
#' @return A `suppose_rate_judgment`, including any unresolved issues.
#' @seealso [rate_prior()] to turn a judgment into a distribution.
#' @export
#' @examples
#' rate_judgment(
#'   "Migration service at $5,000",
#'   values = c(0.10, 0.18, 0.30),
#'   probabilities = c(0.05, 0.50, 0.95),
#'   author = "Product lead",
#'   answer = "Most likely about 18%, and I would be surprised by less than 10% or more than 30%."
#' )
rate_judgment <- function(
  offer,
  values = NULL,
  probabilities = NULL,
  author,
  answer,
  rationale = NULL,
  source = NULL,
  observed = NULL
) {
  for (arg in c("offer", "author", "answer")) {
    check_text(get(arg), arg)
  }
  for (arg in c("rationale", "source")) {
    check_text(get(arg), arg, TRUE)
  }
  if (!is.null(observed)) {
    check_strings(observed, "observed")
  }
  if (!is.null(values)) {
    if (!is.numeric(values) || !length(values) || !all(is.finite(values))) {
      abort_suppose("{.arg values} must contain finite numbers, or be NULL.")
    }
    if (any(values <= 0 | values >= 1)) {
      abort_suppose(
        c(
          "{.arg values} must be rates strictly between 0 and 1.",
          "i" = "Write 20 percent as {.val {0.2}}."
        ),
        "rate"
      )
    }
  }
  if (!is.null(probabilities)) {
    if (
      !is.numeric(probabilities) ||
        !all(is.finite(probabilities)) ||
        length(probabilities) != length(values) ||
        any(probabilities <= 0 | probabilities >= 1) ||
        anyDuplicated(probabilities)
    ) {
      abort_suppose(
        "Use distinct {.arg probabilities} strictly between 0 and 1, one per value.",
        "probability"
      )
    }
    # Kept in order, so later code can read the values as an interval.
    values <- values[order(probabilities)]
    probabilities <- sort(probabilities)
  }
  kind <- if (is.null(values)) {
    "qualitative"
  } else if (is.null(probabilities)) {
    "range"
  } else {
    "quantile"
  }
  issues <- switch(
    kind,
    qualitative = "Answer in words, kept without numerical fitting.",
    range = "The range has no probabilities. Ask how likely the rate is to fall inside it.",
    quantile = c(
      if (length(values) < 2L) {
        "At least two rates with probabilities are needed."
      },
      if (any(diff(values) <= 0)) {
        "Rates must increase with their probabilities."
      }
    )
  )
  seal(
    list(
      offer = offer,
      values = values,
      probabilities = probabilities,
      kind = kind,
      author = author,
      answer = answer,
      rationale = rationale,
      source = source,
      observed = observed,
      issues = issues %||% character(),
      created_at = now_utc()
    ),
    "suppose_rate_judgment"
  )
}

# Least squares on the rates themselves. Two rates are matched exactly; with
# more, the remaining mismatch is reported. The search is over the mean and the
# number of people the belief is worth, which vary almost independently.
fit_beta_quantiles <- function(probabilities, values) {
  spread <- diff(range(values))
  loss <- function(par) {
    mean <- stats::plogis(par[1])
    size <- exp(par[2])
    q <- suppressWarnings(
      stats::qbeta(probabilities, mean * size, (1 - mean) * size)
    )
    if (all(is.finite(q))) sum(((q - values) / spread)^2) else 1e6
  }
  limits <- log(c(0.05, 1e8))
  # A single guess can stall when the belief piles up at 0% or 100%, so start
  # from the best few points of a coarse grid.
  grid <- expand.grid(
    mean = stats::qlogis(c(
      0.0005,
      0.005,
      0.02,
      seq(0.05, 0.95, 0.05),
      0.98,
      0.995,
      0.9995
    )),
    size = seq(limits[1], limits[2], length.out = 23)
  )
  grid$loss <- apply(grid, 1, loss)
  starts <- grid[order(grid$loss)[1:5], ]
  fits <- lapply(seq_len(nrow(starts)), function(i) {
    stats::nlminb(
      c(starts$mean[i], starts$size[i]),
      loss,
      lower = c(-20, limits[1]),
      upper = c(20, limits[2]),
      control = list(
        eval.max = 2000,
        iter.max = 1000,
        rel.tol = 1e-15,
        x.tol = 1e-12
      )
    )
  })
  best <- fits[[which.min(vapply(fits, `[[`, numeric(1), "objective"))]]
  mean <- stats::plogis(best$par[1])
  size <- exp(best$par[2])
  implied <- stats::qbeta(probabilities, mean * size, (1 - mean) * size)
  if (!all(is.finite(implied)) || size > 0.99 * exp(limits[2])) {
    abort_suppose(
      "No Beta distribution could be fitted to these rates; review how narrow the interval is.",
      "fit"
    )
  }
  list(
    alpha = mean * size,
    beta = (1 - mean) * size,
    implied = implied,
    residual = implied - values
  )
}

#' Turn expected rates into a Beta distribution
#'
#' Finds the Beta distribution whose quantiles are closest to the stated rates.
#' Two rates are matched exactly. With three or more, no Beta distribution may
#' match them all, so the largest mismatch is reported and compared with
#' `tolerance`.
#'
#' Supply two judgments, about different offers, to compare the offers. Their
#' rates are treated as independent: learning one says nothing about the other.
#' @param x A claim with a target, a scope and a threshold. The threshold is a
#'   rate, such as `0.2` for "at least 20 percent".
#' @param judgments One [rate_judgment()], or a list of two about different
#'   offers.
#' @param tolerance Largest acceptable difference between a stated and a fitted
#'   rate. The default, `0.01`, is one percentage point.
#' @return A proposed `suppose_rate_prior` with each offer's distribution and how
#'   well it matches what was said.
#' @seealso [predict_rate()] to see what the belief implies, [rate_scenario()] to
#'   explore other conditions, and [update_rate()] to learn from results.
#' @export
#' @examples
#' adoption <- claim(
#'   "At least 20% of eligible accounts will buy the migration service.",
#'   author = "Product lead",
#'   target = "Share of eligible accounts that buy within 60 days",
#'   scope = "Accounts on the legacy plan, offered the service at $5,000",
#'   threshold = 0.2
#' )
#' expected <- rate_judgment(
#'   "Migration service at $5,000",
#'   values = c(0.10, 0.30),
#'   probabilities = c(0.05, 0.95),
#'   author = "Product lead",
#'   answer = "Between 10% and 30%, with 90% probability."
#' )
#' prior <- rate_prior(adoption, expected)
#' prior
#' predict_rate(prior, cohort_size = 120)
rate_prior <- function(x, judgments, tolerance = 0.01) {
  check_seal(x, "suppose_claim")
  for (arg in c("target", "scope", "threshold")) {
    if (is.null(x[[arg]])) {
      abort_suppose(
        "Resolve claim {.field {arg}} before fitting.",
        "incomplete",
        field = arg
      )
    }
  }
  check_rate_threshold(x$threshold, "The claim's threshold")
  check_number(tolerance, "tolerance", 0, 1)
  if (
    is.list(judgments) && identical(judgments$type, "suppose_rate_judgment")
  ) {
    judgments <- list(judgments)
  }
  if (!is.list(judgments) || !length(judgments) %in% 1:2) {
    abort_suppose(
      "Supply one rate judgment, or two about different offers."
    )
  }
  for (j in judgments) {
    check_seal(j, "suppose_rate_judgment")
    if (length(j$issues)) {
      abort_suppose(
        c(
          "Clarify this judgment before fitting.",
          "i" = "{j$answer}",
          stats::setNames(j$issues, rep("x", length(j$issues)))
        ),
        "judgment"
      )
    }
  }
  offers <- vapply(judgments, `[[`, character(1), "offer")
  if (anyDuplicated(offers)) {
    abort_suppose(
      "The two judgments must be about different offers.",
      "judgment"
    )
  }
  fits <- lapply(judgments, function(j) {
    fit <- fit_beta_quantiles(j$probabilities, j$values)
    c(
      list(offer = j$offer),
      fit,
      # Beta(a, b) carries as much information as a + b earlier outcomes.
      list(worth_outcomes = fit$alpha + fit$beta)
    )
  })
  max_error <- max(abs(unlist(lapply(fits, `[[`, "residual"))))
  seal(
    list(
      claim = x,
      judgments = judgments,
      offers = fits,
      max_error = max_error,
      tolerance = tolerance,
      fit_ok = max_error <= tolerance,
      method = "beta-quantile-ls-v1",
      status = "proposed",
      assumptions = c(
        "One underlying rate applies to everyone eligible for an offer.",
        "Given the rate, people decide independently of each other.",
        if (length(fits) == 2L) {
          "The two offers' rates are independent."
        }
      ),
      notes = unlist(lapply(fits, rate_shape_note)) %||% character(),
      created_at = now_utc()
    ),
    "suppose_rate_prior"
  )
}

rate_shape_note <- function(fit) {
  ends <- c(
    if (fit$alpha < 1) "0%",
    if (fit$beta < 1) "100%"
  )
  if (!length(ends)) {
    return(NULL)
  }
  sprintf(
    "%s: the fitted belief finds rates close to %s the most plausible of all. Check that this is intended.",
    fit$offer,
    paste(ends, collapse = " and ")
  )
}

check_rate_threshold <- function(x, what, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0 || x >= 1) {
    abort_suppose(
      c(
        "{what} must be a rate strictly between 0 and 1.",
        "i" = "Write 20 percent as {.val {0.2}}."
      ),
      "rate",
      call = call
    )
  }
}

# A rate is uncertain, as a Beta distribution or as draws from a fitted model, or
# it is assumed to be known.
rate_summary <- function(rate, threshold, coverage = 0.9) {
  limits <- c((1 - coverage) / 2, 0.5, (1 + coverage) / 2)
  if (!is.null(rate$draws)) {
    p <- rate$draws
    q <- stats::quantile(p, limits, names = FALSE)
    return(list(
      mean = mean(p),
      sd = sqrt(mean((p - mean(p))^2)),
      lower = q[1],
      median = q[2],
      upper = q[3],
      probability_at_least = mean(p >= threshold)
    ))
  }
  if (!is.null(rate$assumed)) {
    p <- rate$assumed
    return(list(
      mean = p,
      sd = 0,
      lower = p,
      median = p,
      upper = p,
      probability_at_least = as.numeric(p >= threshold)
    ))
  }
  a <- rate$alpha
  b <- rate$beta
  q <- stats::qbeta(limits, a, b)
  list(
    mean = a / (a + b),
    sd = sqrt(a * b / (a + b + 1)) / (a + b),
    lower = q[1],
    median = q[2],
    upper = q[3],
    probability_at_least = stats::pbeta(threshold, a, b, lower.tail = FALSE)
  )
}

# The probability of 0, 1, ..., size events.
cohort_probabilities <- function(rate, size) {
  k <- seq.int(0, size)
  if (!is.null(rate$assumed)) {
    return(stats::dbinom(k, size, rate$assumed))
  }
  p <- exp(
    lchoose(size, k) +
      lbeta(rate$alpha + k, rate$beta + size - k) -
      lbeta(rate$alpha, rate$beta)
  )
  p / sum(p)
}

# The fewest events that make a cohort's rate reach the threshold. Rounding the
# product first keeps 20% of 120 at 24 rather than 25.
events_needed <- function(size, threshold) {
  ceiling(signif(size * threshold, 12))
}

# How likely a cohort is to show at most, or at least, k events.
cohort_tails <- function(rate, size) {
  if (!is.null(rate$draws)) {
    return(list(
      at_most = function(k) mean(stats::pbinom(k, size, rate$draws)),
      at_least = function(k) {
        mean(stats::pbinom(k - 1, size, rate$draws, lower.tail = FALSE))
      }
    ))
  }
  p <- cohort_probabilities(rate, size)
  at_most <- pmin(cumsum(p), 1)
  at_least <- pmin(rev(cumsum(rev(p))), 1)
  list(
    at_most = function(k) if (k < 0) 0 else at_most[k + 1],
    at_least = function(k) if (k > size) 0 else at_least[k + 1]
  )
}

# The fewest events that hold at least probability q, found by halving.
cohort_quantile <- function(tails, size, q) {
  low <- 0
  high <- size
  while (low < high) {
    middle <- floor((low + high) / 2)
    if (tails$at_most(middle) >= q - 1e-12) {
      high <- middle
    } else {
      low <- middle + 1
    }
  }
  low
}

cohort_summary <- function(rate, size, threshold, coverage = 0.9) {
  tails <- cohort_tails(rate, size)
  events <- vapply(
    c((1 - coverage) / 2, 0.5, (1 + coverage) / 2),
    function(q) cohort_quantile(tails, size, q),
    numeric(1)
  )
  s <- rate_summary(rate, threshold)
  # The variance of a cohort's rate is the variance of the underlying rate plus
  # the average binomial variance.
  from_rate <- s$sd^2
  from_cohort <- (s$mean * (1 - s$mean) - s$sd^2) / size
  needed <- events_needed(size, threshold)
  list(
    size = size,
    expected_events = size * s$mean,
    lower = events[1],
    median = events[2],
    upper = events[3],
    # Events are whole numbers, so the interval holds at least its coverage.
    interval_probability = tails$at_most(events[3]) -
      tails$at_most(events[1] - 1),
    events_needed = needed,
    probability_at_least = tails$at_least(needed),
    sd_of_rate = sqrt(from_rate + from_cohort),
    # An assumed rate of 0 or 1 leaves no variance to share out.
    share_from_uncertain_rate = if (from_rate == 0) {
      0
    } else {
      from_rate / (from_rate + from_cohort)
    }
  )
}

# P(g(first, second) <= value) for two independent Beta rates, averaged over
# equally likely values of the narrower one. That keeps the average smooth.
rate_contrast_cdf <- function(first, second) {
  sd <- function(r) rate_summary(r, 0.5)$sd
  over_first <- sd(first) <= sd(second)
  fixed <- if (over_first) first else second
  other <- if (over_first) second else first
  n <- 4000
  u <- (seq_len(n) - 0.5) / n
  # Each value is held as a rate and as its distance from 1. A rate very close to
  # 1 is rounded to 1, but the distance is still exact.
  p <- stats::qbeta(u, fixed$alpha, fixed$beta)
  q <- stats::qbeta(u, fixed$beta, fixed$alpha, lower.tail = FALSE)
  # P(other <= limit), or P(other >= limit), given both forms of the limit.
  average <- function(limit, distance) {
    mean(ifelse(
      limit <= 0.5,
      stats::pbeta(limit, other$alpha, other$beta, lower.tail = over_first),
      stats::pbeta(distance, other$beta, other$alpha, lower.tail = !over_first)
    ))
  }
  list(
    difference = function(d) {
      if (over_first) average(p + d, q - d) else average(p - d, q + d)
    },
    ratio = function(r) {
      if (over_first) {
        average(p * r, (1 - r) + q * r)
      } else {
        average(p / r, (r - 1 + q) / r)
      }
    }
  )
}

compare_rates <- function(first, second, sizes, minimum_difference) {
  cdf <- rate_contrast_cdf(first, second)
  solve <- function(f, limits) {
    vapply(
      c(0.05, 0.5, 0.95),
      function(p) {
        # A quantile beyond the search limits is reported at the limit.
        if (f(limits[1]) >= p) {
          return(limits[1])
        }
        if (f(limits[2]) <= p) {
          return(limits[2])
        }
        stats::uniroot(function(z) f(z) - p, limits, tol = 1e-9)$root
      },
      numeric(1)
    )
  }
  difference <- solve(cdf$difference, c(-1, 1))
  # Ratios of small rates span many orders of magnitude, so search their logs.
  ratio <- exp(solve(function(z) cdf$ratio(exp(z)), c(-700, 700)))
  p <- cohort_probabilities(first, sizes[1])
  q <- cohort_probabilities(second, sizes[2])
  # Whole-number arithmetic, so equal rates in unequal cohorts count as ties.
  matched <- seq.int(0, sizes[1]) * sizes[2]
  at_most <- pmin(cumsum(q), 1)[matched %/% sizes[1] + 1]
  tied <- ifelse(matched %% sizes[1] == 0, q[matched %/% sizes[1] + 1], 0)
  list(
    first = first$offer,
    second = second$offer,
    difference = list(
      mean = rate_summary(second, 0.5)$mean - rate_summary(first, 0.5)$mean,
      lower = difference[1],
      median = difference[2],
      upper = difference[3],
      minimum = minimum_difference,
      probability_above_minimum = 1 - cdf$difference(minimum_difference)
    ),
    # A mean is left out: it is infinite when the first rate may be near zero.
    relative_lift = list(
      lower = ratio[1] - 1,
      median = ratio[2] - 1,
      upper = ratio[3] - 1
    ),
    probability_second_higher = 1 - cdf$difference(0),
    cohorts = list(
      sizes = sizes,
      probability_second_higher = sum(p * (1 - at_most)),
      probability_tied = sum(p * tied)
    )
  )
}

rate_basis <- function(x, call = rlang::caller_env()) {
  type <- if (is.list(x)) x$type
  if (!rlang::is_string(type, c("suppose_rate_prior", "suppose_rate_update"))) {
    abort_suppose(
      "{.arg x} must come from {.fn rate_prior} or {.fn update_rate}.",
      call = call
    )
  }
  check_seal(x, type)
  prior <- type == "suppose_rate_prior"
  list(
    id = x$id,
    claim_id = if (prior) x$claim$id else x$claim_id,
    threshold = if (prior) x$claim$threshold else x$threshold,
    offers = lapply(x$offers, `[`, c("offer", "alpha", "beta"))
  )
}

rate_cohort_sizes <- function(
  cohort_size,
  offers,
  call = rlang::caller_env()
) {
  if (!is.null(names(cohort_size))) {
    if (
      anyDuplicated(names(cohort_size)) ||
        !setequal(names(cohort_size), offers)
    ) {
      abort_suppose(
        "Name one {.arg cohort_size} for each offer: {.val {offers}}.",
        call = call
      )
    }
    cohort_size <- unname(cohort_size[offers])
  } else if (length(cohort_size) == 1L) {
    cohort_size <- rep(cohort_size, length(offers))
  }
  if (
    !is.numeric(cohort_size) ||
      length(cohort_size) != length(offers) ||
      !all(is.finite(cohort_size)) ||
      any(cohort_size < 1 | cohort_size > rate_max_cohort) ||
      any(cohort_size != floor(cohort_size))
  ) {
    abort_suppose(
      "{.arg cohort_size} must be a whole number from 1 to {format_count(rate_max_cohort)}, or one named number for each offer.",
      call = call
    )
  }
  as.numeric(cohort_size)
}

#' See what a belief about a rate implies
#'
#' Separates two kinds of uncertainty. The underlying rate is uncertain because
#' nobody knows it. A cohort's result also varies because a finite group never
#' matches the underlying rate exactly. The second kind shrinks as the cohort
#' grows; the first does not.
#'
#' Nothing is simulated. The rate has a Beta distribution and the number of events
#' a Beta-Binomial one, so cohort results are exact. Two offers are compared by
#' numerical integration: the difference is the second rate minus the first, and
#' the relative lift is that difference divided by the first rate.
#' @param x A result of [rate_prior()] or [update_rate()].
#' @param cohort_size How many people are offered it. With two offers, one number
#'   for both or one named number for each.
#' @param threshold Rate to compare with, by default the claim's own. Changing it
#'   changes the question, not the belief.
#' @param minimum_difference With two offers, the smallest difference between the
#'   rates that matters.
#' @return A `suppose_rate_prediction` with exact summaries for each offer, and a
#'   comparison if there are two. Intervals are central 90% intervals.
#' @export
#' @inherit rate_prior examples
predict_rate <- function(
  x,
  cohort_size,
  threshold = NULL,
  minimum_difference = 0
) {
  basis <- rate_basis(x)
  threshold <- threshold %||% basis$threshold
  check_rate_threshold(threshold, "{.arg threshold}")
  check_number(minimum_difference, "minimum_difference", -1, 1)
  offers <- vapply(basis$offers, `[[`, character(1), "offer")
  sizes <- rate_cohort_sizes(cohort_size, offers)
  if (length(offers) == 1L && minimum_difference != 0) {
    abort_suppose("{.arg minimum_difference} needs two offers to compare.")
  }
  seal(
    list(
      basis_id = basis$id,
      claim_id = basis$claim_id,
      threshold = threshold,
      offers = lapply(seq_along(offers), function(i) {
        rate <- basis$offers[[i]]
        c(
          rate,
          list(
            rate = rate_summary(rate, threshold),
            cohort = cohort_summary(rate, sizes[i], threshold)
          )
        )
      }),
      comparison = if (length(offers) == 2L) {
        compare_rates(
          basis$offers[[1]],
          basis$offers[[2]],
          sizes,
          minimum_difference
        )
      },
      method = "beta-binomial-exact-v1",
      created_at = now_utc()
    ),
    "suppose_rate_prediction"
  )
}

#' Explore a what-if question about a rate
#'
#' A scenario says what would follow under conditions you choose, such as a larger
#' cohort or another price. It is not a forecast. It has no probability of
#' happening, no deadline, and nothing is committed.
#'
#' The model has one rate for each offer and does not know what a new price or
#' region would do to it. When you name `conditions`, either state the rate you
#' assume under them, or accept that the scenario uses the offer's rate
#' unchanged. The result says which of the two applies.
#' @param x A result of [rate_prior()] or [update_rate()].
#' @param label Short name for the scenario.
#' @param cohort_size How many people are offered it.
#' @param offer Which offer the scenario starts from. Needed when there are two.
#' @param conditions Named character vector of the conditions that differ, such
#'   as `c(price = "$6,500")`.
#' @param assumed_rate Rate to take as given, or `NULL` to keep the uncertain
#'   rate of the offer. With a given rate, only chance variation remains.
#' @param threshold Rate to compare with, by default the claim's own.
#' @return A `suppose_rate_scenario`.
#' @seealso [predict_rate()]
#' @export
#' @examples
#' adoption <- claim(
#'   "At least 20% of eligible accounts will buy the migration service.",
#'   author = "Product lead",
#'   target = "Share of eligible accounts that buy within 60 days",
#'   scope = "Accounts on the legacy plan, offered the service at $5,000",
#'   threshold = 0.2
#' )
#' prior <- rate_prior(adoption, rate_judgment(
#'   "Migration service at $5,000",
#'   values = c(0.10, 0.30),
#'   probabilities = c(0.05, 0.95),
#'   author = "Product lead",
#'   answer = "Between 10% and 30%, with 90% probability."
#' ))
#' rate_scenario(prior, "Pilot region only", cohort_size = 25)
#' rate_scenario(
#'   prior,
#'   "Higher price",
#'   cohort_size = 120,
#'   conditions = c(price = "$6,500"),
#'   assumed_rate = 0.12
#' )
rate_scenario <- function(
  x,
  label,
  cohort_size,
  offer = NULL,
  conditions = NULL,
  assumed_rate = NULL,
  threshold = NULL
) {
  basis <- rate_basis(x)
  check_text(label, "label")
  offers <- vapply(basis$offers, `[[`, character(1), "offer")
  if (is.null(offer)) {
    if (length(offers) > 1L) {
      abort_suppose(
        "Choose the {.arg offer} the scenario starts from: {.val {offers}}."
      )
    }
    offer <- offers
  }
  check_text(offer, "offer")
  if (!offer %in% offers) {
    abort_suppose(
      "{.arg offer} must be one the belief covers: {.val {offers}}."
    )
  }
  size <- rate_cohort_sizes(unname(cohort_size), offer)
  if (!is.null(conditions)) {
    check_strings(conditions, "conditions")
    if (
      is.null(names(conditions)) ||
        !all(nzchar(names(conditions))) ||
        anyDuplicated(names(conditions))
    ) {
      abort_suppose(
        "Name each condition once, as in {.code c(price = \"$6,500\")}."
      )
    }
  }
  if (!is.null(assumed_rate)) {
    check_number(assumed_rate, "assumed_rate", 0, 1)
  }
  threshold <- threshold %||% basis$threshold
  check_rate_threshold(threshold, "{.arg threshold}")
  rate <- basis$offers[[match(offer, offers)]]
  if (!is.null(assumed_rate)) {
    rate <- list(offer = offer, assumed = assumed_rate)
  }
  seal(
    list(
      basis_id = basis$id,
      claim_id = basis$claim_id,
      label = label,
      offer = offer,
      conditions = as.list(conditions),
      assumed_rate = assumed_rate,
      threshold = threshold,
      rate = rate_summary(rate, threshold),
      cohort = cohort_summary(rate, size, threshold),
      statement = c(
        "A scenario, not a forecast: it has no probability, no deadline and no commitment.",
        if (!is.null(assumed_rate)) {
          "The rate is assumed, so only chance variation between cohorts remains."
        } else if (length(conditions)) {
          "The offer's rate is used unchanged. The model does not know what the stated conditions would do to it."
        }
      ),
      method = "beta-binomial-exact-v1",
      created_at = now_utc()
    ),
    "suppose_rate_scenario"
  )
}

# One decimal, or more when a rate is so close to 0% or 100% that it would look
# like either.
format_rate <- function(x) {
  percent <- 100 * x
  gap <- pmin(abs(percent), abs(100 - abs(percent)))
  decimals <- ifelse(gap >= 1 | gap < 1e-6, 1, 1 - floor(log10(gap)))
  sprintf("%.*f%%", as.integer(decimals), percent)
}

# A chance is never shown as 0 or 1. When it comes out as exactly that, it was
# rounded, or every simulated draw agreed.
format_chance <- function(x) {
  if (x > 0.999) {
    "more than 0.999"
  } else if (x < 0.001) {
    "less than 0.001"
  } else {
    as.character(round(x, 3))
  }
}

# 100,000, not 1e+05.
format_count <- function(x) {
  format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
}

# Differences between rates are percentage points, not percent of a rate.
format_points <- function(x) {
  sprintf("%.1f", 100 * x)
}

rate_print_cohort <- function(rate, cohort, threshold, assumed = FALSE) {
  if (assumed) {
    cli::cli_text("Assumed rate: {format_rate(rate$mean)}.")
  } else {
    cli::cli_text(
      "Underlying rate: {format_rate(rate$median)}, central 90% interval {format_rate(rate$lower)} to {format_rate(rate$upper)}. Chance it is at least {format_rate(threshold)}: {format_chance(rate$probability_at_least)}."
    )
  }
  cli::cli_text(
    "In a cohort of {format_count(cohort$size)}: {format_count(cohort$lower)} to {format_count(cohort$upper)} events, median {format_count(cohort$median)}. Chance of at least {format_count(cohort$events_needed)}, the fewest that reach {format_rate(threshold)}: {format_chance(cohort$probability_at_least)}."
  )
}

#' @export
print.suppose_rate_judgment <- function(x, ...) {
  check_seal(x, "suppose_rate_judgment")
  cli::cli_h2("Judgment about a rate")
  cli::cli_text("{x$offer}")
  cli::cli_text("{x$author}: {x$answer}")
  for (issue in x$issues) {
    cli::cli_text("{issue}")
  }
  invisible(x)
}

#' @export
print.suppose_rate_prior <- function(x, ...) {
  check_seal(x, "suppose_rate_prior")
  cli::cli_h2("Proposed belief about a rate")
  for (offer in x$offers) {
    s <- rate_summary(offer, x$claim$threshold)
    cli::cli_text(
      "{offer$offer}: {format_rate(s$median)}, central 90% interval {format_rate(s$lower)} to {format_rate(s$upper)}. Beta({signif(offer$alpha, 3)}, {signif(offer$beta, 3)}), worth about {format_count(signif(offer$worth_outcomes, 2))} earlier outcomes."
    )
  }
  cli::cli_text(
    "Largest mismatch with the stated rates: {format_points(x$max_error)} percentage points. Within tolerance: {x$fit_ok}."
  )
  for (note in x$notes) {
    cli::cli_text("{note}")
  }
  cli::cli_text("Matching a judgment is not evidence that it is right.")
  invisible(x)
}

#' @export
print.suppose_rate_prediction <- function(x, ...) {
  check_seal(x, "suppose_rate_prediction")
  cli::cli_h2("What the belief implies")
  for (offer in x$offers) {
    if (length(x$offers) > 1L) {
      cli::cli_h3("{offer$offer}")
    }
    rate_print_cohort(offer$rate, offer$cohort, x$threshold)
    cli::cli_text(
      "{format_rate(offer$cohort$share_from_uncertain_rate)} of the variance in the cohort's rate comes from not knowing the underlying rate; the rest is chance."
    )
  }
  if (!is.null(x$comparison)) {
    d <- x$comparison$difference
    l <- x$comparison$relative_lift
    cli::cli_h3("{x$comparison$second}, compared with {x$comparison$first}")
    cli::cli_text(
      "Difference in rates: {format_points(d$median)} percentage points, central 90% interval {format_points(d$lower)} to {format_points(d$upper)}. Relative lift: {format_rate(l$median)}, central 90% interval {format_rate(l$lower)} to {format_rate(l$upper)}."
    )
    cli::cli_text(
      "Chance of a higher underlying rate: {format_chance(x$comparison$probability_second_higher)}. Chance of a higher rate in these cohorts: {format_chance(x$comparison$cohorts$probability_second_higher)}."
    )
  }
  invisible(x)
}

#' @export
print.suppose_rate_scenario <- function(x, ...) {
  check_seal(x, "suppose_rate_scenario")
  cli::cli_h2("Scenario: {x$label}")
  cli::cli_text("{x$offer}")
  for (name in names(x$conditions)) {
    cli::cli_text("{name}: {x$conditions[[name]]}")
  }
  rate_print_cohort(
    x$rate,
    x$cohort,
    x$threshold,
    assumed = !is.null(x$assumed_rate)
  )
  for (line in x$statement) {
    cli::cli_text("{line}")
  }
  invisible(x)
}
