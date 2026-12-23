# Fixed and data-learned Box-Cox outcome transforms for conjugate regression,
# with exact Jacobian-adjusted original-scale LOO and draw-based
# back-transformation.

#' Specify an outcome transformation for Bayesian regression
#'
#' Configures an explicit outcome transformation on the response `y > 0` for
#' [regression_model()] or [regression_prior()]. Fixed transforms use a
#' pre-specified Box-Cox parameter `lambda` (`"log"` uses `lambda = 0`,
#' `"sqrt"` uses `lambda = 0.5`, and `"box_cox"` uses a caller-supplied finite
#' `lambda`). `"box_cox_learned"` estimates `lambda` via bounded profile
#' log-likelihood inside `bounds` during [fit_regression()] and separately
#' inside every leave-one-out fold using only training observations `y[-i]`.
#'
#' Priors are always specified and validated on the **modeled (transformed)
#' scale**. Leave-one-out log predictive scores add the exact Jacobian
#' `(lambda - 1) * log(y_i)` so competing models compare on the **original
#' outcome scale**. Unless `lambda` is zero, some modeled values match no
#' positive outcome. Scores, like the back-transformed predictions, leave those
#' values out.
#'
#' @param kind One of `"none"`, `"log"`, `"sqrt"`, `"box_cox"`, or
#'   `"box_cox_learned"`.
#' @param lambda Required finite scalar Box-Cox power when `kind = "box_cox"`.
#'   Must be `NULL` for other kinds.
#' @param bounds Strictly increasing finite length-2 numeric bounds for
#'   `kind = "box_cox_learned"`; default `c(-2, 2)`.
#' @return An object of class `suppose_outcome_transform`.
#' @export
outcome_transform <- function(
  kind = c("none", "log", "sqrt", "box_cox", "box_cox_learned"),
  lambda = NULL,
  bounds = c(-2, 2)
) {
  kind <- rlang::arg_match(kind)
  if (identical(kind, "box_cox")) {
    if (is.null(lambda)) {
      abort_suppose(
        "Supply a finite numeric {.arg lambda} when {.code kind = \"box_cox\"}.",
        "transform"
      )
    }
    check_number(lambda, "lambda", -5, 5)
    resolved_lambda <- unname(as.numeric(lambda))
    resolved_bounds <- NULL
    learned <- FALSE
    label <- sprintf(
      "Box-Cox (lambda = %s)",
      format(resolved_lambda, digits = 4, trim = TRUE)
    )
  } else {
    if (!is.null(lambda)) {
      abort_suppose(
        "Supply {.arg lambda} only when {.code kind = \"box_cox\"}.",
        "transform"
      )
    }
    if (identical(kind, "none")) {
      resolved_lambda <- NULL
      resolved_bounds <- NULL
      learned <- FALSE
      label <- "none"
    } else if (identical(kind, "log")) {
      resolved_lambda <- 0
      resolved_bounds <- NULL
      learned <- FALSE
      label <- "log(y) [lambda = 0]"
    } else if (identical(kind, "sqrt")) {
      resolved_lambda <- 0.5
      resolved_bounds <- NULL
      learned <- FALSE
      label <- "sqrt Box-Cox [lambda = 0.5]"
    } else {
      if (
        !is.numeric(bounds) ||
          length(bounds) != 2L ||
          !all(is.finite(bounds)) ||
          bounds[1] >= bounds[2] ||
          bounds[1] < -5 ||
          bounds[2] > 5
      ) {
        abort_suppose(
          "{.arg bounds} must be two strictly increasing finite numbers within [-5, 5].",
          "transform"
        )
      }
      resolved_lambda <- NULL
      resolved_bounds <- unname(as.numeric(bounds))
      learned <- TRUE
      label <- sprintf(
        "learned Box-Cox (lambda in [%s, %s])",
        format(resolved_bounds[1], digits = 4, trim = TRUE),
        format(resolved_bounds[2], digits = 4, trim = TRUE)
      )
    }
  }
  structure(
    list(
      type = "suppose_outcome_transform",
      kind = kind,
      lambda = resolved_lambda,
      bounds = resolved_bounds,
      learned = learned,
      label = label
    ),
    class = c("suppose_outcome_transform", "list")
  )
}

#' @export
print.suppose_outcome_transform <- function(x, ...) {
  cli::cli_text("Outcome transform: {.field {x$label}}")
  if (outcome_transform_is_active(x)) {
    cli::cli_bullets(c(
      "i" = "Domain: strictly positive outcomes ({.code y > 0}).",
      "i" = if (isTRUE(x$learned)) {
        "Lambda is learned from training outcomes via profile log-likelihood (nested inside every LOO fold)."
      } else {
        "Lambda is fixed a priori; priors apply on the modeled (transformed) scale."
      }
    ))
  }
  invisible(x)
}

as_outcome_transform <- function(x, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(outcome_transform("none"))
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (identical(x, "box_cox")) {
      abort_suppose(
        "Use {.code outcome_transform(\"box_cox\", lambda = ...)} to supply a fixed Box-Cox power.",
        "transform",
        call = call
      )
    }
    if (!x %in% c("none", "log", "sqrt", "box_cox_learned")) {
      abort_suppose(
        "Unsupported outcome transform {.val {x}}; choose {.val none}, {.val log}, {.val sqrt}, {.val box_cox}, or {.val box_cox_learned}.",
        "transform",
        call = call
      )
    }
    return(outcome_transform(x))
  }
  if (is.list(x) && identical(x$type, "suppose_outcome_transform")) {
    return(outcome_transform(
      kind = x$kind,
      lambda = if (identical(x$kind, "box_cox")) x$lambda else NULL,
      bounds = if (identical(x$kind, "box_cox_learned")) {
        x$bounds %||% c(-2, 2)
      } else {
        c(-2, 2)
      }
    ))
  }
  if (is.list(x) && is.character(x$kind) && length(x$kind) == 1L) {
    return(outcome_transform(
      kind = x$kind,
      lambda = if (identical(x$kind, "box_cox")) x$lambda else NULL,
      bounds = if (identical(x$kind, "box_cox_learned")) {
        x$bounds %||% c(-2, 2)
      } else {
        c(-2, 2)
      }
    ))
  }
  abort_suppose(
    "{.arg outcome_transform} must be {.val none}, {.val log}, {.val sqrt}, {.val box_cox_learned}, or built with {.fn outcome_transform}.",
    "transform",
    call = call
  )
}

outcome_transform_is_active <- function(ot) {
  !is.null(ot) && !identical(ot$kind, "none")
}

outcome_transform_signature <- function(ot) {
  ot <- as_outcome_transform(ot)
  object_id(list(kind = ot$kind, lambda = ot$lambda, bounds = ot$bounds))
}

check_positive_outcomes <- function(y, ot, call = rlang::caller_env()) {
  if (!outcome_transform_is_active(ot)) {
    return(invisible(y))
  }
  if (!is.numeric(y) || any(!is.finite(y)) || any(y <= 0)) {
    abort_suppose(
      "Outcome transform {.val {ot$label}} requires strictly positive outcomes ({.code y > 0}); found non-positive or non-finite values.",
      "domain",
      call = call
    )
  }
  invisible(y)
}

box_cox_forward <- function(y, lambda) {
  if (any(!is.finite(y) | y <= 0)) {
    abort_suppose(
      "Box-Cox transformation requires strictly positive outcomes ({.code y > 0}).",
      "domain"
    )
  }
  if (abs(lambda) <= 1e-7) {
    ly <- log(y)
    out <- ly * (1 + (lambda * ly) / 2 + (lambda * ly)^2 / 6)
  } else {
    out <- (y^lambda - 1) / lambda
  }
  if (!all(is.finite(out))) {
    abort_suppose(
      "Box-Cox outcome transform exceeds the supported numerical range.",
      "computation"
    )
  }
  out
}

box_cox_jacobian <- function(y, lambda) {
  (lambda - 1) * log(y)
}

# The log share of a predictive distribution that positive outcomes can reach. A
# power other than zero bounds the modeled scale at -1 / lambda, but a Student-t
# has no bound. Back-transformed predictions drop draws past it, so a score for
# the same predictions has to divide by what is left.
box_cox_log_reachable <- function(mean, scale, df, lambda) {
  if (abs(lambda) <= 1e-7) {
    return(0)
  }
  stats::pt(
    sign(lambda) * (mean + 1 / lambda) / scale,
    df = df,
    log.p = TRUE
  )
}

box_cox_inverse <- function(z, lambda) {
  if (abs(lambda) <= 1e-8) {
    domain_ok <- is.finite(z)
    finite_ok <- domain_ok & (z <= 700) & (z >= -700)
    vals <- rep(NA_real_, length(z))
    if (any(finite_ok)) {
      vals[finite_ok] <- exp(z[finite_ok])
    }
  } else {
    arg <- lambda * z + 1
    domain_ok <- is.finite(arg) & (arg > 0)
    vals <- rep(NA_real_, length(z))
    finite_ok <- rep(FALSE, length(z))
    if (any(domain_ok)) {
      log_y <- log(arg[domain_ok]) / lambda
      ok_sub <- is.finite(log_y) & (log_y <= 700) & (log_y >= -700)
      idx <- which(domain_ok)
      finite_ok[idx[ok_sub]] <- TRUE
      vals[idx[ok_sub]] <- exp(log_y[ok_sub])
    }
  }
  list(
    values = vals,
    domain_valid = domain_ok,
    valid = finite_ok,
    domain_violation_rate = mean(!domain_ok),
    overflow_rate = mean(domain_ok & !finite_ok)
  )
}

estimate_box_cox_lambda <- function(design, y, bounds = c(-2, 2)) {
  if (any(!is.finite(y) | y <= 0)) {
    abort_suppose(
      "Learned Box-Cox requires strictly positive outcomes ({.code y > 0}).",
      "domain"
    )
  }
  n <- length(y)
  sum_log_y <- sum(log(y))
  profile_ll <- function(lam) {
    z <- tryCatch(box_cox_forward(y, lam), error = function(e) NA_real_)
    if (!all(is.finite(z))) {
      return(-Inf)
    }
    fit <- stats::lm.fit(design, z)
    rss <- sum(fit$residuals^2)
    if (!is.finite(rss) || rss <= 0) {
      return(-Inf)
    }
    -0.5 * n * log(rss / n) + (lam - 1) * sum_log_y
  }
  grid <- seq(bounds[1], bounds[2], length.out = 41L)
  vals <- vapply(grid, profile_ll, numeric(1))
  if (!any(is.finite(vals))) {
    abort_suppose(
      "Could not estimate Box-Cox lambda on this dataset; review outcome scaling or use a fixed transform.",
      "computation"
    )
  }
  best_i <- which.max(vals)
  lo <- grid[max(1L, best_i - 1L)]
  hi <- grid[min(length(grid), best_i + 1L)]
  opt <- stats::optimize(
    profile_ll,
    interval = c(lo, hi),
    maximum = TRUE,
    tol = 1e-8
  )
  candidates <- c(bounds[1], bounds[2], grid[best_i], opt$maximum)
  scores <- c(
    vals[1],
    vals[length(vals)],
    vals[best_i],
    opt$objective
  )
  best <- candidates[which.max(scores)]
  if (!is.finite(best)) {
    abort_suppose(
      "Estimated Box-Cox lambda is not finite.",
      "computation"
    )
  }
  unname(best)
}

regression_backtransform_rows <- function(
  z_rows,
  lambda,
  draws = 2000L,
  seed = 1L
) {
  withr::with_seed(seed, {
    out_rows <- lapply(z_rows, function(row) {
      t_mean <- stats::rt(draws, df = row$df)
      t_out <- stats::rt(draws, df = row$df)
      z_mean <- row$mean + t_mean * row$mean_scale
      z_out <- row$mean + t_out * row$outcome_scale
      inv_mean <- box_cox_inverse(z_mean, lambda)
      inv_out <- box_cox_inverse(z_out, lambda)
      q_mean <- if (any(inv_mean$valid)) {
        unname(stats::quantile(
          inv_mean$values[inv_mean$valid],
          c(0.05, 0.5, 0.95)
        ))
      } else {
        c(NA_real_, NA_real_, NA_real_)
      }
      q_out <- if (any(inv_out$valid)) {
        unname(stats::quantile(
          inv_out$values[inv_out$valid],
          c(0.05, 0.5, 0.95)
        ))
      } else {
        c(NA_real_, NA_real_, NA_real_)
      }
      list(
        observation_id = row$observation_id,
        mean = q_mean[2],
        df = row$df,
        mean_scale = row$mean_scale,
        outcome_scale = row$outcome_scale,
        mean_lower = q_mean[1],
        mean_upper = q_mean[3],
        outcome_lower = q_out[1],
        outcome_upper = q_out[3],
        modeled_mean = row$mean,
        modeled_mean_lower = row$mean_lower,
        modeled_mean_upper = row$mean_upper,
        modeled_outcome_lower = row$outcome_lower,
        modeled_outcome_upper = row$outcome_upper,
        domain_violation_rate_mean = inv_mean$domain_violation_rate,
        domain_violation_rate_outcome = inv_out$domain_violation_rate,
        domain_violation = inv_mean$domain_violation_rate > 0 ||
          inv_out$domain_violation_rate > 0,
        backtransformed = TRUE,
        summary_statistic = "median"
      )
    })
    max_mean_viol <- max(vapply(
      out_rows,
      `[[`,
      numeric(1),
      "domain_violation_rate_mean"
    ))
    max_out_viol <- max(vapply(
      out_rows,
      `[[`,
      numeric(1),
      "domain_violation_rate_outcome"
    ))
    max_viol <- max(max_mean_viol, max_out_viol)
    warning_text <- if (max_viol > 0) {
      sprintf(
        "Box-Cox domain violation: up to %.1f%% of simulated draws crossed lambda * z + 1 <= 0 (lambda = %.4g) and cannot be back-transformed to original outcome units. Reported original-unit intervals condition on valid draws only.",
        100 * max_viol,
        lambda
      )
    } else {
      NULL
    }
    list(
      rows = out_rows,
      max_domain_violation_rate = max_viol,
      domain_warning = warning_text
    )
  })
}

# A learned lambda sets the modeled scale only once outcomes are seen, so a prior
# can turn out to have been written for another scale. That prior then dominates
# the fit and its leave-one-out score, which reads as a poor transform.
learned_scale_warning <- function(z, prior_rows, prior, lambda) {
  outside <- mean(
    z < vapply(prior_rows, `[[`, numeric(1), "outcome_lower") |
      z > vapply(prior_rows, `[[`, numeric(1), "outcome_upper")
  )
  noise_sd <- sqrt(prior$rate / (prior$shape - 1))
  if (outside <= 0.5 && noise_sd <= stats::sd(z)) {
    return(NULL)
  }
  sprintf(
    "This prior does not fit the learned scale. At lambda = %.3g the modeled outcomes average %.3g with SD %.3g, but the prior expects %.3g with measurement SD %.3g. It can dominate this fit and its leave-one-out score, so do not read the score as evidence about the transform. Use a fixed transform, whose scale is known in advance, or restate the prior for this scale and fit again.",
    lambda,
    mean(z),
    stats::sd(z),
    prior$mean[1],
    noise_sd
  )
}

outcome_transform_to_form <- function(ot) {
  ot <- as_outcome_transform(ot)
  out <- list(kind = ot$kind)
  if (identical(ot$kind, "box_cox")) {
    out$lambda <- ot$lambda
  }
  if (identical(ot$kind, "box_cox_learned")) {
    out$bounds <- ot$bounds
  }
  out
}

regression_fit_outcome_transform <- function(fit) {
  fit$outcome_transform %||% outcome_transform("none")
}
