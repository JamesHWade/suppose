# What the workbench says about a comparison of submodels, and what a person can
# decide about it. These functions know nothing about Shiny.

# The snapshots in a record that were made from this comparison.
submodels_of <- function(record, projection) {
  Filter(
    function(world) is_submodel_of(world, projection),
    record$model_worlds
  )
}

# What a person can decide, named by the value that the form sends.
projection_options <- function(record, projection) {
  submodels <- submodels_of(record, projection)
  sizes <- setdiff(projection$path$size, projection$reference_size)
  scored <- lapply(sizes, function(size) {
    terms <- projection_terms(projection, size)
    same <- Filter(function(w) setequal(w$selected_terms, terms), submodels)
    list(
      label = paste0("Use size ", size, ": ", terms_text(terms)),
      size = size,
      terms = terms,
      submodel = if (length(same)) utils::tail(same, 1)[[1]],
      scored = TRUE
    )
  })
  names(scored) <- paste0("size_", sizes)
  by_size <- lapply(scored, `[[`, "terms")
  others <- Filter(
    function(w) {
      !any(vapply(by_size, setequal, logical(1), w$selected_terms))
    },
    submodels
  )
  others <- lapply(others, function(w) {
    list(
      label = paste0(
        "Use ",
        terms_text(w$selected_terms),
        ", which the comparison did not score"
      ),
      size = length(w$selected_terms),
      terms = w$selected_terms,
      submodel = w,
      scored = FALSE
    )
  })
  names(others) <- vapply(others, function(o) o$submodel$id, character(1))
  c(
    list(
      keep_reference = list(
        label = "Keep the reference model",
        size = "keep_reference"
      )
    ),
    scored,
    others
  )
}

terms_text <- function(terms) {
  if (length(terms)) paste(terms, collapse = ", ") else "no predictors"
}

# What a decision gives up and what it saves.
projection_option_lines <- function(projection, option) {
  costs <- unlist(projection$costs$predictors)
  units <- projection$costs$units
  if (identical(option$size, "keep_reference")) {
    used <- names(costs) %||%
      unlist(lapply(projection$path$term, term_predictors))
    return(c(
      "Nothing changes: every predictor stays.",
      if (!is.null(units)) {
        sprintf(
          "Measuring them all costs %s %s.",
          format_cost(sum(costs)),
          units
        )
      },
      substitute_lines(projection, used)
    ))
  }
  row <- projection_rows(projection)
  row <- row[row$size == option$size, ]
  cost <- if (!is.null(units)) {
    if (option$scored) {
      row$cost
    } else {
      # The formula also has any offset, which every submodel keeps.
      used <- all.vars(str2lang(option$submodel$formula)[[3]])
      sum(costs[names(costs) %in% used])
    }
  }
  c(
    if (option$scored) {
      sprintf(
        "Its expected log predictive density is %.1f %s that of the reference model (standard error %.1f).",
        abs(row$difference),
        if (row$difference < 0) "below" else "above",
        row$se
      )
    } else {
      "The comparison did not score these terms together, so it cannot say what they lose."
    },
    if (!is.null(units)) {
      sprintf(
        "Measuring its predictors costs %s instead of %s %s.",
        format_cost(cost),
        format_cost(sum(costs)),
        units
      )
    },
    substitute_lines(
      projection,
      unlist(lapply(option$terms, term_predictors))
    )
  )
}

format_cost <- function(x) format(x, trim = TRUE, big.mark = ",")

# Predictors that move together, seen from a set of predictors in use.
substitute_lines <- function(projection, used) {
  costs <- projection$costs$predictors
  unlist(lapply(projection$correlated$pairs, function(pair) {
    both <- c(pair$first, pair$second)
    inside <- both[both %in% used]
    outside <- setdiff(both, inside)
    if (!length(inside)) {
      return(NULL)
    }
    together <- sprintf("(%s %.2f)", pair$kind, pair$value)
    if (!length(outside)) {
      return(sprintf(
        "It uses both %s and %s, which move together %s. One of them may be enough.",
        pair$first,
        pair$second,
        together
      ))
    }
    cheaper <- !is.null(costs) && costs[[outside]] < costs[[inside]]
    paste0(
      sprintf(
        "It uses %s but not %s. They move together %s, so these data cannot show which one matters.",
        inside,
        outside,
        together
      ),
      if (cheaper) {
        sprintf(
          " %s costs %s instead of %s %s.",
          outside,
          format_cost(costs[[outside]]),
          format_cost(costs[[inside]]),
          projection$costs$units
        )
      }
    )
  }))
}

# How the reference model and its refits were computed.
projection_diagnostic_lines <- function(projection) {
  d <- projection$diagnostics
  sampling <- function(who, d) {
    said <- function(value, format) {
      if (is.null(value)) "not available" else sprintf(format, value)
    }
    sprintf(
      "%s: largest R-hat %s, smallest effective sample size %s, divergent transitions %s.",
      who,
      said(d$max_rhat, "%.3f"),
      said(d$min_bulk_ess, "%.0f"),
      said(d$divergences, "%.0f")
    )
  }
  c(
    sampling("Reference model", d),
    if (!is.null(d$folds)) sampling("Models refitted for the folds", d$folds),
    if (!is.null(d$pareto_k)) {
      sprintf(
        "Leave-one-out: Pareto k is above %.2f for %s of %s observations.",
        d$pareto_k$threshold,
        format_count(d$pareto_k$high),
        format_count(d$pareto_k$rows)
      )
    }
  )
}

# What was left out to score the submodels.
projection_validation_text <- function(projection) {
  v <- projection$validation
  basis <- switch(
    v$fold_basis %||% "loo",
    loo = "one observation at a time",
    group = "whole groups",
    time = "blocks of time",
    folds = "the supplied folds"
  )
  paste0(
    "Scores leave out ",
    basis,
    if (!is.null(v$fold_rows)) sprintf(" (%d folds)", length(v$fold_rows)),
    ", and the search was repeated each time."
  )
}
