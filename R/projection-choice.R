# What a person decides after a comparison of submodels. Only record_projection()
# makes one, and later ones are added after earlier ones.

projection_choice <- function(
  projection,
  selected_size,
  submodel,
  reason,
  author,
  reviewed,
  call = rlang::caller_env()
) {
  keep <- identical(selected_size, "keep_reference")
  if (!keep) {
    if (!is.numeric(selected_size)) {
      abort_suppose(
        "{.arg selected_size} must be a number of terms, or {.val keep_reference}.",
        call = call
      )
    }
    check_count(
      selected_size,
      "selected_size",
      0,
      max(projection$path$size)
    )
    if (selected_size %in% projection$reference_size) {
      abort_suppose(
        "Size {selected_size} has every term, so it is the reference model itself. Use {.val keep_reference}.",
        call = call
      )
    }
  }
  if (!isTRUE(reviewed)) {
    abort_suppose(
      c(
        "Review the comparison before you record a decision.",
        "i" = "Look at the scores, the predictors that move together, the concerns and the limitations. Then set {.code reviewed = TRUE}."
      ),
      "review",
      call = call
    )
  }
  check_text(reason, "reason")
  check_text(author, "author")
  terms <- if (!keep) projection_terms(projection, selected_size)
  if (!is.null(submodel)) {
    validate_model_world(submodel)
    if (!is_submodel_of(submodel, projection)) {
      abort_suppose(
        "{.arg submodel} was not made from this comparison. Make it with {.fn project_submodel}.",
        "reference",
        call = call
      )
    }
    if (!keep) {
      terms <- submodel$selected_terms
      if (length(terms) != selected_size) {
        abort_suppose(
          "{.arg submodel} has {length(terms)} term{?s}, but {.arg selected_size} is {selected_size}.",
          "reference",
          call = call
        )
      }
    }
  }
  seal(
    list(
      projection_id = projection$id,
      reference_model_id = projection$reference$model_id,
      choice = if (keep) "keep_reference" else "submodel",
      selected_size = if (!keep) as.integer(selected_size),
      selected_terms = terms,
      submodel_id = submodel$id,
      reason = reason,
      author = author,
      reviewed = TRUE,
      created_at = now_utc()
    ),
    "suppose_projection_choice"
  )
}

# The terms the search had found by this size.
projection_terms <- function(projection, size) {
  path <- projection$path
  path$term[path$size > 0 & path$size <= size]
}

is_submodel_of <- function(world, projection) {
  identical(world$projection_id, projection$id) &&
    identical(world$reference_model_id, projection$reference$model_id)
}

validate_projection_choices <- function(x) {
  choices <- x$projection_choices
  if (is.null(choices)) {
    return(invisible(x))
  }
  if (x$schema_version < 18L || !is.list(choices)) {
    abort_suppose("Invalid collection of decisions about submodels.", "record")
  }
  by_id <- function(items) {
    items <- items %||% list()
    stats::setNames(items, vapply(items, `[[`, character(1), "id"))
  }
  projections <- by_id(x$projections)
  worlds <- by_id(x$model_worlds)
  for (choice in choices) {
    check_seal(choice, "suppose_projection_choice")
    for (field in c("projection_id", "reason", "author", "created_at")) {
      check_text(choice[[field]], field)
    }
    projection <- projections[[choice$projection_id]]
    if (is.null(projection)) {
      abort_suppose(
        "A decision about submodels names a comparison that is not in the record.",
        "reference"
      )
    }
    submodel <- if (!is.null(choice$submodel_id)) {
      check_text(choice$submodel_id, "submodel_id")
      worlds[[choice$submodel_id]]
    }
    if (
      !identical(
        choice$reference_model_id,
        projection$reference$model_id
      ) ||
        (!is.null(choice$submodel_id) &&
          (is.null(submodel) || !is_submodel_of(submodel, projection)))
    ) {
      abort_suppose(
        "A decision about submodels names a snapshot of something else.",
        "reference"
      )
    }
    if (
      !isTRUE(choice$reviewed) || !choice_agrees(choice, projection, submodel)
    ) {
      abort_suppose(
        "A decision about submodels does not match its comparison.",
        "record"
      )
    }
  }
  if (anyDuplicated(vapply(choices, `[[`, character(1), "id"))) {
    abort_suppose("Duplicate decisions about submodels.", "record")
  }
  invisible(x)
}

choice_agrees <- function(choice, projection, submodel) {
  size <- choice$selected_size
  if (identical(choice$choice, "keep_reference")) {
    return(is.null(size) && is.null(choice$selected_terms))
  }
  # Straight from JSON, no terms at all are an empty list.
  terms <- function(x) unlist(x) %||% character()
  identical(choice$choice, "submodel") &&
    is.numeric(size) &&
    length(size) == 1L &&
    size %in% setdiff(projection$path$size, projection$reference_size) &&
    length(choice$selected_terms) == size &&
    identical(
      terms(choice$selected_terms),
      if (is.null(submodel)) {
        projection_terms(projection, size)
      } else {
        terms(submodel$selected_terms)
      }
    )
}

# A person may prefer a term that the search left for later, such as a cheaper
# one that moves with it. Then no score describes the choice.
choice_scored <- function(choice, projection) {
  identical(choice$choice, "keep_reference") ||
    setequal(
      choice$selected_terms,
      projection_terms(projection, choice$selected_size)
    )
}

projection_choice_text <- function(choice, projection) {
  if (identical(choice$choice, "keep_reference")) {
    return("kept the reference model")
  }
  terms <- choice$selected_terms
  paste0(
    "chose size ",
    choice$selected_size,
    " (",
    if (length(terms)) paste(terms, collapse = ", ") else "no predictors",
    ")",
    if (!choice_scored(choice, projection)) {
      ", which the comparison did not score"
    }
  )
}

choices_about <- function(x, projection) {
  Filter(
    function(choice) identical(choice$projection_id, projection$id),
    x$projection_choices
  )
}

# What chat and hosts read: each comparison with the decisions about it, oldest
# first.
projection_inventory <- function(x) {
  lapply(x$projections, function(p) {
    rows <- projection_rows(p)
    list(
      id = p$id,
      reference = p$reference[c(
        "model_id",
        "title",
        "formula",
        "family",
        "outcome_units",
        "rows"
      )],
      validation = p$validation[c(
        "scheme",
        "fold_basis",
        "known_groups",
        "known_groups_reason"
      )],
      sizes = lapply(seq_len(nrow(rows)), function(i) {
        list(
          size = rows$size[i],
          adds = rows$adds[i],
          elpd_diff = rows$difference[i],
          elpd_diff_se = rows$se[i],
          found_by_share_of_folds = if (!is.na(rows$found_by[i])) {
            rows$found_by[i]
          },
          total_cost = rows$cost[i]
        )
      }),
      reference_size = p$reference_size,
      suggested_size = p$suggested_size,
      cost_units = p$costs$units,
      correlated = plain(p$correlated),
      concerns = p$concerns,
      limitations = p$limitations,
      created_at = p$provenance$created_at,
      decisions = lapply(choices_about(x, p), function(choice) {
        c(
          plain(choice[setdiff(
            names(choice),
            c("projection_id", "reference_model_id", "reviewed", "type")
          )]),
          list(scored = choice_scored(choice, p))
        )
      })
    )
  })
}
