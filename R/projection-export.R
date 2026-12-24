#' See what a smaller version of a model predicts
#'
#' Projects a reference model onto the terms you choose, and predicts the same
#' scenarios as its [inspect_model()] snapshot. The result is a snapshot too, so
#' you can plot one against the other with [plot_model_world()], or review it with
#' [record_model_implication()].
#'
#' A submodel is not fitted to the data. For each posterior draw of the reference
#' model, [projpred](https://mc-stan.org/projpred/) finds the parameters that come
#' closest to that draw's predictions with fewer terms. The snapshot names its
#' reference model in `reference_model_id`, the comparison in `projection_id`, and
#' its terms in `selected_terms`.
#'
#' Choose a `size` or `terms` yourself. The size that a comparison suggests is a
#' rule of thumb, and predictors that move together can stand in for each other.
#' @section Groups:
#' A submodel with a group-level term predicts for a new group or an observed one,
#' as the reference snapshot does. A new group gets one effect in each draw.
#' projpred cannot average over the groups, so such a submodel is refused if
#' `world` was made with `group_scope = "population_mean"`.
#' @param model The `brmsfit` that `world` and `projection` describe.
#' @param world The [inspect_model()] snapshot of the reference model.
#' @param projection A comparison from [compare_submodels()] of the same fit.
#' @param size Number of terms, taken in the order that the comparison found them.
#'   Use 0 for a model with no predictors.
#' @param terms Instead of `size`, the terms themselves, such as
#'   `c("heat", "(1 | site)")`. They must be terms that the comparison looked at.
#' @param title Name for the snapshot. By default, the reference model's title and
#'   the chosen terms.
#' @param draws Number of posterior draws to project, from 50 to 1000. By default,
#'   as many as `world` holds. Models with group-level terms can take minutes.
#' @param seed Random seed, recorded with the result.
#' @return A sealed `suppose_model_world`.
#' @seealso [compare_submodels()]
#' @export
#' @examples
#' \dontrun{
#' comparison <- compare_submodels(fit, world, validation_scheme = "loo")
#' reduced <- project_submodel(fit, world, comparison, size = 1)
#' plot_model_world(world, comparison = reduced)
#' }
project_submodel <- function(
  model,
  world,
  projection,
  size = NULL,
  terms = NULL,
  title = NULL,
  draws = NULL,
  seed = 47L
) {
  check_count(seed, "seed", 0, .Machine$integer.max)
  check_text(title, "title", optional = TRUE)
  rlang::check_installed("brms")
  info <- brms_introspect_model(model)
  spec <- projection_spec(info)
  check_projection_reference(model, info, world)
  validate_projection(projection)
  hashes <- c("model_hash", "data_hash")
  if (
    !identical(projection$reference$model_id, world$id) ||
      !identical(
        unlist(projection$reference[hashes]),
        unlist(world$provenance[hashes])
      )
  ) {
    abort_suppose(
      c(
        "{.arg projection} compares submodels of another snapshot.",
        "i" = "Use the {.arg world} it was made with, or call {.fn compare_submodels} on this one."
      ),
      "model_mismatch"
    )
  }
  terms <- choose_submodel(projection, size, terms)
  check_submodel_groups(terms, world)
  draws <- draws %||% length(world$expected)
  check_count(draws, "draws", 50, 1000)
  if (draws > brms::ndraws(model)) {
    abort_suppose("The model has fewer posterior draws than {.arg draws}.")
  }

  require_projpred()
  found <- projpred_predict(
    model,
    spec,
    terms,
    submodel_newdata(world, model$data),
    draws,
    seed
  )
  out <- seal(
    submodel_world(world, projection, info, spec, terms, found, title, seed),
    "suppose_model_world"
  )
  validate_model_world(out)
  out
}

choose_submodel <- function(
  projection,
  size,
  terms,
  call = rlang::caller_env()
) {
  path <- projection$path
  if (is.null(size) == is.null(terms)) {
    suggested <- projection$suggested_size
    abort_suppose(
      c(
        "Choose a submodel with {.arg size} or with {.arg terms}.",
        "i" = if (!is.null(suggested)) {
          "The comparison suggests size {suggested}. That is a rule of thumb, not a decision."
        }
      ),
      call = call
    )
  }
  if (!is.null(size)) {
    check_count(size, "size", 0, max(path$size))
    terms <- path$term[path$size > 0 & path$size <= size]
  }
  known <- path$term[path$size > 0]
  if (!is.character(terms) || anyNA(terms) || anyDuplicated(terms)) {
    abort_suppose("{.arg terms} must name different terms.", call = call)
  }
  unknown <- setdiff(terms, known)
  if (length(unknown)) {
    abort_suppose(
      c(
        "The comparison did not look at {.val {unknown}}.",
        "i" = "It looked at {.val {known}}."
      ),
      call = call
    )
  }
  if (identical(length(terms), projection$reference_size)) {
    abort_suppose(
      "With every term, this is the reference model itself. Use {.arg world}.",
      call = call
    )
  }
  terms
}

# The groups in terms such as "(1 | site)", as brms names them.
submodel_groups <- function(terms) {
  bars <- grep("|", terms, value = TRUE, fixed = TRUE)
  unique(trimws(sub("\\)$", "", sub("^.*\\|", "", bars))))
}

check_submodel_groups <- function(terms, world, call = rlang::caller_env()) {
  averaged <- Filter(
    function(group) identical(world$group_scope[[group]], "population_mean"),
    submodel_groups(terms)
  )
  if (length(averaged)) {
    abort_suppose(
      c(
        "{.pkg projpred} cannot average a submodel over {.val {averaged}}, as {.arg world} does.",
        "i" = "Make {.arg world} with {.code group_scope = \"new_group\"}, or leave the term out."
      ),
      "unsupported",
      call = call
    )
  }
  invisible(terms)
}

# The scenarios, with categories coded as in the fitting data. A new group is one
# more category.
submodel_newdata <- function(world, data) {
  scenarios <- world_scenarios(world)
  for (name in names(scenarios)) {
    fitted <- data[[name]]
    if (is.factor(fitted)) {
      scenarios[[name]] <- factor(
        scenarios[[name]],
        union(levels(fitted), scenarios[[name]]),
        ordered = is.ordered(fitted)
      )
    }
  }
  scenarios
}

# The reference snapshot, with the submodel's predictions and what is true of it.
submodel_world <- function(
  world,
  projection,
  info,
  spec,
  terms,
  found,
  title,
  seed
) {
  offset <- info$brmsterms$dpars$mu$offset
  used <- unique(c(
    unlist(lapply(terms, function(term) all.vars(str2lang(term)))),
    all.vars(offset)
  ))
  formula <- paste(
    paste(deparse(info$brmsterms$formula[[2]]), collapse = " "),
    "~",
    paste(
      c(
        if (length(terms)) terms else "1",
        if (!is.null(offset)) paste(deparse(offset[[2]]), collapse = " ")
      ),
      collapse = " + "
    )
  )
  out <- unclass(world)
  out$id <- NULL
  out$title <- title %||%
    paste0(
      world$title,
      if (length(terms)) {
        paste0(", using only ", paste(terms, collapse = " + "))
      } else {
        ", using no predictors"
      }
    )
  out$formula <- formula
  out$priors <- "A submodel has no priors of its own. The reference model's snapshot lists the priors behind it."
  out[c("expected", "future")] <- submodel_draws(world, found)
  # New groups are always drawn this way.
  out$sample_new_levels <- if (
    "new_group" %in% unlist(world$group_scope[submodel_groups(terms)])
  ) {
    "gaussian"
  }
  out$structure <- submodel_structure(world, info, terms, formula)
  out$limitations <- c(
    world$limitations,
    submodel_limitations(world, projection, info, spec, terms, used),
    sprintf("projpred warned: %s", found$warnings)
  )
  out$capabilities <- c(world$capabilities, "projected_submodel")
  out$reference_model_id <- world$id
  out$projection_id <- projection$id
  out$selected_terms <- as.character(terms)
  reference <- world$provenance
  out$provenance <- list(
    engine = "projpred",
    version = found$version,
    brms_version = as.character(utils::packageVersion("brms")),
    # A submodel is not the fit it came from, so it has its own fingerprint.
    model_hash = digest::digest(list(
      reference$model_hash,
      sort(as.character(terms), method = "radix")
    )),
    data_hash = reference$data_hash,
    seed = seed,
    draw_ids = found$draw_ids,
    created_at = now_utc(),
    max_rhat = reference$max_rhat,
    min_bulk_ess = reference$min_bulk_ess,
    divergences = reference$divergences,
    diagnostics = "R-hat, effective sample size and divergences are those of the reference model. They do not say how closely the submodel imitates it."
  )
  out
}

submodel_draws <- function(world, found) {
  rows <- function(x) lapply(seq_len(nrow(x)), function(i) unname(x[i, ]))
  if (world_is_multicategory(world)) {
    # The two packages may order the categories differently.
    order <- match(world$categories, attr(found$future, "cats"))
    return(list(
      expected = lapply(seq_len(nrow(found$future)), function(i) {
        lapply(seq_len(ncol(found$future)), function(j) {
          unname(found$expected[i, j, order])
        })
      }),
      future = lapply(seq_len(nrow(found$future)), function(i) {
        attr(found$future, "cats")[found$future[i, ]]
      })
    ))
  }
  expected <- found$expected
  future <- found$future
  # projpred gives a chance and a count of events. A snapshot shows both as
  # proportions, or both as counts.
  if (identical(world$response_scale, "proportion")) {
    future <- sweep(future, 2, world$trials, "/")
  } else if (identical(world$response_scale, "count")) {
    expected <- sweep(expected, 2, world$trials, "*")
  }
  list(expected = rows(expected), future = rows(future))
}

submodel_structure <- function(world, info, terms, formula) {
  # These lines describe the reference model's own terms.
  own <- "^(Response formula:|Smooth term\\(s\\):|Prediction level \\(group_scope\\):)"
  smooths <- grep("^(s|t2|te|ti)\\(", terms, value = TRUE)
  groups <- submodel_groups(terms)
  scopes <- unlist(world$group_scope[groups])
  c(
    paste("Submodel formula:", formula),
    sprintf(
      "A projection of a larger model (%s) onto fewer terms. It was fitted to that model's predictions, not to the data.",
      info$formula_text
    ),
    if (length(smooths)) {
      paste("Smooth term(s):", paste(smooths, collapse = "; "))
    },
    grep(own, world$structure, value = TRUE, invert = TRUE),
    if (length(groups)) {
      sprintf(
        "Prediction level (group_scope): %s.%s",
        paste(groups, scopes, sep = " = ", collapse = "; "),
        if ("new_group" %in% scopes) {
          " Each simulated experiment draws one effect for each new group."
        } else {
          ""
        }
      )
    }
  )
}

submodel_limitations <- function(world, projection, info, spec, terms, used) {
  scored <- projection$path$term[
    projection$path$size > 0 & projection$path$size <= length(terms)
  ]
  kept <- kept_parameters(info, spec)
  ignored <- setdiff(info$fixed_vars, c(used, world$varying))
  left_out <- setdiff(names(world$group_scope), submodel_groups(terms))
  without <- function(scope) {
    at <- vapply(world$group_scope[left_out], identical, logical(1), scope)
    paste(left_out[at], collapse = " or ")
  }
  c(
    "A submodel imitates the reference model, so it inherits that model's mistakes.",
    if (!setequal(terms, scored)) {
      "The comparison did not score this combination of terms."
    },
    if (!world$varying %in% used) {
      sprintf(
        "%s is not in this submodel, so its predictions do not change with it.",
        world$varying
      )
    },
    if (length(ignored)) {
      sprintf(
        "The scenarios' values of %s play no part. The remaining terms stand in for what was left out, as they moved together in the fitting data.",
        paste(ignored, collapse = " and ")
      )
    },
    if (nzchar(without("observed_group"))) {
      sprintf(
        "This submodel has no effect of %s, so it predicts the same for every one.",
        without("observed_group")
      )
    },
    if (nzchar(without("new_group"))) {
      sprintf(
        "This submodel has no effect of %s. Its expected outcomes leave out how much that differs, so they look more certain than the reference model's. Compare simulated outcomes instead.",
        without("new_group")
      )
    },
    if (info$family_key %in% c("poisson", "binomial") && !spec$ours) {
      "A Poisson or binomial submodel cannot show the variation that left-out terms explained, so real outcomes may vary more than these."
    } else if (!info$family_key %in% c("bernoulli", "categorical")) {
      "What the left-out terms explained counts as unexplained variation here."
    },
    if (length(kept)) {
      sprintf(
        "The submodel keeps the reference model's %s instead of finding its own.",
        kept
      )
    },
    if (identical(spec$mode, "latent_response_scale")) {
      "The submodel was found on the scale of the linear predictor, which approximates finding it on the outcome's own scale."
    }
  )
}
