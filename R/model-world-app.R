world_inventory <- function(x) {
  validate_model_world(x)
  ot <- world_outcome_type(x)
  vt <- world_varying_type(x)
  out <- list(
    id = x$id,
    title = x$title,
    scope = x$scope,
    source = x$source,
    outcome_type = ot,
    varying_type = vt,
    threshold = x$threshold,
    lower_bound = x$lower_bound,
    varying = x$varying,
    units = x$units,
    outcome_units = x$outcome_units,
    training_range = x$training_range,
    observed_levels = x$observed_levels,
    response_scale = x$response_scale,
    trials = x$trials,
    categories = x$categories,
    threshold_category = x$threshold_category,
    target_category = x$target_category,
    group_scope = x$group_scope,
    sample_new_levels = x$sample_new_levels,
    autocor_scope = x$autocor_scope,
    truncation_bounds = x$truncation_bounds,
    censoring_disclosed = x$censoring_disclosed,
    structure = x$structure,
    assumptions = x$assumptions,
    capabilities = x$capabilities,
    limitations = x$limitations,
    provenance = x$provenance,
    reference_model_id = x$reference_model_id,
    projection_id = x$projection_id,
    selected_terms = x$selected_terms,
    summary_definition = list(
      quantiles = c(0.05, 0.5, 0.95),
      central_probability = 0.9,
      interval_scope = 'Pointwise at the stated scenario; not simultaneous curve coverage.',
      expected = if (identical(ot, 'binary')) {
        'Uncertainty about the event probability.'
      } else if (identical(ot, 'ordinal')) {
        'Uncertainty about ordered category probabilities and P(Y >= threshold_category).'
      } else if (identical(ot, 'categorical')) {
        'Uncertainty about category probabilities and P(Y = target_category).'
      } else {
        'Uncertainty about the average outcome.'
      },
      future = if (identical(ot, 'binary')) {
        'Simulated 0/1 individual outcomes summarized by event rate.'
      } else if (ot %in% c('ordinal', 'categorical')) {
        'Simulated discrete category realizations.'
      } else {
        'Uncertainty about one individual future outcome, including outcome variation.'
      },
      probabilities = 'Fractions of the retained posterior draws; Monte Carlo estimates, not exact probabilities.'
    ),
    scenario_summaries = lapply(seq_along(x$scenarios), function(i) {
      c(
        list(settings = x$scenarios[[i]]),
        world_summary(x, i, validated = TRUE)
      )
    })
  )
  out
}

# Decimals that keep outcomes within one unit of zero, such as a Beta model's,
# from all rounding to the same number.
world_number_format <- function(w) {
  if (max(abs(unlist(w$expected))) < 1) '%.3f' else '%.1f'
}

world_setting_label <- function(w, index) {
  world_value_label(w, index, w$varying)
}

world_value_label <- function(w, index, predictor) {
  value <- w$scenarios[[index]][[predictor]]
  if (is.character(value)) {
    paste0(value, ' (', w$units[[predictor]], ')')
  } else {
    paste(format(value, trim = TRUE), w$units[[predictor]])
  }
}

world_format_group_scope <- function(w) {
  if (is.null(w$group_scope)) {
    return(NULL)
  }
  parts <- vapply(
    names(w$group_scope),
    function(g) paste0(g, ' = ', w$group_scope[[g]]),
    character(1)
  )
  txt <- paste0('Prediction level: ', paste(parts, collapse = '; '), '.')
  if (!is.null(w$sample_new_levels)) {
    txt <- paste0(
      txt,
      ' Unseen groups sampled via sample_new_levels = "',
      w$sample_new_levels,
      '".'
    )
  }
  txt
}

world_format_censoring_note <- function(w) {
  if (!isTRUE(w$censoring_disclosed)) {
    return(NULL)
  }
  statuses <- vapply(
    w$fitting_points %||% list(),
    function(pt) pt$censoring %||% 'exact',
    character(1)
  )
  counts <- if (length(statuses)) {
    tbl <- table(statuses)
    paste(
      vapply(
        names(tbl),
        function(nm) sprintf('%d %s', as.integer(tbl[[nm]]), nm),
        character(1)
      ),
      collapse = ', '
    )
  } else {
    NULL
  }
  paste0(
    'Censored response (cens()): predictions describe the uncensored latent outcome distribution, not the censoring mechanism.',
    if (!is.null(counts)) {
      paste0(' Retained fitting observations: ', counts, '.')
    } else {
      ''
    }
  )
}

world_format_truncation_note <- function(w) {
  tb <- w$truncation_bounds
  if (is.null(tb)) {
    return(NULL)
  }
  sprintf(
    'Truncated response (trunc()): lower bound %s, upper bound %s.',
    if (is.null(tb$lb)) '-Inf' else format(tb$lb, digits = 6, trim = TRUE),
    if (is.null(tb$ub)) 'Inf' else format(tb$ub, digits = 6, trim = TRUE)
  )
}

world_format_autocor_note <- function(w) {
  if (is.null(w$autocor_scope)) {
    return(NULL)
  }
  if (identical(w$autocor_scope, 'sequential_path')) {
    'Autocorrelation scope: sequential_path. Each simulated experiment is one correlated path through the ordered scenarios.'
  } else {
    'Autocorrelation scope: marginal_no_autocor. These predictions leave the fitted autocorrelation out, so the simulated outcomes are independent.'
  }
}

world_scenario_control <- function(ns, w, value = NULL) {
  label <- paste0(w$varying, ' (', w$units[[w$varying]], ')')
  ref <- world_reference_index(w)
  if (identical(world_varying_type(w), 'categorical')) {
    levels_all <- vapply(
      w$scenarios,
      function(s) as.character(s[[w$varying]]),
      character(1)
    )
    sel <- as.character(value %||% levels_all[ref])
    if (!length(sel) || !sel %in% levels_all) {
      sel <- levels_all[ref]
    }
    return(shiny::selectInput(
      ns('scenario'),
      label,
      choices = levels_all,
      selected = sel,
      selectize = FALSE
    ))
  }
  settings <- vapply(w$scenarios, function(s) s[[w$varying]], numeric(1))
  sel <- suppressWarnings(as.numeric(value %||% settings[ref]))
  if (!length(sel) || !is.finite(sel)) {
    sel <- settings[ref]
  }
  world_range_input(
    ns('scenario'),
    label,
    min = min(settings),
    max = max(settings),
    value = sel,
    step = min(diff(settings)),
    values = settings,
    training_range = w$training_range
  )
}

world_threshold_control <- function(ns, w, values = list()) {
  ot <- world_outcome_type(w)
  if (identical(ot, 'ordinal')) {
    sel <- values$threshold_category %||% w$threshold_category
    if (!sel %in% w$categories) {
      sel <- w$threshold_category
    }
    return(shiny::selectInput(
      ns('threshold_category'),
      'Threshold category P(Y >= k)',
      choices = w$categories,
      selected = sel,
      selectize = FALSE
    ))
  }
  if (identical(ot, 'categorical')) {
    sel <- values$target_category %||% w$target_category
    if (!sel %in% w$categories) {
      sel <- w$target_category
    }
    return(shiny::selectInput(
      ns('target_category'),
      'Target category P(Y = c)',
      choices = w$categories,
      selected = sel,
      selectize = FALSE
    ))
  }
  if (ot %in% c('binary', 'proportion')) {
    label <- if (identical(ot, 'binary')) {
      'Event probability threshold (0 to 1)'
    } else {
      paste0('Outcome threshold (', w$outcome_units, ', 0 to 1)')
    }
    return(shiny::numericInput(
      ns('threshold'),
      label,
      value = values$threshold %||% w$threshold,
      min = 0,
      max = 1,
      step = 0.05
    ))
  }
  shiny::numericInput(
    ns('threshold'),
    paste0('Outcome threshold (', w$outcome_units, ')'),
    value = values$threshold %||% w$threshold
  )
}

world_model_choices <- function(worlds, example_ids = character()) {
  to_choices <- function(ws) {
    stats::setNames(
      names(ws),
      vapply(ws, function(z) z$title, character(1))
    )
  }
  if (!length(example_ids)) {
    return(to_choices(worlds))
  }
  in_record <- setdiff(names(worlds), example_ids)
  bundled <- intersect(names(worlds), example_ids)
  if (!length(in_record) || !length(bundled)) {
    return(to_choices(worlds))
  }
  list(
    "In your record" = to_choices(worlds[in_record]),
    "Bundled examples" = to_choices(worlds[bundled])
  )
}

model_world_ui <- function(
  id,
  worlds,
  values = list(),
  example_ids = character()
) {
  ns <- shiny::NS(id)
  selected <- values$model
  if (is.null(selected) || !selected %in% names(worlds)) {
    selected <- names(worlds)[1]
  }
  w <- worlds[[selected]]
  compatible <- Filter(
    function(other) world_comparable(w, other) && w$id != other$id,
    worlds
  )
  comparisons <- c(
    'No comparison' = 'none',
    stats::setNames(
      names(compatible),
      vapply(compatible, function(z) z$title, character(1))
    )
  )

  shiny::tagList(
    suppose_dependency(
      'model-world',
      stylesheet = 'model-world.css',
      script = 'world-range.js'
    ),
    shiny::tags$script(shiny::HTML(paste0(
      'setTimeout(function(){Shiny.setInputValue("',
      ns('mounted'),
      '",Date.now(),{priority:"event"});},150);'
    ))),
    shiny::tags$div(
      class = 'model-world',
      shiny::p(
        'Start with a model. Explore the outcomes it allows, then decide which implications match your understanding. These saved simulations open without a model provider.'
      ),
      shiny::selectInput(
        ns('model'),
        'Choose a starting model',
        world_model_choices(worlds, example_ids),
        selected = selected,
        selectize = FALSE
      ),
      shiny::uiOutput(ns('intro')),
      shiny::tags$p(
        class = 'world-step',
        '1 \u00b7 Read the model\u2019s commitments'
      ),
      shiny::uiOutput(ns('structure')),
      shiny::tags$p(class = 'world-step', '2 \u00b7 Explore possible outcomes'),
      shiny::tags$div(
        class = 'world-explorer',
        shiny::tags$div(
          class = 'world-control-pane',
          shiny::tags$div(
            class = 'world-controls',
            htmltools::tagAppendChildren(
              shiny::uiOutput(ns('scenario_control')),
              world_scenario_control(ns, w, values$scenario)
            ),
            htmltools::tagAppendChildren(
              shiny::uiOutput(ns('threshold_control')),
              world_threshold_control(ns, w, values)
            ),
            world_range_input(
              ns('realization'),
              'Simulated experiment',
              min = 1,
              max = length(w$expected),
              value = values$realization %||% 1,
              step = 1
            ),
            shiny::selectInput(
              ns('comparison'),
              'Compare against',
              comparisons,
              selected = values$comparison %||% 'none',
              selectize = FALSE
            )
          ),
          shiny::tags$div(
            class = 'world-stepper',
            shiny::actionButton(
              ns('previous'),
              'Previous experiment',
              class = 'btn-outline-secondary'
            ),
            shiny::tags$button(
              type = 'button',
              class = 'btn btn-outline-primary world-play-toggle',
              `data-target` = ns('realization'),
              `aria-pressed` = 'false',
              'Play'
            ),
            shiny::actionButton(
              ns('next_draw'),
              'Next experiment',
              class = 'btn-outline-secondary'
            )
          ),
          shiny::tags$p(
            class = 'world-stepper-hint',
            'Steps through saved posterior draws (no resampling).'
          )
        ),
        shiny::plotOutput(ns('plot'), height = '390px')
      ),
      shiny::uiOutput(ns('plot_description')),
      shiny::uiOutput(ns('consequences')),
      shiny::tags$p(
        class = 'world-step',
        '3 \u00b7 Decide what deserves a challenge'
      ),
      shiny::uiOutput(ns('implications')),
      shiny::actionButton(
        ns('discuss_model'),
        'Explore this model in conversation'
      ),
      shiny::tags$div(
        class = 'world-review',
        shiny::h3('Your interpretation'),
        shiny::uiOutput(ns('review_context')),
        shiny::p(
          'Keep your wording, position and proposed challenge with these exact model predictions. Acceptance here means accepting an interpretation; it does not establish that the model is true.'
        ),
        shiny::actionButton(
          ns('draft'),
          'Use this scenario as a starting statement'
        ),
        shiny::textAreaInput(
          ns('claim'),
          'What does the model imply?',
          value = values$claim %||% '',
          width = '100%'
        ),
        shiny::radioButtons(
          ns('position'),
          'Your position',
          c(
            'Accept this interpretation' = 'accept',
            'Qualify it' = 'qualify',
            'Challenge it' = 'challenge'
          ),
          selected = values$position %||% 'qualify',
          inline = TRUE
        ),
        shiny::textAreaInput(
          ns('reason'),
          'Why? Include the scope or correction that matters.',
          value = values$reason %||% '',
          width = '100%'
        ),
        shiny::textAreaInput(
          ns('challenge'),
          'What observation or measurement would probe this?',
          value = values$challenge %||% '',
          width = '100%'
        ),
        shiny::textInput(ns('author'), 'Your name', values$author %||% 'You'),
        shiny::checkboxInput(
          ns('reviewed'),
          'I reviewed the model, this scenario and my interpretation.',
          FALSE
        ),
        shiny::actionButton(
          ns('retain'),
          'Retain my interpretation',
          class = 'btn-primary'
        ),
        shiny::tags$div(
          class = 'world-status',
          role = 'status',
          shiny::textOutput(ns('status'))
        )
      ),
      shiny::uiOutput(ns('reviews')),
      shiny::actionButton(ns('discuss'), 'Discuss my latest challenge'),
      shiny::downloadButton(ns('save'), 'Save conversation and record'),
      shiny::tags$details(
        shiny::tags$summary('Bring your own model'),
        shiny::p(
          'Create a snapshot in R with inspect_model(fit, ...), supplying scenarios, units and scientific context, then open suppose_app(model = world). The brms adapter accepts univariate models of continuous outcomes, counts, events, proportions and categories, with categorical predictors, groups, smooths, nonlinear formulas, censoring, truncation and temporal autocorrelation. See ?inspect_model for supported models.'
        ),
        shiny::p(
          'The exported JSON contains predictions and reviews, not executable model objects. See the model-world guide for the full example and supported capabilities.'
        )
      ),
      shiny::tags$details(
        shiny::tags$summary('Model source and computation'),
        shiny::uiOutput(ns('provenance')),
        shiny::downloadButton(ns('example_code'), 'Download example R code')
      )
    )
  )
}

world_example_names <- function() {
  eval(formals(suppose_model_example)$example)
}

# The bundled examples never change, and checking one reads every draw, so each
# R process loads them once.
world_example_cache <- new.env(parent = emptyenv())

world_examples <- function() {
  if (is.null(world_example_cache$worlds)) {
    names <- world_example_names()
    world_example_cache$worlds <- lapply(
      stats::setNames(names, names),
      suppose_model_example
    )
  }
  world_example_cache$worlds
}

# What a snapshot's plot shows at one scenario, for people who cannot see it. `s`
# is its world_summary() there.
world_plot_alt <- function(w, index, draw, s) {
  ot <- world_outcome_type(w)
  setting_txt <- world_setting_label(w, index)
  range_txt <- if (identical(world_varying_type(w), 'categorical')) {
    paste(
      'Observed levels:',
      paste(w$observed_levels, collapse = ', ')
    )
  } else {
    sprintf(
      'Fitting range %g to %g',
      w$training_range[1],
      w$training_range[2]
    )
  }
  if (identical(ot, 'ordinal')) {
    return(sprintf(
      '%s. At %s, median P(Y >= %s) is %.1f percent (central 90 percent interval %.1f to %.1f percent). Experiment %d simulated outcome: %s. %s.',
      w$title,
      setting_txt,
      s$threshold_category,
      100 * s$expected_at_least[2],
      100 * s$expected_at_least[1],
      100 * s$expected_at_least[3],
      draw,
      w$future[[draw]][index],
      range_txt
    ))
  }
  if (identical(ot, 'categorical')) {
    return(sprintf(
      '%s. At %s, median P(Y = %s) is %.1f percent (central 90 percent interval %.1f to %.1f percent). Experiment %d simulated outcome: %s. %s.',
      w$title,
      setting_txt,
      s$target_category,
      100 * s$expected_target[2],
      100 * s$expected_target[1],
      100 * s$expected_target[3],
      draw,
      w$future[[draw]][index],
      range_txt
    ))
  }
  if (identical(ot, 'binary')) {
    return(sprintf(
      '%s. At %s, median event probability is %.1f percent (central 90 percent interval %.1f to %.1f percent), with %.1f percent simulated 1 outcomes across draws. Experiment %d shown. %s.',
      w$title,
      setting_txt,
      100 * s$expected[2],
      100 * s$expected[1],
      100 * s$expected[3],
      100 * s$future_event_rate,
      draw,
      range_txt
    ))
  }
  fmt <- world_number_format(w)
  sprintf(
    paste0(
      '%s. At %s, median expected outcome ',
      fmt,
      ' %s; central 90 percent interval for a future outcome ',
      fmt,
      ' to ',
      fmt,
      '. Purple shared-draw curve and orange simulated outcomes show experiment %d. Bands are pointwise intervals. %s.'
    ),
    w$title,
    setting_txt,
    s$expected[2],
    w$outcome_units,
    s$future[1],
    s$future[3],
    draw,
    range_txt
  )
}

model_world_server <- function(
  id,
  current,
  guard,
  model = NULL,
  messages = function() list(),
  followup = function(text) NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    examples <- world_examples()
    status <- shiny::reactiveVal(
      'Starting models are simulations. Your interpretation is retained only after review.'
    )
    last <- shiny::reactiveVal(NULL)
    review_basis <- shiny::reactiveVal(NULL)
    pending_values <- shiny::reactiveVal(list())
    handled <- shiny::reactiveValues()
    actions <- c(
      'next_draw',
      'previous',
      'draft',
      'retain',
      'discuss',
      'discuss_model'
    )
    action_once <- function(name) {
      value <- as.integer(input[[name]])
      if (
        !length(value) ||
          is.na(value) ||
          value <= 0 ||
          value <= (handled[[name]] %||% 0L)
      ) {
        return(FALSE)
      }
      handled[[name]] <- value
      TRUE
    }
    initialized <- shiny::reactiveVal(NULL)
    discard <- shiny::reactiveVal(TRUE)
    available <- shiny::reactive({
      worlds <- c(
        if (!is.null(model)) list(model),
        examples,
        current()$model_worlds
      )
      ids <- vapply(worlds, function(w) w$id, character(1))
      stats::setNames(worlds[!duplicated(ids)], ids[!duplicated(ids)])
    })
    example_ids <- vapply(examples, function(w) w$id, character(1))
    shiny::observe({
      input$mounted
      ws <- available()
      choices <- world_model_choices(ws, example_ids)
      selected <- shiny::isolate(input$model)
      if (is.null(selected) || !selected %in% names(ws)) {
        selected <- names(ws)[1]
      }
      shiny::updateSelectInput(
        session,
        'model',
        choices = choices,
        selected = selected
      )
    })
    world <- shiny::reactive({
      shiny::req(input$model)
      w <- available()[[input$model]]
      shiny::req(w)
      w
    })
    # Setting the same world again does not count as a change, so keeping a
    # review leaves the controls, and the settings in them, alone.
    control_world <- shiny::reactiveVal(NULL)
    shiny::observe(control_world(world()))
    output$scenario_control <- shiny::renderUI({
      # The browser shows the control it last received when the window reopens.
      input$mounted
      w <- shiny::req(control_world())
      vals <- shiny::isolate(pending_values())
      init_val <- if (identical(vals$model, w$id)) vals$scenario else NULL
      world_scenario_control(ns, w, init_val)
    })
    output$threshold_control <- shiny::renderUI({
      input$mounted
      w <- shiny::req(control_world())
      vals <- shiny::isolate(pending_values())
      init_vals <- if (identical(vals$model, w$id)) vals else list()
      world_threshold_control(ns, w, init_vals)
    })
    shiny::observeEvent(list(world()$id, input$mounted), {
      w <- world()
      key <- w$id
      if (identical(key, initialized())) {
        return()
      }
      initialized(key)
      world_update_slider(
        session,
        'realization',
        min = 1,
        max = length(w$expected),
        value = 1
      )
      ws <- Filter(
        function(other) world_comparable(w, other) && other$id != w$id,
        available()
      )
      choices <- c(
        'No comparison' = 'none',
        stats::setNames(
          names(ws),
          vapply(ws, function(z) z$title, character(1))
        )
      )
      shiny::updateSelectInput(
        session,
        'comparison',
        choices = choices,
        selected = 'none'
      )
      shiny::updateCheckboxInput(session, 'reviewed', value = FALSE)
      status(
        'Model changed. Review the new predictions before retaining an interpretation.'
      )
    })
    index <- shiny::reactive({
      w <- world()
      raw <- input$scenario
      if (identical(world_varying_type(w), 'categorical')) {
        levels_all <- vapply(
          w$scenarios,
          function(s) as.character(s[[w$varying]]),
          character(1)
        )
        if (is.null(raw) || !length(raw)) {
          return(world_reference_index(w))
        }
        hit <- match(as.character(raw)[1], levels_all)
        if (is.na(hit)) {
          return(world_reference_index(w))
        }
        return(hit)
      }
      shiny::req(raw)
      val <- suppressWarnings(as.numeric(raw))
      shiny::req(is.finite(val))
      which.min(abs(
        vapply(w$scenarios, function(s) s[[w$varying]], numeric(1)) - val
      ))
    })
    draw <- shiny::reactive({
      shiny::req(input$realization)
      min(length(world()$expected), max(1L, as.integer(input$realization)))
    })
    threshold <- shiny::reactive({
      w <- world()
      if (world_is_multicategory(w)) {
        return(NULL)
      }
      raw <- input$threshold
      val <- suppressWarnings(as.numeric(raw))
      shiny::req(length(val) == 1L && is.finite(val))
      if (
        world_outcome_type(w) %in%
          c('binary', 'proportion') &&
          (val < 0 || val > 1)
      ) {
        shiny::req(FALSE)
      }
      val
    })
    threshold_category <- shiny::reactive({
      w <- world()
      if (!identical(world_outcome_type(w), 'ordinal')) {
        return(NULL)
      }
      val <- input$threshold_category %||% w$threshold_category
      if (!is.character(val) || length(val) != 1L || !val %in% w$categories) {
        val <- w$threshold_category
      }
      val
    })
    target_category <- shiny::reactive({
      w <- world()
      if (!identical(world_outcome_type(w), 'categorical')) {
        return(NULL)
      }
      val <- input$target_category %||% w$target_category
      if (!is.character(val) || length(val) != 1L || !val %in% w$categories) {
        val <- w$target_category
      }
      val
    })
    comparison <- shiny::reactive({
      w <- available()[[input$comparison %||% 'none']]
      if (is.null(w) || !world_comparable(world(), w) || w$id == world()$id) {
        NULL
      } else {
        w
      }
    })
    current_summary <- shiny::reactive({
      w <- world()
      world_summary(
        w,
        index(),
        threshold = threshold(),
        threshold_category = threshold_category(),
        target_category = target_category(),
        validated = TRUE
      )
    })
    review_payload <- function() {
      list(
        world()$id,
        index(),
        threshold(),
        threshold_category(),
        target_category(),
        draw(),
        comparison()$id,
        input$claim,
        input$position,
        input$reason,
        input$challenge,
        input$author
      )
    }
    shiny::observeEvent(
      input$reviewed,
      {
        review_basis(if (isTRUE(input$reviewed)) review_payload() else NULL)
      },
      priority = 90
    )
    shiny::observeEvent(
      list(
        input$scenario,
        input$threshold,
        input$threshold_category,
        input$target_category,
        input$realization,
        input$comparison,
        input$claim,
        input$reason,
        input$challenge,
        input$position,
        input$author
      ),
      {
        review_basis(NULL)
        shiny::updateCheckboxInput(session, 'reviewed', value = FALSE)
      },
      priority = 100,
      ignoreInit = TRUE
    )
    shiny::observeEvent(input$next_draw, {
      if (!action_once('next_draw')) {
        return()
      }
      world_update_slider(
        session,
        'realization',
        value = if (draw() == length(world()$expected)) 1 else draw() + 1L
      )
    })
    shiny::observeEvent(input$previous, {
      if (!action_once('previous')) {
        return()
      }
      world_update_slider(
        session,
        'realization',
        value = if (draw() == 1L) length(world()$expected) else draw() - 1L
      )
    })
    output$intro <- shiny::renderUI({
      w <- world()
      fixed_cols <- setdiff(names(w$units), w$varying)
      if (identical(w$autocor_scope, 'sequential_path')) {
        fixed_cols <- Filter(
          function(col) {
            length(unique(vapply(
              w$scenarios,
              function(s) as.character(s[[col]]),
              character(1)
            ))) ==
              1L
          },
          fixed_cols
        )
      }
      group_note <- world_format_group_scope(w)
      autocor_note <- world_format_autocor_note(w)
      cens_note <- world_format_censoring_note(w)
      trunc_note <- world_format_truncation_note(w)
      shiny::tagList(
        if (
          (w$provenance$max_rhat %||% Inf) > 1.01 ||
            (w$provenance$divergences %||% 1) > 0 ||
            (w$provenance$min_bulk_ess %||% 0) < 100
        ) {
          shiny::p(
            class = 'world-alert',
            'These computational diagnostics need attention. Inspect the original fit before relying on its predictions.'
          )
        },
        shiny::h3(w$title),
        shiny::p(w$scope),
        if (!is.null(group_note)) {
          shiny::p(class = 'world-alert', group_note)
        },
        if (!is.null(autocor_note)) {
          shiny::p(class = 'world-alert', autocor_note)
        },
        if (!is.null(cens_note)) {
          shiny::p(class = 'world-alert', cens_note)
        },
        if (!is.null(trunc_note)) {
          shiny::p(class = 'hint', trunc_note)
        },
        if (!is.null(w$response_scale) && !is.null(w$trials)) {
          shiny::p(
            class = 'hint',
            sprintf(
              'Binomial display scale: %s (%d trials at the selected scenario).',
              w$response_scale,
              as.integer(w$trials[index()])
            )
          )
        },
        if (length(fixed_cols)) {
          shiny::p(paste(
            'Other predictors held fixed:',
            paste(
              vapply(
                fixed_cols,
                function(n) paste(n, '=', world_value_label(w, 1L, n)),
                character(1)
              ),
              collapse = '; '
            ),
            if (!length(w$fitting_points)) {
              '. Unadjusted fitting points are omitted from this conditional view.'
            } else {
              '.'
            }
          ))
        },
        shiny::p(class = 'hint', w$source)
      )
    })
    output$structure <- shiny::renderUI({
      w <- world()
      shiny::tagList(
        shiny::tags$details(
          shiny::tags$summary(
            'Inspect formula, likelihood and conditional assumptions'
          ),
          shiny::tags$ul(lapply(w$structure, shiny::tags$li))
        ),
        shiny::p(
          shiny::strong('Scientific interpretation supplied by the author: '),
          w$assumptions
        )
      )
    })
    output$plot <- shiny::renderPlot(
      {
        draw_model_world(
          world(),
          index(),
          draw(),
          threshold = threshold(),
          comparison = comparison(),
          threshold_category = threshold_category(),
          target_category = target_category()
        )
      },
      res = 110,
      alt = function() {
        world_plot_alt(world(), index(), draw(), current_summary())
      }
    )
    output$plot_description <- shiny::renderUI({
      w <- world()
      ot <- world_outcome_type(w)
      desc <- if (ot %in% c('ordinal', 'categorical')) {
        focus_lbl <- if (identical(ot, 'ordinal')) {
          paste0('P(Y >= ', threshold_category(), ')')
        } else {
          paste0('P(Y = ', target_category(), ')')
        }
        paste(
          'Colored curves/bars: median posterior probability for each category.',
          'Dark purple line/marker and shaded band: one shared-draw trajectory and pointwise central 90% interval for',
          focus_lbl,
          '. Experiment',
          draw(),
          'of',
          length(w$expected),
          'simulated class at this scenario:',
          w$future[[draw()]][index()],
          '.'
        )
      } else if (identical(ot, 'binary')) {
        paste(
          'Purple line/dot: one coherent expected event-probability draw. Shaded band/interval: pointwise central 90% interval for the event probability (no [0, 1] future-outcome quantile band). Orange dots: simulated 0/1 outcomes from that same draw. Experiment',
          draw(),
          'of',
          length(w$expected),
          '.'
        )
      } else if (identical(world_varying_type(w), 'categorical')) {
        paste(
          'Discrete level comparisons with no interpolation between categories. Purple dots: one shared expected-response draw. Orange triangles: simulated outcomes from that same draw. Vertical intervals: pointwise central 90% intervals for expected responses (inner) and future outcomes (outer). Experiment',
          draw(),
          'of',
          length(w$expected),
          '.'
        )
      } else {
        paste(
          'Purple line: one coherent expected-response draw. Orange dots: one simulated outcome at each setting from that same draw. Shaded bands: pointwise central 90% intervals for expected responses and future outcomes; they are not simultaneous curve coverage. Gray markers, when shown: up to 1,000 fitting-data rows (distinct shapes mark censored bounds when present). Dashed vertical lines bound the supplied fitting range.',
          if (identical(ot, 'count')) {
            'Count model: outcomes are non-negative integer counts.'
          } else if (identical(ot, 'proportion')) {
            'Proportion scale: expected and future binomial counts divided by row trials.'
          } else {
            ''
          },
          'Experiment',
          draw(),
          'of',
          length(w$expected),
          '.'
        )
      }
      shiny::p(class = 'hint', desc)
    })
    output$consequences <- shiny::renderUI({
      w <- world()
      s <- current_summary()
      ot <- world_outcome_type(w)
      setting_txt <- world_setting_label(w, index())
      if (ot %in% c('ordinal', 'categorical')) {
        focus_lbl <- if (identical(ot, 'ordinal')) {
          paste0('P(Y >= ', s$threshold_category, ')')
        } else {
          paste0('P(Y = ', s$target_category, ')')
        }
        focus_q <- if (identical(ot, 'ordinal')) {
          s$expected_at_least
        } else {
          s$expected_target
        }
        focus_sim <- if (identical(ot, 'ordinal')) {
          s$future_at_least
        } else {
          s$future_target
        }
        sim_class <- w$future[[draw()]][index()]
        cat_items <- lapply(names(s$category_probs), function(cat_nm) {
          q <- s$category_probs[[cat_nm]]
          shiny::tags$li(sprintf(
            '%s: median %.1f%% (90%% interval %.1f%% to %.1f%%)',
            cat_nm,
            100 * q[2],
            100 * q[1],
            100 * q[3]
          ))
        })
        comp_ui <- if (!is.null(comparison())) {
          other <- comparison()
          os <- world_summary(
            other,
            index(),
            threshold_category = threshold_category(),
            target_category = target_category(),
            validated = TRUE
          )
          oq <- if (identical(ot, 'ordinal')) {
            os$expected_at_least
          } else {
            os$expected_target
          }
          shiny::p(
            class = 'world-alert',
            sprintf(
              'Comparison: %s predicts median %s of %.1f%% here (90%% interval %.1f%% to %.1f%%). Both models use the same fitting data and category ordering.',
              other$title,
              focus_lbl,
              100 * oq[2],
              100 * oq[1],
              100 * oq[3]
            )
          )
        }
        return(shiny::tagList(
          shiny::h3(paste('At', setting_txt, 'for', focus_lbl)),
          shiny::tags$div(
            class = 'world-facts',
            shiny::tags$div(
              class = 'world-fact',
              shiny::span(focus_lbl),
              shiny::strong(sprintf('%.1f%%', 100 * focus_q[2])),
              shiny::p(sprintf(
                'Central 90%% interval: %.1f%% to %.1f%%',
                100 * focus_q[1],
                100 * focus_q[3]
              )),
              shiny::p(sprintf(
                '%.1f%% of simulated individual outcomes satisfy %s.',
                100 * focus_sim,
                focus_lbl
              ))
            ),
            shiny::tags$div(
              class = 'world-fact',
              shiny::span(sprintf('Simulated experiment %d outcome', draw())),
              shiny::strong(as.character(sim_class)),
              shiny::p('Per-category posterior probabilities:'),
              shiny::tags$ul(cat_items)
            )
          ),
          comp_ui,
          shiny::p(
            class = 'hint',
            paste(
              'Monte Carlo estimates from',
              s$draws,
              'retained posterior draws. Simulation is not new evidence.'
            )
          )
        ))
      }
      if (identical(ot, 'binary')) {
        comp_ui <- if (!is.null(comparison())) {
          other <- comparison()
          os <- world_summary(
            other,
            index(),
            threshold = threshold(),
            validated = TRUE
          )
          shiny::p(
            class = 'world-alert',
            sprintf(
              'Comparison: %s predicts median event probability %.1f%% here (%.1f%% simulated events). Both models use the same fitting data.',
              other$title,
              100 * os$expected[2],
              100 * os$future_event_rate
            )
          )
        }
        return(shiny::tagList(
          shiny::h3(sprintf(
            'At %s with probability threshold %.2f',
            setting_txt,
            threshold()
          )),
          shiny::tags$div(
            class = 'world-facts',
            shiny::tags$div(
              class = 'world-fact',
              shiny::span('Expected event probability'),
              shiny::strong(sprintf('%.1f%%', 100 * s$expected[2])),
              shiny::p(sprintf(
                'Central 90%% interval: %.1f%% to %.1f%%',
                100 * s$expected[1],
                100 * s$expected[3]
              )),
              shiny::p(sprintf(
                '%.1f%% of retained expected-probability draws exceed %.2f.',
                100 * s$expected_above,
                threshold()
              ))
            ),
            shiny::tags$div(
              class = 'world-fact',
              shiny::span('Simulated individual 0/1 outcomes'),
              shiny::strong(sprintf(
                '%.1f%% events (1)',
                100 * s$future_event_rate
              )),
              shiny::p(sprintf(
                'Experiment %d realized outcome: %d',
                draw(),
                as.integer(round(w$future[[draw()]][index()]))
              )),
              shiny::p(
                'Individual outcomes are binary 0 or 1; no [0, 1] future quantile interval is shown.'
              )
            )
          ),
          comp_ui,
          shiny::p(
            class = 'hint',
            paste(
              'Monte Carlo estimates from',
              s$draws,
              'retained posterior draws. Simulation is not new evidence.'
            )
          )
        ))
      }
      fmt <- world_number_format(w)
      shiny::tagList(
        shiny::h3(paste(
          'At',
          setting_txt,
          'with threshold',
          threshold(),
          w$outcome_units
        )),
        shiny::tags$div(
          class = 'world-facts',
          shiny::tags$div(
            class = 'world-fact',
            shiny::span(
              if (identical(ot, 'proportion')) {
                'Uncertain expected proportion'
              } else if (identical(ot, 'count')) {
                'Uncertain average count'
              } else {
                'Uncertain average outcome'
              }
            ),
            shiny::strong(sprintf(
              paste0(fmt, ' %s'),
              s$expected[2],
              w$outcome_units
            )),
            shiny::p(sprintf(
              paste0('Central 90%% interval: ', fmt, ' to ', fmt),
              s$expected[1],
              s$expected[3]
            )),
            shiny::p(sprintf(
              '%.1f%% of retained expected-response draws exceed the threshold.',
              100 * s$expected_above
            ))
          ),
          shiny::tags$div(
            class = 'world-fact',
            shiny::span(
              if (identical(ot, 'proportion')) {
                'One future cohort proportion'
              } else if (identical(ot, 'count')) {
                'One future integer count'
              } else {
                'One future outcome'
              }
            ),
            shiny::strong(sprintf(
              paste0(fmt, ' to ', fmt, ' %s'),
              s$future[1],
              s$future[3],
              w$outcome_units
            )),
            shiny::p('Central 90% predictive interval'),
            shiny::p(sprintf(
              '%.1f%% of retained future-outcome draws exceed the threshold.',
              100 * s$future_above
            ))
          )
        ),
        if (!is.null(comparison())) {
          other <- comparison()
          os <- world_summary(
            other,
            index(),
            threshold(),
            validated = TRUE
          )
          shiny::p(
            class = 'world-alert',
            sprintf(
              paste0(
                'Comparison: %s predicts a median average of ',
                fmt,
                ' %s here, with %.1f%% of future outcomes above ',
                fmt,
                ' %s. Both models use the same fitting data. This comparison does not refit or establish which model is adequate.'
              ),
              other$title,
              os$expected[2],
              w$outcome_units,
              100 * os$future_above,
              threshold(),
              w$outcome_units
            )
          )
        },
        shiny::p(
          class = 'hint',
          paste(
            'Monte Carlo estimates from',
            s$draws,
            'retained posterior draws. Simulation is not new evidence.'
          )
        )
      )
    })
    shiny::observeEvent(input$mounted, {
      discard(FALSE)
      for (name in actions) {
        handled[[name]] <- as.integer(input[[name]] %||% 0L)
      }
    })
    output$implications <- shiny::renderUI({
      w <- world()
      s <- current_summary()
      ot <- world_outcome_type(w)
      outside <- world_scenario_outside(w, index())
      ref_txt <- world_setting_label(w, s$reference_index)
      change_ui <- if (index() != s$reference_index) {
        if (ot %in% c('binary', 'proportion', 'ordinal', 'categorical')) {
          focus_name <- if (identical(ot, 'ordinal')) {
            paste0('P(Y >= ', s$threshold_category, ')')
          } else if (identical(ot, 'categorical')) {
            paste0('P(Y = ', s$target_category, ')')
          } else if (identical(ot, 'binary')) {
            'the modeled event probability'
          } else {
            'the modeled expected proportion'
          }
          shiny::p(sprintf(
            'Compared with %s, %s at this setting differs by a median %.1f percentage points (central 90%% interval %.1f to %.1f percentage points). %.1f%% of shared parameter draws imply an increase. This compares conditional predictions; it does not identify an intervention effect.',
            ref_txt,
            focus_name,
            100 * s$change[2],
            100 * s$change[1],
            100 * s$change[3],
            100 * s$increase_fraction
          ))
        } else {
          fmt <- world_number_format(w)
          shiny::p(sprintf(
            paste0(
              'Compared with %s, the modeled average at this setting differs by a median ',
              fmt,
              ' %s (central 90%% interval ',
              fmt,
              ' to ',
              fmt,
              '). %.1f%% of shared parameter draws imply an increase. This compares conditional predictions; it does not identify an intervention effect.'
            ),
            ref_txt,
            s$change[2],
            w$outcome_units,
            s$change[1],
            s$change[3],
            100 * s$increase_fraction
          ))
        }
      }
      range_msg <- if (identical(world_varying_type(w), 'categorical')) {
        if (outside) {
          'This level was not observed in the supplied fitting data. The prediction extends the chosen model structure to an unseen category.'
        } else {
          'This level was observed in the supplied fitting data. That alone does not establish applicability, adequacy or a causal effect.'
        }
      } else {
        if (outside) {
          'This scenario is outside the supplied fitting range. The prediction extends the chosen model structure; these fitting data do not directly check it here.'
        } else {
          'This scenario is within the supplied fitting range. That alone does not establish applicability, adequacy or a causal effect.'
        }
      }
      shiny::tagList(
        change_ui,
        shiny::p(class = if (outside) 'world-alert' else 'hint', range_msg),
        if (!is.null(s$impossible)) {
          shiny::p(sprintf(
            '%.1f%% of simulated outcomes here fall below the supplied physical lower bound of %g %s. A zero count in this finite sample does not prove impossible outcomes have zero probability.',
            100 * s$impossible,
            w$lower_bound,
            w$outcome_units
          ))
        },
        shiny::p(
          'Would these outcomes make sense in your setting? Which part of the model, its scope, or the measurement process would you question?'
        )
      )
    })
    shiny::observeEvent(input$draft, {
      if (!action_once('draft')) {
        return()
      }
      w <- world()
      s <- current_summary()
      ot <- world_outcome_type(w)
      setting_txt <- world_setting_label(w, index())
      draft_text <- if (identical(ot, 'ordinal')) {
        sprintf(
          'Under %s, at %s the median P(%s >= %s) is %.1f%%. This is a conditional model implication, not an observed or causal result.',
          w$title,
          setting_txt,
          w$response,
          s$threshold_category,
          100 * s$expected_at_least[2]
        )
      } else if (identical(ot, 'categorical')) {
        sprintf(
          'Under %s, at %s the median P(%s = %s) is %.1f%%. This is a conditional model implication, not an observed or causal result.',
          w$title,
          setting_txt,
          w$response,
          s$target_category,
          100 * s$expected_target[2]
        )
      } else if (identical(ot, 'binary')) {
        sprintf(
          'Under %s, at %s the median event probability for %s is %.1f%%. This is a conditional model implication, not an observed or causal result.',
          w$title,
          setting_txt,
          w$response,
          100 * s$expected[2]
        )
      } else {
        sprintf(
          paste0(
            'Under %s, at %s the median expected %s is ',
            world_number_format(w),
            ' %s. This is a conditional model implication, not an observed or causal result.'
          ),
          w$title,
          setting_txt,
          w$response,
          s$expected[2],
          w$outcome_units
        )
      }
      shiny::updateTextAreaInput(session, 'claim', value = draft_text)
      shiny::updateCheckboxInput(session, 'reviewed', value = FALSE)
    })
    shiny::observeEvent(input$retain, {
      if (!action_once('retain')) {
        return()
      }
      tryCatch(
        {
          guard()
          w <- world()
          values <- review_payload()
          if (!isTRUE(input$reviewed) || !identical(values, review_basis())) {
            abort_suppose(
              'Review the current model, scenario and wording before retaining this interpretation.'
            )
          }
          if (identical(values, last())) {
            abort_suppose(
              'This interpretation was just retained. Revise the wording or challenge before retaining another.'
            )
          }
          c <- claim(
            input$claim,
            input$author,
            scope = w$scope,
            units = w$outcome_units,
            assumptions = w$assumptions,
            unresolved = input$challenge
          )
          base <- current()
          if (is.null(base)) {
            base <- elicitation_record(
              claim(
                paste('What world does', w$title, 'describe?'),
                input$author,
                scope = w$scope
              ),
              w$title
            )
          }
          next_record <- record_model_implication(
            base,
            w,
            c,
            input$position,
            input$reason,
            input$challenge,
            input$author,
            isTRUE(input$reviewed),
            scenario = index(),
            threshold = threshold(),
            realization = draw(),
            comparison = comparison(),
            threshold_category = threshold_category(),
            target_category = target_category()
          )
          current(next_record)
          last(values)
          shiny::updateCheckboxInput(session, 'reviewed', value = FALSE)
          status(
            'Interpretation and exact model predictions retained. Save the record to reopen them. The proposed challenge is not a frozen test.'
          )
        },
        error = function(e) status(cli::ansi_strip(conditionMessage(e)))
      )
    })
    shiny::observeEvent(input$discuss_model, {
      if (!action_once('discuss_model')) {
        return()
      }
      tryCatch(
        {
          guard()
          w <- world()
          base <- current() %||% model_world_inquiry(w)
          base <- record_model_world(base, w)
          if (!is.null(comparison())) {
            base <- record_model_world(base, comparison())
          }
          current(base)
          s <- current_summary()
          ot <- world_outcome_type(w)
          setting_txt <- world_setting_label(w, index())
          prompt_txt <- if (identical(ot, 'ordinal')) {
            sprintf(
              'Help me explore the world implied by %s at %s. Its median P(%s >= %s) here is %.1f%%. Which assumptions and consequences should I question?',
              w$title,
              setting_txt,
              w$response,
              s$threshold_category,
              100 * s$expected_at_least[2]
            )
          } else if (identical(ot, 'categorical')) {
            sprintf(
              'Help me explore the world implied by %s at %s. Its median P(%s = %s) here is %.1f%%. Which assumptions and consequences should I question?',
              w$title,
              setting_txt,
              w$response,
              s$target_category,
              100 * s$expected_target[2]
            )
          } else if (identical(ot, 'binary')) {
            sprintf(
              'Help me explore the world implied by %s at %s. Its median event probability here is %.1f%%, with %.1f%% simulated events. Which assumptions and consequences should I question?',
              w$title,
              setting_txt,
              100 * s$expected[2],
              100 * s$future_event_rate
            )
          } else {
            sprintf(
              paste0(
                'Help me explore the world implied by %s at %s. Its median expected outcome here is ',
                world_number_format(w),
                ' %s, and %.1f%% of its saved future-outcome draws exceed %g %s. Which assumptions and consequences should I question?'
              ),
              w$title,
              setting_txt,
              s$expected[2],
              w$outcome_units,
              100 * s$future_above,
              threshold(),
              w$outcome_units
            )
          }
          followup(prompt_txt)
        },
        error = function(e) status(cli::ansi_strip(conditionMessage(e)))
      )
    })
    shiny::observeEvent(input$discuss, {
      if (!action_once('discuss')) {
        return()
      }
      reviews <- current()$model_implications
      if (!length(reviews)) {
        status('Retain an interpretation and a proposed challenge first.')
        return()
      }
      r <- utils::tail(reviews, 1)[[1]]
      followup(paste0(
        'Help me explore my latest model interpretation: ',
        r$claim$wording,
        '\nMy reasoning: ',
        r$reason,
        '\nHow could we investigate this challenge? ',
        r$challenge
      ))
    })
    output$status <- shiny::renderText(status())
    output$review_context <- shiny::renderUI({
      w <- world()
      s <- current_summary()
      ot <- world_outcome_type(w)
      focus <- if (identical(ot, 'ordinal')) {
        paste('P(Y >=', s$threshold_category, ')')
      } else if (identical(ot, 'categorical')) {
        paste('P(Y =', s$target_category, ')')
      } else if (identical(ot, 'binary')) {
        paste('Probability threshold:', format(threshold(), trim = TRUE))
      } else {
        paste('Threshold:', format(threshold(), trim = TRUE), w$outcome_units)
      }
      chips <- list(
        shiny::tags$span(class = 'world-context-chip', w$title),
        shiny::tags$span(
          class = 'world-context-chip',
          world_setting_label(w, index())
        ),
        shiny::tags$span(class = 'world-context-chip', focus),
        shiny::tags$span(
          class = 'world-context-chip',
          sprintf('Experiment %d of %d', draw(), length(w$expected))
        )
      )
      if (isTRUE(s$extrapolation)) {
        chips <- c(
          chips,
          list(shiny::tags$span(
            class = 'world-context-chip world-context-chip-warn',
            'Extrapolation'
          ))
        )
      }
      shiny::tags$div(class = 'world-review-context', chips)
    })
    output$reviews <- shiny::renderUI({
      reviews <- current()$model_implications
      if (!length(reviews)) {
        return(NULL)
      }
      shiny::tagList(
        shiny::h3('Retained interpretations'),
        lapply(rev(reviews), function(r) {
          w <- Filter(function(w) w$id == r$model_id, current()$model_worlds)[[
            1
          ]]
          focus_txt <- if (!is.null(r$threshold_category)) {
            paste('threshold category: P(Y >=', r$threshold_category, ')')
          } else if (!is.null(r$target_category)) {
            paste('target category: P(Y =', r$target_category, ')')
          } else {
            paste('threshold:', r$threshold, w$outcome_units)
          }
          shiny::tags$details(
            shiny::tags$summary(paste(r$position, '\u00b7', r$claim$wording)),
            shiny::p(paste(w$title, '\u00b7 reviewed by', r$author)),
            shiny::p(paste('Reason:', r$reason)),
            shiny::p(paste('Proposed challenge:', r$challenge)),
            shiny::p(paste(
              'Saved scenario:',
              world_setting_label(w, r$scenario),
              '\u00b7',
              focus_txt
            )),
            shiny::p(
              class = 'hint',
              'This is an interpretation review, not evidence or a numerical test commitment.'
            )
          )
        })
      )
    })
    output$save <- shiny::downloadHandler(
      filename = function() {
        inquiry_export_filename(shiny::isolate(current()))
      },
      content = function(file) {
        shiny::req(current())
        write_record(record_conversation(current(), messages()), file)
      }
    )
    output$example_code <- shiny::downloadHandler(
      filename = function() 'build-model-worlds.R',
      content = function(file) {
        file.copy(
          system.file(
            'model-worlds',
            'build-model-worlds.R',
            package = 'suppose'
          ),
          file,
          overwrite = TRUE
        )
      }
    )
    output$provenance <- shiny::renderUI({
      w <- world()
      shiny::tagList(
        shiny::p(w$source),
        shiny::tags$pre(w$formula),
        shiny::tags$pre(w$priors),
        shiny::p(paste(
          w$provenance$engine,
          w$provenance$version,
          '\u00b7 seed',
          w$provenance$seed,
          '\u00b7 maximum R-hat',
          round(w$provenance$max_rhat %||% NA_real_, 3),
          '\u00b7 divergences',
          w$provenance$divergences %||% 'not available'
        )),
        shiny::p(w$provenance$diagnostics),
        shiny::p(paste('Snapshot:', w$id)),
        shiny::p(paste('Model fingerprint:', w$provenance$model_hash)),
        shiny::tags$ul(lapply(w$limitations, shiny::tags$li))
      )
    })
    list(
      # `asked` names a model and a comparison to open with. What was typed stays.
      ui = function(asked = NULL) {
        values <- if (shiny::isolate(discard())) {
          list()
        } else {
          shiny::isolate(shiny::reactiveValuesToList(input))
        }
        ws <- shiny::isolate(available())
        if (!is.null(asked)) {
          if (!identical(values$model, asked$model)) {
            values[c(
              'scenario',
              'threshold',
              'threshold_category',
              'target_category',
              'realization'
            )] <- NULL
          }
          values <- utils::modifyList(values, asked)
        }
        if (!length(values)) {
          latest <- utils::tail(shiny::isolate(current())$model_implications, 1)
          if (length(latest)) {
            r <- latest[[1]]
            values$model <- r$model_id
            values$scenario <- ws[[r$model_id]]$scenarios[[r$scenario]][[
              ws[[r$model_id]]$varying
            ]]
            values$threshold <- r$threshold
            values$threshold_category <- r$threshold_category
            values$target_category <- r$target_category
            values$realization <- r$realization
            values$comparison <- r$comparison_id %||% 'none'
          }
        }
        selected <- values$model
        if (is.null(selected) || !selected %in% names(ws)) {
          selected <- names(ws)[1]
        }
        pending_values(values)
        initialized(selected)
        model_world_ui(id, ws, values, example_ids = example_ids)
      },
      reset = function() {
        discard(TRUE)
        initialized(NULL)
        pending_values(list())
        last(NULL)
        review_basis(NULL)
        status(
          'Explore freely. Review a model implication before retaining it.'
        )
      }
    )
  })
}

world_comparable <- function(x, y) {
  identical(x$scenarios, y$scenarios) &&
    identical(x$outcome_units, y$outcome_units) &&
    identical(x$units, y$units) &&
    identical(x$response, y$response) &&
    identical(x$provenance$data_hash, y$provenance$data_hash) &&
    identical(x$response_scale, y$response_scale) &&
    identical(x$trials, y$trials) &&
    identical(x$group_scope, y$group_scope) &&
    identical(x$autocor_scope, y$autocor_scope) &&
    identical(x$categories, y$categories) &&
    identical(world_outcome_type(x), world_outcome_type(y))
}

plot_model_world_caption <- function(x, comparison = NULL, extra = NULL) {
  notes <- character()
  if (!is.null(comparison)) {
    notes <- c(
      notes,
      'Teal dashed line or marker: comparison model median expected response.'
    )
  }
  if (isTRUE(x$censoring_disclosed)) {
    notes <- c(
      notes,
      'Predictions show the uncensored latent outcome; censored fitting observations are marked by status.'
    )
  }
  if (!is.null(x$truncation_bounds)) {
    notes <- c(notes, world_format_truncation_note(x))
  }
  if (!is.null(x$autocor_scope)) {
    notes <- c(notes, world_format_autocor_note(x))
  }
  if (!is.null(x$group_scope)) {
    notes <- c(notes, world_format_group_scope(x))
  }
  if (identical(world_outcome_type(x), 'count')) {
    notes <- c(notes, 'Count model: non-negative integer outcomes.')
  } else if (identical(world_outcome_type(x), 'proportion')) {
    notes <- c(
      notes,
      'Proportion scale: expected and future binomial counts divided by row trials.'
    )
  }
  if (!is.null(extra) && length(extra)) {
    notes <- c(notes, extra)
  }
  if (!length(notes)) {
    return(NULL)
  }
  # A plot cuts off a line that is wider than itself.
  paste(strwrap(paste(notes, collapse = ' '), 90), collapse = '\n')
}

world_plot_fitting_points <- function(p, x, x_levels = NULL) {
  if (!length(x$fitting_points)) {
    return(p)
  }
  has_cens <- any(vapply(
    x$fitting_points,
    function(pt) !is.null(pt$censoring),
    logical(1)
  ))
  pts <- do.call(
    rbind,
    lapply(x$fitting_points, function(pt) {
      data.frame(
        x = pt$x,
        y = pt$y,
        censoring = pt$censoring %||% 'exact',
        y_upper = pt$y_upper %||% NA_real_,
        stringsAsFactors = FALSE
      )
    })
  )
  if (!is.null(x_levels)) {
    pts <- pts[pts$x %in% x_levels, , drop = FALSE]
    if (!nrow(pts)) {
      return(p)
    }
    pts$x <- factor(pts$x, levels = x_levels)
  }
  if (!has_cens) {
    return(
      p +
        ggplot2::geom_point(
          data = pts,
          ggplot2::aes(x = .data$x, y = .data$y),
          inherit.aes = FALSE,
          color = '#68606a',
          alpha = 0.45,
          size = 1.2
        )
    )
  }
  pts$censoring <- factor(
    pts$censoring,
    levels = c('exact', 'right', 'left', 'interval')
  )
  interval_pts <- pts[
    pts$censoring == 'interval' & is.finite(pts$y_upper),
    ,
    drop = FALSE
  ]
  if (nrow(interval_pts)) {
    p <- p +
      ggplot2::geom_segment(
        data = interval_pts,
        ggplot2::aes(
          x = .data$x,
          xend = .data$x,
          y = .data$y,
          yend = .data$y_upper
        ),
        inherit.aes = FALSE,
        color = '#68606a',
        alpha = 0.6,
        linewidth = 0.7
      )
  }
  p +
    ggplot2::geom_point(
      data = pts,
      ggplot2::aes(x = .data$x, y = .data$y, shape = .data$censoring),
      inherit.aes = FALSE,
      color = '#554c57',
      fill = '#f2eef5',
      alpha = 0.75,
      size = 2
    ) +
    ggplot2::scale_shape_manual(
      name = 'Fitting data',
      values = c(exact = 16, right = 24, left = 25, interval = 22),
      drop = TRUE
    )
}

plot_model_world_multicategory <- function(
  x,
  index,
  draw,
  comparison,
  threshold_category,
  target_category
) {
  ot <- world_outcome_type(x)
  vt <- world_varying_type(x)
  d <- world_scenarios(x)
  a <- d[[x$varying]]
  cats <- x$categories
  k_cats <- length(cats)
  arr <- world_array_3d(x)
  fu <- do.call(rbind, x$future)
  sim_class <- fu[draw, index]
  if (identical(ot, 'ordinal')) {
    k_idx <- match(threshold_category, cats)
    p_focus <- apply(arr[,, k_idx:k_cats, drop = FALSE], c(1, 2), sum)
    focus_lbl <- paste0('P(Y >= ', threshold_category, ')')
  } else {
    c_idx <- match(target_category, cats)
    p_focus <- arr[,, c_idx]
    focus_lbl <- paste0('P(Y = ', target_category, ')')
  }
  interval <- function(m, p) {
    apply(m, 2, stats::quantile, probs = p, names = FALSE)
  }
  cat_rows <- lapply(seq_len(k_cats), function(k) {
    data.frame(
      x = a,
      category = cats[k],
      prob = apply(arr[,, k], 2, stats::median),
      stringsAsFactors = FALSE
    )
  })
  cat_df <- do.call(rbind, cat_rows)
  cat_df$category <- factor(cat_df$category, levels = cats)
  focus_df <- data.frame(
    x = a,
    lo = interval(p_focus, 0.05),
    med = interval(p_focus, 0.5),
    hi = interval(p_focus, 0.95),
    curve = p_focus[draw, ],
    stringsAsFactors = FALSE
  )
  extra_notes <- sprintf(
    'Focus %s (purple band/draw). Experiment %d simulated outcome at selected scenario: %s.',
    focus_lbl,
    draw,
    sim_class
  )
  if (identical(vt, 'categorical')) {
    levels_ord <- as.character(a)
    unseen <- setdiff(levels_ord, x$observed_levels)
    if (length(unseen)) {
      extra_notes <- c(
        extra_notes,
        paste(
          'Unseen level(s) not in fitting data:',
          paste(unseen, collapse = ', '),
          '.'
        )
      )
    }
    cat_df$x <- factor(as.character(cat_df$x), levels = levels_ord)
    focus_df$x <- factor(as.character(focus_df$x), levels = levels_ord)
    p <- ggplot2::ggplot(
      cat_df,
      ggplot2::aes(x = .data$x, y = .data$prob, fill = .data$category)
    ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = 0.72),
        width = 0.65,
        alpha = 0.8
      ) +
      ggplot2::geom_vline(
        xintercept = index,
        color = '#b74d08',
        linewidth = 0.4,
        linetype = 2
      ) +
      ggplot2::geom_errorbar(
        data = focus_df,
        ggplot2::aes(x = .data$x, ymin = .data$lo, ymax = .data$hi),
        inherit.aes = FALSE,
        width = 0.18,
        color = '#4a2368',
        linewidth = 0.9
      ) +
      ggplot2::geom_point(
        data = focus_df,
        ggplot2::aes(x = .data$x, y = .data$curve),
        inherit.aes = FALSE,
        color = '#4a2368',
        size = 2.6
      ) +
      ggplot2::scale_y_continuous(limits = c(0, 1)) +
      ggplot2::labs(
        x = paste0(x$varying, ' (', x$units[[x$varying]], ')'),
        y = paste0('Probability (', x$outcome_units, ')'),
        fill = x$response,
        subtitle = sprintf(
          '%s \u00b7 experiment %d simulated class: %s',
          focus_lbl,
          draw,
          sim_class
        ),
        caption = plot_model_world_caption(x, comparison, extra = extra_notes)
      ) +
      ggplot2::theme_minimal(base_size = 13) +
      ggplot2::theme(
        panel.grid.minor = ggplot2::element_blank(),
        plot.background = ggplot2::element_rect(fill = '#fffdf9', color = NA)
      )
    if (!is.null(comparison)) {
      c_arr <- world_array_3d(comparison)
      c_focus <- if (identical(ot, 'ordinal')) {
        apply(c_arr[,, k_idx:k_cats, drop = FALSE], c(1, 2), sum)
      } else {
        c_arr[,, c_idx]
      }
      comp_df <- data.frame(
        x = factor(levels_ord, levels = levels_ord),
        y = apply(c_focus, 2, stats::median)
      )
      p <- p +
        ggplot2::geom_point(
          data = comp_df,
          ggplot2::aes(x = .data$x, y = .data$y),
          inherit.aes = FALSE,
          color = '#197a75',
          shape = 18,
          size = 3
        )
    }
    return(p)
  }

  p <- ggplot2::ggplot(focus_df, ggplot2::aes(x = .data$x)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$lo, ymax = .data$hi),
      fill = '#b7a0ce',
      alpha = 0.35
    ) +
    ggplot2::geom_vline(
      xintercept = x$training_range,
      linetype = 2,
      color = '#8b8490'
    ) +
    ggplot2::geom_vline(
      xintercept = a[index],
      color = '#b74d08',
      linewidth = 0.4
    ) +
    ggplot2::geom_line(
      data = cat_df,
      ggplot2::aes(x = .data$x, y = .data$prob, color = .data$category),
      inherit.aes = FALSE,
      linewidth = 0.85,
      alpha = 0.9
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = .data$curve),
      color = '#4a2368',
      linewidth = 1.15
    ) +
    ggplot2::geom_point(
      data = focus_df[index, , drop = FALSE],
      ggplot2::aes(x = .data$x, y = .data$curve),
      color = '#b74d08',
      size = 2.6
    ) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(
      x = paste0(x$varying, ' (', x$units[[x$varying]], ')'),
      y = paste0('Probability (', x$outcome_units, ')'),
      color = x$response,
      subtitle = sprintf(
        '%s (purple band/draw) \u00b7 experiment %d simulated class: %s',
        focus_lbl,
        draw,
        sim_class
      ),
      caption = plot_model_world_caption(x, comparison, extra = extra_notes)
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = '#fffdf9', color = NA)
    )
  if (!is.null(comparison)) {
    c_arr <- world_array_3d(comparison)
    c_focus <- if (identical(ot, 'ordinal')) {
      apply(c_arr[,, k_idx:k_cats, drop = FALSE], c(1, 2), sum)
    } else {
      c_arr[,, c_idx]
    }
    p <- p +
      ggplot2::geom_line(
        data = data.frame(x = a, y = apply(c_focus, 2, stats::median)),
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        color = '#197a75',
        linewidth = 1,
        linetype = 2
      )
  }
  p
}

plot_model_world_categorical <- function(
  x,
  index,
  draw,
  threshold,
  comparison
) {
  ot <- world_outcome_type(x)
  d <- world_scenarios(x)
  levels_ord <- as.character(d[[x$varying]])
  x_fac <- factor(levels_ord, levels = levels_ord)
  e <- world_matrix(x, 'expected')
  y <- world_matrix(x, 'future')
  interval <- function(m, p) {
    apply(m, 2, stats::quantile, probs = p, names = FALSE)
  }
  frame <- data.frame(
    x = x_fac,
    elo = interval(e, 0.05),
    ehi = interval(e, 0.95),
    ylo = interval(y, 0.05),
    yhi = interval(y, 0.95),
    curve = e[draw, ],
    outcome = y[draw, ],
    unseen = !levels_ord %in% x$observed_levels
  )
  unseen <- levels_ord[frame$unseen]
  extra <- if (length(unseen)) {
    paste(
      'Unseen level(s) not in fitting data:',
      paste(unseen, collapse = ', '),
      '.'
    )
  }
  p <- ggplot2::ggplot(frame, ggplot2::aes(x = .data$x))
  if (!identical(ot, 'binary')) {
    p <- p +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = .data$ylo, ymax = .data$yhi),
        color = '#e6dbea',
        linewidth = 5.5,
        alpha = 0.85
      )
  }
  p <- p +
    ggplot2::geom_linerange(
      ggplot2::aes(ymin = .data$elo, ymax = .data$ehi),
      color = '#b7a0ce',
      linewidth = if (identical(ot, 'binary')) 4.5 else 3,
      alpha = 0.85
    ) +
    ggplot2::geom_hline(
      yintercept = threshold,
      color = '#826d30',
      linetype = 3
    ) +
    ggplot2::geom_vline(
      xintercept = index,
      color = '#b74d08',
      linewidth = 0.4,
      linetype = 2
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$curve),
      color = '#633b83',
      size = 2.8
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$outcome),
      color = '#b74d08',
      shape = 17,
      size = 2.4,
      alpha = 0.85,
      position = ggplot2::position_nudge(x = 0.14)
    ) +
    ggplot2::labs(
      x = paste0(x$varying, ' (', x$units[[x$varying]], ')'),
      y = if (identical(ot, 'binary')) {
        paste0('Event probability: ', x$response, ' (', x$outcome_units, ')')
      } else {
        paste0(x$response, ' (', x$outcome_units, ')')
      },
      caption = plot_model_world_caption(x, comparison, extra = extra)
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = '#fffdf9', color = NA)
    )
  if (identical(ot, 'binary')) {
    p <- p + ggplot2::coord_cartesian(ylim = c(-0.04, 1.04))
  }
  p <- world_plot_fitting_points(p, x, x_levels = levels_ord)
  if (!is.null(comparison)) {
    p <- p +
      ggplot2::geom_point(
        data = data.frame(
          x = x_fac,
          y = apply(world_matrix(comparison, 'expected'), 2, stats::median)
        ),
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        color = '#197a75',
        shape = 18,
        size = 3,
        position = ggplot2::position_nudge(x = -0.14)
      )
  }
  p
}

plot_model_world_binary <- function(x, index, draw, threshold, comparison) {
  d <- world_scenarios(x)
  a <- d[[x$varying]]
  e <- world_matrix(x, 'expected')
  y <- world_matrix(x, 'future')
  interval <- function(m, p) {
    apply(m, 2, stats::quantile, probs = p, names = FALSE)
  }
  frame <- data.frame(
    x = a,
    elo = interval(e, 0.05),
    ehi = interval(e, 0.95),
    curve = e[draw, ],
    outcome = y[draw, ]
  )
  p <- ggplot2::ggplot(frame, ggplot2::aes(x = .data$x)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$elo, ymax = .data$ehi),
      fill = '#b7a0ce',
      alpha = 0.65
    ) +
    ggplot2::geom_hline(
      yintercept = threshold,
      color = '#826d30',
      linetype = 3
    ) +
    ggplot2::geom_vline(
      xintercept = x$training_range,
      linetype = 2,
      color = '#8b8490'
    ) +
    ggplot2::geom_vline(
      xintercept = a[index],
      color = '#b74d08',
      linewidth = 0.4
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = .data$curve),
      color = '#633b83',
      linewidth = 1
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$outcome),
      color = '#b74d08',
      size = 1.8,
      alpha = 0.8
    ) +
    ggplot2::coord_cartesian(ylim = c(-0.04, 1.04)) +
    ggplot2::labs(
      x = paste0(x$varying, ' (', x$units[[x$varying]], ')'),
      y = paste0('Event probability: ', x$response, ' (', x$outcome_units, ')'),
      caption = plot_model_world_caption(
        x,
        comparison,
        extra = 'Shaded band: pointwise 90% interval for expected event probability. Orange dots: simulated 0/1 outcomes.'
      )
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = '#fffdf9', color = NA)
    )
  p <- world_plot_fitting_points(p, x)
  if (!is.null(comparison)) {
    p <- p +
      ggplot2::geom_line(
        data = data.frame(
          x = a,
          y = apply(world_matrix(comparison, 'expected'), 2, stats::median)
        ),
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        color = '#197a75',
        linewidth = 1,
        linetype = 2
      )
  }
  p
}

#' Plot coherent outcomes from an external model snapshot
#'
#' Bands are pointwise central 90% intervals, not simultaneous curve coverage.
#' The curve and simulated outcomes share one retained posterior draw. The
#' optional comparison line is its median expected response, not a matched draw.
#' Events show the uncertainty of their probability, with simulated outcomes at 0
#' and 1.
#' A categorical predictor gets separate intervals, with no line between levels.
#' Censored fitting observations have their own symbols.
#' Models with several outcome categories show the probability of each one.
#' @param x A snapshot from [inspect_model()] or [suppose_model_example()].
#' @param scenario Scenario row to mark. Defaults to the setting nearest the
#'   midpoint of the fitting range.
#'   For a categorical predictor, it defaults to the first fitted level.
#' @param realization Retained posterior draw to display.
#' @param threshold Meaningful response threshold. Not used for models with
#'   several outcome categories.
#' @param comparison Optional snapshot with identical fitting data, scenarios,
#'   response and units.
#' @param threshold_category For `cumulative` models, the category `k` in
#'   \eqn{P(Y \ge k)}.
#' @param target_category For `categorical` models, the category `c` in
#'   \eqn{P(Y = c)}.
#' @return A ggplot object.
#' @export
#' @examples
#' if (requireNamespace('ggplot2', quietly = TRUE)) {
#'   plot_model_world(suppose_model_example('waiting'))
#' }
plot_model_world <- function(
  x,
  scenario = NULL,
  realization = 1L,
  threshold = x$threshold,
  comparison = NULL,
  threshold_category = x$threshold_category,
  target_category = x$target_category
) {
  rlang::check_installed('ggplot2')
  validate_model_world(x)
  if (!is.null(comparison)) {
    validate_model_world(comparison)
  }
  if (is.null(scenario)) {
    scenario <- world_reference_index(x)
  }
  check_count(scenario, 'scenario', 1, length(x$scenarios))
  check_count(realization, 'realization', 1, length(x$expected))
  ot <- world_outcome_type(x)
  if (world_is_multicategory(x)) {
    if (identical(ot, 'ordinal')) {
      if (
        !is.character(threshold_category) ||
          length(threshold_category) != 1L ||
          !threshold_category %in% x$categories
      ) {
        abort_suppose(
          '{.arg threshold_category} must be one of {.val {x$categories}}.',
          'category'
        )
      }
    } else if (
      !is.character(target_category) ||
        length(target_category) != 1L ||
        !target_category %in% x$categories
    ) {
      abort_suppose(
        '{.arg target_category} must be one of {.val {x$categories}}.',
        'category'
      )
    }
  } else {
    check_number(threshold, 'threshold')
    if (ot %in% c('binary', 'proportion') && (threshold < 0 || threshold > 1)) {
      abort_suppose(
        'For {.val {ot}} outcomes, {.arg threshold} must lie between 0 and 1.',
        'threshold'
      )
    }
  }
  if (!is.null(comparison) && !world_comparable(x, comparison)) {
    abort_suppose(
      'The comparison model needs the same fitting data, scenarios, response and units.'
    )
  }
  draw_model_world(
    x,
    scenario = scenario,
    realization = realization,
    threshold = threshold,
    comparison = comparison,
    threshold_category = threshold_category,
    target_category = target_category
  )
}

# The plot itself, for a world and settings already checked. The workbench
# redraws often, and checking a snapshot reads every draw.
draw_model_world <- function(
  x,
  scenario,
  realization,
  threshold,
  comparison,
  threshold_category,
  target_category
) {
  index <- scenario
  draw <- realization

  if (world_is_multicategory(x)) {
    return(plot_model_world_multicategory(
      x,
      index,
      draw,
      comparison,
      threshold_category,
      target_category
    ))
  }
  if (identical(world_varying_type(x), 'categorical')) {
    return(plot_model_world_categorical(x, index, draw, threshold, comparison))
  }
  if (identical(world_outcome_type(x), 'binary')) {
    return(plot_model_world_binary(x, index, draw, threshold, comparison))
  }

  d <- world_scenarios(x)
  a <- d[[x$varying]]
  e <- world_matrix(x, 'expected')
  y <- world_matrix(x, 'future')
  interval <- function(m, p) {
    apply(m, 2, stats::quantile, probs = p, names = FALSE)
  }
  frame <- data.frame(
    x = a,
    elo = interval(e, 0.05),
    ehi = interval(e, 0.95),
    ylo = interval(y, 0.05),
    yhi = interval(y, 0.95),
    curve = e[draw, ],
    outcome = y[draw, ]
  )
  caption <- plot_model_world_caption(x, comparison)
  p <- ggplot2::ggplot(frame, ggplot2::aes(x = .data$x)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$ylo, ymax = .data$yhi),
      fill = '#e6dbea',
      alpha = 0.65
    ) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$elo, ymax = .data$ehi),
      fill = '#b7a0ce',
      alpha = 0.65
    ) +
    ggplot2::geom_hline(
      yintercept = threshold,
      color = '#826d30',
      linetype = 3
    ) +
    ggplot2::geom_vline(
      xintercept = x$training_range,
      linetype = 2,
      color = '#8b8490'
    ) +
    ggplot2::geom_vline(
      xintercept = a[index],
      color = '#b74d08',
      linewidth = 0.4
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = .data$curve),
      color = '#633b83',
      linewidth = 1
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$outcome),
      color = '#b74d08',
      size = 1.6,
      alpha = 0.8
    ) +
    ggplot2::labs(
      x = paste0(x$varying, ' (', x$units[[x$varying]], ')'),
      y = paste0(x$response, ' (', x$outcome_units, ')'),
      caption = caption
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(fill = '#fffdf9', color = NA)
    )
  p <- world_plot_fitting_points(p, x)
  if (!is.null(comparison)) {
    p <- p +
      ggplot2::geom_line(
        data = data.frame(
          x = a,
          y = apply(world_matrix(comparison, 'expected'), 2, stats::median)
        ),
        ggplot2::aes(x = .data$x, y = .data$y),
        inherit.aes = FALSE,
        color = '#197a75',
        linewidth = 1,
        linetype = 2
      )
  }
  p
}
