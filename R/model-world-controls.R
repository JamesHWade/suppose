world_range_input <- function(
  id,
  label,
  min,
  max,
  value,
  step = 1,
  values = NULL,
  training_range = NULL
) {
  position <- if (is.null(values)) value else which.min(abs(values - value))
  shown <- if (is.null(values)) position else values[position]
  has_fit <- is.numeric(training_range) &&
    length(training_range) == 2L &&
    all(is.finite(training_range)) &&
    max > min
  fit_style <- NULL
  extrapolating <- FALSE
  if (has_fit) {
    lo <- training_range[1]
    hi <- training_range[2]
    extrapolating <- shown < lo || shown > hi
    if (!is.null(values) && length(values) > 1L) {
      n <- length(values)
      in_fit <- which(values >= lo & values <= hi)
      if (length(in_fit)) {
        left_pct <- 100 * (min(in_fit) - 1) / (n - 1)
        right_pct <- 100 * (max(in_fit) - 1) / (n - 1)
      } else {
        left_pct <- 0
        right_pct <- 0
      }
    } else {
      left_pct <- 100 * max(0, min(1, (lo - min) / (max - min)))
      right_pct <- 100 * max(0, min(1, (hi - min) / (max - min)))
    }
    span_pct <- max(0, right_pct - left_pct)
    if (
      span_pct == 0 &&
        ((!is.null(values) && any(values >= lo & values <= hi)) ||
          (is.null(values) && lo >= min && hi <= max))
    ) {
      span_pct <- 2
      left_pct <- max(0, min(98, left_pct - 1))
    }
    fit_style <- sprintf(
      "left:%.2f%%;width:%.2f%%;",
      left_pct,
      span_pct
    )
  }
  shiny::tags$div(
    class = 'shiny-input-container world-range-container',
    shiny::tags$div(
      class = 'world-range-header',
      shiny::tags$label(id = paste0(id, '-label'), `for` = id, label),
      shiny::tags$span(
        class = 'world-range-readout',
        shiny::tags$output(
          id = paste0(id, '-value'),
          `for` = id,
          class = if (extrapolating) 'is-extrapolating' else NULL,
          shown
        ),
        if (has_fit) {
          shiny::tags$span(
            id = paste0(id, '-badge'),
            class = if (extrapolating) {
              'world-range-badge is-visible'
            } else {
              'world-range-badge'
            },
            if (extrapolating) 'Extrapolation' else ''
          )
        }
      )
    ),
    shiny::tags$input(
      id = id,
      type = 'range',
      class = 'suppose-world-range',
      min = if (is.null(values)) min else 1,
      max = if (is.null(values)) max else length(values),
      step = if (is.null(values)) step else 1,
      value = position,
      `aria-valuetext` = as.character(shown),
      `data-values` = if (is.null(values)) {
        NULL
      } else {
        as.character(jsonlite::toJSON(values, auto_unbox = FALSE, digits = NA))
      },
      `data-range-min` = if (has_fit) {
        format(training_range[1], digits = 17, trim = TRUE)
      },
      `data-range-max` = if (has_fit) {
        format(training_range[2], digits = 17, trim = TRUE)
      }
    ),
    if (has_fit) {
      shiny::tags$div(
        class = 'world-range-fit-track',
        `aria-hidden` = 'true',
        shiny::tags$span(class = 'world-range-fit-span', style = fit_style)
      )
    },
    shiny::tags$div(
      class = 'world-range-ends',
      shiny::tags$span(id = paste0(id, '-min'), min),
      if (has_fit) {
        shiny::tags$span(
          class = 'world-range-fit-label',
          sprintf(
            'Fitted: %s\u2013%s',
            format(training_range[1], trim = TRUE),
            format(training_range[2], trim = TRUE)
          )
        )
      },
      shiny::tags$span(id = paste0(id, '-max'), max)
    )
  )
}

world_update_slider <- function(
  session,
  id,
  label = NULL,
  min = NULL,
  max = NULL,
  value = NULL,
  step = NULL,
  values = NULL
) {
  data <- list(
    label = label,
    min = min,
    max = max,
    value = value,
    step = step,
    values = values
  )
  data <- data[!vapply(data, is.null, logical(1))]
  session$sendInputMessage(id, data)
}
