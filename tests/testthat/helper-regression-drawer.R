# A browser sends each filled control back to the server. testServer() does not,
# so these tests send what the drawer asked the browser to show.
replay_controls <- function(session, values) {
  controls <- regression_model_controls(values$baseline, values$extended)
  none_is_null <- function(x) if (length(x)) x
  transform <- function(model) model$outcome_transform$kind %||% "none"
  session$setInputs(
    `r-baseline` = none_is_null(controls$baseline),
    `r-added` = none_is_null(controls$added),
    `r-left_out` = none_is_null(controls$left_out),
    `r-only_drops` = regression_only_drops(values$baseline, values$extended),
    `r-baseline_outcome_transform` = transform(values$baseline),
    `r-extended_outcome_transform` = transform(values$extended),
    `r-derived_sd` = values$derived_sd %||% NA_real_,
    `r-location` = values$location,
    `r-intercept_sd` = values$intercept_sd,
    `r-effect_sd` = values$effect_sd,
    `r-noise_sd` = values$noise_sd,
    `r-noise_shape` = values$noise_shape
  )
}

regression_drawer <- function(record) {
  function(input, output, session) {
    current <- shiny::reactiveVal(record)
    draft <- shiny::reactiveVal(NULL)
    controller <- regression_server(
      "r",
      current,
      function() NULL,
      draft = draft
    )
  }
}

draft_regression_values <- function(record, form_state, ...) {
  chat <- form_session(record, list(regression = form_state))
  request <- "Compare these two regression models."
  id <- chat$session$begin(request)
  tool <- Filter(
    function(t) identical(t@name, "draft_regression"),
    chat$session$tools(id)
  )[[1]]
  tool(request, "Compare functional forms", ...)
  chat$session$finish(id, "Prepared.")
  chat$published$drafts$regression
}
