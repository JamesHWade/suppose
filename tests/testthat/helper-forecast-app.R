# The drawer on a record, with the clock at 1 May 2026.
drawer <- function(
  record,
  code,
  now = "2026-05-01T00:00:00Z",
  env = parent.frame()
) {
  clock <- new.env(parent = emptyenv())
  clock$now <- now
  testthat::local_mocked_bindings(now_utc = function() clock$now, .env = env)
  shiny::testServer(
    function(input, output, session) {
      # What a test can use besides the module.
      clock <- clock
      current <- shiny::reactiveVal(record)
      blocked <- shiny::reactiveVal(FALSE)
      drafts <- shiny::reactiveValues()
      controller <- forecast_server(
        "rate",
        current,
        function() {
          if (blocked()) abort_suppose("Chat is still answering.")
        },
        author = function() "Ada",
        draft = function(step) shiny::reactive(drafts[[step]]),
        retained = function(step) {
          drafts[[step]] <- NULL
        }
      )
      steps <- controller$steps
      type <- function(step, ...) {
        values <- list(...)
        names(values) <- paste0("rate-", step, "_", names(values))
        do.call(session$setInputs, values)
      }
      press <- function(step, button) {
        clicks <- (shiny::isolate(input[[paste0(
          "rate-",
          step,
          "_",
          button
        )]]) %||%
          0) +
          1
        do.call(type, stats::setNames(list(step, clicks), c("", button)))
      }
    },
    {{ code }}
  )
}

freeze_form <- function(...) {
  utils::modifyList(
    list(
      world_scenario = "",
      offer = "",
      eligible_population = "Accounts on the legacy plan",
      cohort_size = 40,
      planned_ids = "",
      planned_ids_are = "unit",
      source = "June orders",
      protocol = "Paid orders within 60 days",
      deadline = as.Date("2026-07-31"),
      threshold_percent = 20,
      coverage_percent = 90,
      replaces = "",
      reason = "The first full cohort"
    ),
    list(...)
  )
}

believed <- function(prior = adoption_prior()) {
  elicitation_record(prior$claim, "adoption") |>
    record_rate(prior, "Ada", "What we expect", reviewed = TRUE)
}
