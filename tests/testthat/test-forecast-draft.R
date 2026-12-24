# Sends one request to the assistant and calls the drafting tool on it. Returns
# what the tool said and, once the response is complete, the draft.
ask_forecast <- function(
  record,
  message,
  step,
  ...,
  source_quote = message,
  reason = "Ada asked",
  existing = list()
) {
  f <- form_session(record, existing)
  id <- f$session$begin(message)
  tools <- f$session$tools(id)
  names(tools) <- vapply(tools, function(t) t@name, character(1))
  reply <- tools$draft_forecast(
    step = step,
    source_quote = source_quote,
    reason = reason,
    ...
  )
  before <- length(f$published$drafts)
  f$session$finish(id, "Prepared.")
  list(
    reply = jsonlite::fromJSON(reply),
    before = before,
    draft = f$published$drafts[[paste0("forecast_", step)]],
    messages = f$session$messages
  )
}

# The form as the drawer would report it after showing this draft.
held <- function(draft) {
  state <- list(values = draft$values, version = object_id(draft$values))
  stats::setNames(list(state), draft$form)
}

june_details <- list(
  eligible_population = "Accounts on the legacy plan",
  cohort_size = 40,
  source = "June orders",
  protocol = "Paid orders within 60 days",
  deadline = "2026-07-31"
)

ask_june <- function(record, ...) {
  message <- "Test this on the 40 accounts we offer it to in June."
  do.call(
    ask_forecast,
    c(
      list(record, message, "freeze", ...),
      june_details[setdiff(names(june_details), ...names())]
    )
  )
}

test_that("a belief is drafted from the person's own numbers and words", {
  skip_if_not_installed("ellmer")
  record <- elicitation_record(adoption_claim())
  said <- "I think 10% to 30% will buy it, and I am 90% sure."
  a <- ask_forecast(
    record,
    said,
    "belief",
    offer = "Migration at $5,000",
    lower_percent = 10,
    upper_percent = 30,
    probability_percent = 90
  )
  expect_identical(a$before, 0L)
  expect_identical(a$draft$values$answer, said)
  expect_identical(a$draft$values$reason, "Ada asked")
  expect_match(a$reply$preview$plot, "Central 90% intervals")
  expect_match(a$reply$preview$status, "Preview only")
  expect_match(a$reply$status, "no scientific record has changed")
  expect_null(record$rates)

  # The same words with the rate as a fraction, and numbers nobody said.
  ask <- function(...) {
    ask_forecast(record, said, "belief", offer = "Migration at $5,000", ...)
  }
  expect_error(
    ask(lower_percent = 12, upper_percent = 30),
    class = "suppose_source"
  )
  expect_error(
    ask(lower_percent = 10, upper_percent = 30, probability_percent = 80),
    class = "suppose_source"
  )
  expect_error(
    ask(source_quote = "Between 10% and 30%"),
    class = "suppose_source"
  )
  fractions <- ask_forecast(
    record,
    "Somewhere from 0.1 to 0.3",
    "belief",
    offer = "Migration",
    lower_percent = 10,
    upper_percent = 30
  )
  expect_identical(fractions$draft$values$lower_percent, 10)
})

test_that("chat never supplies how sure someone is", {
  skip_if_not_installed("ellmer")
  record <- elicitation_record(adoption_claim())
  # The form shows 90 before anyone has typed anything.
  untouched <- workbench_form_values(record, "forecast_belief", list())
  untouched$probability_percent <- 90
  range <- ask_forecast(
    record,
    "Maybe 10% to 30%",
    "belief",
    offer = "Migration at $5,000",
    lower_percent = 10,
    upper_percent = 30,
    existing = held(list(form = "forecast_belief", values = untouched))
  )
  expect_null(range$draft$values$probability_percent)
  expect_no_match(range$draft$provided_fields, "probability")
  expect_no_match(range$draft$defaulted_fields, "probability")
  expect_match(range$reply$preview$status, "not a belief with numbers")
  expect_match(
    range$reply$preview$summary,
    "does not say how likely",
    all = FALSE
  )

  # A later answer completes the range, and both answers are kept.
  sure <- ask_forecast(
    record,
    "I'm 80% sure of that",
    "belief",
    probability_percent = 80,
    existing = held(range$draft)
  )
  v <- sure$draft$values
  expect_identical(v$lower_percent, 10)
  expect_identical(v$probability_percent, 80)
  expect_identical(v$answer, "Maybe 10% to 30% / I'm 80% sure of that")
  expect_match(sure$reply$preview$plot, "What the belief implies")

  # A new range starts again, without the old probability.
  again <- ask_forecast(
    record,
    "Or rather 5% to 20%",
    "belief",
    lower_percent = 5,
    upper_percent = 20,
    existing = held(sure$draft)
  )
  expect_null(again$draft$values$probability_percent)
  expect_identical(again$draft$values$offer, "Migration at $5,000")
  expect_identical(again$draft$values$answer, "Or rather 5% to 20%")
  # Leaving a blank probability alone does not turn it into 90 either.
  shown <- ask_forecast(
    record,
    "Show it for 200 accounts",
    "belief",
    cohort_size = 200,
    existing = held(again$draft)
  )
  expect_null(shown$draft$values$probability_percent)
})

test_that("two offers can be drafted from separate words", {
  skip_if_not_installed("ellmer")
  a <- ask_forecast(
    elicitation_record(adoption_claim()),
    "At $5,000 I say 10-30%. At $3,500 it is 15-45%. I'm 90% sure of both.",
    "belief",
    source_quote = "At $5,000 I say 10-30%",
    offer = "Migration at $5,000",
    lower_percent = 10,
    upper_percent = 30,
    probability_percent = 90,
    probability_quote = "I'm 90% sure of both",
    second_offer = "Migration at $3,500",
    second_lower_percent = 15,
    second_upper_percent = 45,
    second_quote = "At $3,500 it is 15-45%"
  )
  expect_identical(
    a$draft$values$answer,
    "At $5,000 I say 10-30% / I'm 90% sure of both"
  )
  expect_identical(a$draft$values$second_answer, "At $3,500 it is 15-45%")
  expect_match(a$reply$preview$plot, "Migration at $3,500", fixed = TRUE)
  expect_error(
    ask_forecast(
      elicitation_record(adoption_claim()),
      "The other one, 15-45%",
      "belief",
      second_lower_percent = 15,
      second_upper_percent = 45
    ),
    "Say what the second offer is"
  )
})

test_that("a scenario and a forecast are drafted without entering the record", {
  skip_if_not_installed("ellmer")
  local_mocked_bindings(now_utc = function() "2026-06-01T00:00:00Z")
  prior <- adoption_prior()
  record <- believed(prior)
  s <- ask_forecast(
    record,
    "What if we charged $6,500?",
    "scenario",
    label = "Higher price",
    conditions = "price = $6,500",
    assumed_percent = 12
  )
  expect_identical(s$draft$values$basis_id, prior$id)
  expect_identical(s$draft$values$offer, "Migration at $5,000")
  expect_match(s$reply$preview$status, "not a forecast")

  a <- ask_june(record)
  expect_identical(a$draft$values$offer, "Migration at $5,000")
  expect_identical(a$draft$values$threshold_percent, 20)
  expect_match(a$reply$preview$status, "Not frozen")
  expect_match(a$reply$preview$plot, "^Not frozen yet: Migration")
  expect_no_match(a$reply$preview$plot, "Frozen", fixed = TRUE)
  expect_match(
    a$reply$preview$summary,
    "settle by the end of 2026-07-31",
    all = FALSE
  )

  # A model needs its scenario named, and an old one is not carried over.
  world <- suppose_model_example("conversion")
  modeled <- record_model_world(record, world)
  m <- ask_june(
    modeled,
    basis_id = world$id,
    world_scenario = 16,
    offer = "10% discount"
  )
  expect_identical(m$draft$values$world_scenario, "16")
  expect_identical(
    ask_june(modeled, existing = held(m$draft))$draft$values$world_scenario,
    "16"
  )
  expect_error(
    ask_june(
      modeled,
      basis_id = world$id,
      offer = "10% discount",
      existing = held(ask_june(modeled, basis_id = prior$id)$draft)
    ),
    "Choose a"
  )
  back <- ask_june(modeled, basis_id = prior$id, existing = held(m$draft))
  expect_identical(back$draft$values$world_scenario, "")
  expect_identical(back$draft$values$offer, "Migration at $5,000")
})

test_that("chat has no way to confirm, keep, freeze or assess", {
  skip_if_not_installed("ellmer")
  s <- form_session(suppose_example())$session
  tool <- Filter(
    function(t) identical(t@name, "draft_forecast"),
    s$tools(s$begin("Help"))
  )[[1]]
  fields <- names(tool@arguments@properties)
  expect_no_match(fields, "independent|unseen|assess|results|author")
  expect_snapshot(error = TRUE, {
    ask_june(believed(), assumed_percent = 12)
  })
  expect_error(ask_june(believed(), deadline = "soon"), "Choose the day")
  expect_error(
    ask_june(believed(), eligible_population = ""),
    "who is eligible"
  )
  expect_error(
    ask_june(elicitation_record(adoption_claim())),
    "Keep a belief first"
  )
  expect_error(
    ask_forecast(believed(), "Assess it", "assess"),
    "must be one of"
  )
})

test_that("a draft is kept with what the person made of it", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  prior <- adoption_prior()
  drawer(
    believed(prior),
    {
      a <- ask_june(current())
      drafts$freeze <- a$draft
      session$flushReact()
      expect_match(steps$freeze$status(), "Chat filled in this form")
      card <- output$`rate-freeze_card`$html
      expect_match(card, "Prepared from chat")
      expect_match(card, "settle by the end of 2026-07-31")
      expect_no_match(card, "checked=")
      expect_null(current()$forecasts)

      # The browser reports the form that chat filled in.
      do.call(type, c("freeze", a$draft$values))
      press("freeze", "keep")
      expect_match(steps$freeze$status(), "Tick each statement")
      # The person corrects a value, so the preview no longer counts.
      type("freeze", cohort_size = 50, independent = TRUE, unseen = TRUE)
      press("freeze", "keep")
      expect_match(steps$freeze$status(), "Preview again")
      press("freeze", "preview")
      press("freeze", "keep")
      expect_match(steps$freeze$status(), "Forecast frozen")
      forecast <- current()$forecasts[[1]]
      expect_equal(forecast$cohort$size, 50)
      expect_equal(forecast$form_draft$values$cohort_size, 40)
      expect_identical(forecast$author, "Ada")
      expect_null(shiny::isolate(drafts$freeze))
      expect_match(output$`rate-kept`$html, "Prepared from chat")

      path <- withr::local_tempfile(fileext = ".json")
      write_record(current(), path)
      expect_identical(json_data(read_record(path)), json_data(current()))
    },
    now = "2026-06-01T00:00:00Z"
  )
})

test_that("an untouched draft is kept as it was shown", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  said <- "I think 10% to 25%, 90% sure."
  drawer(elicitation_record(adoption_claim()), {
    a <- ask_forecast(
      current(),
      said,
      "belief",
      offer = "Migration at $5,000",
      lower_percent = 10,
      upper_percent = 25,
      probability_percent = 90,
      threshold_percent = 15
    )
    drafts$belief <- a$draft
    session$flushReact()
    do.call(type, c("belief", a$draft$values))
    press("belief", "keep")
    # The draft also changed the rate that matters, so the claim was revised.
    expect_length(current()$revisions, 2)
    expect_identical(current()$rates[[1]]$form_draft$source_quote, said)

    s <- ask_forecast(
      current(),
      "What if it were 12%?",
      "scenario",
      label = "Pessimistic",
      assumed_percent = 12
    )
    drafts$scenario <- s$draft
    session$flushReact()
    do.call(type, c("scenario", s$draft$values))
    press("scenario", "keep")
    expect_identical(current()$rates[[2]]$form_draft$form, "forecast_scenario")
    expect_silent(validate_record(current()))
  })
})

test_that("a draft never replaces what the person typed meanwhile", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  drawer(
    believed(),
    {
      do.call(
        type,
        c("freeze", basis_id = names(forecast_basis_choices(current())), {
          freeze_form(world_scenario = "")
        })
      )
      state <- controller$form_state()
      a <- ask_june(current(), cohort_size = 60, existing = state)
      expect_identical(
        a$draft$form_base_id,
        state$forecast_freeze$version
      )
      expect_contains(a$draft$preserved_fields, "threshold_percent")
      type("freeze", eligible_population = "Accounts in the north")
      drafts$freeze <- a$draft
      session$flushReact()
      expect_match(steps$freeze$status(), "Your changes are kept")
      expect_null(steps$freeze$staged())
      expect_match(output$`rate-freeze_card`$html, "Use the chat draft instead")
      # They can still preview their own, without the draft.
      press("freeze", "preview")
      expect_match(
        output$`rate-freeze_card`$html,
        "Accounts in the north"
      )
      type("freeze", use_chat = 1)
      expect_null(steps$freeze$incoming())
      expect_match(
        output$`rate-freeze_card`$html,
        "for 60 from: Accounts on the legacy plan"
      )
    },
    now = "2026-06-01T00:00:00Z"
  )
})

test_that("a draft for an earlier record is refused, and one can be restored", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  drawer(
    believed(),
    {
      a <- ask_june(current())
      saved <- decode_inquiry_history(encode_inquiry_history(
        current(),
        NULL,
        a$messages,
        forms = list(forecast_freeze = a$draft)
      ))
      expect_identical(json_data(saved$forms[[1]]), json_data(a$draft))
      controller$restore(saved$forms)
      expect_match(steps$freeze$status(), "Chat filled in this form")
      expect_false(is.null(steps$freeze$staged()))

      # Settled by the time the conversation is opened again.
      clock$now <- "2026-09-01T00:00:00Z"
      controller$restore(saved$forms)
      expect_match(steps$freeze$status(), "deadline must be in the future")
      expect_null(steps$freeze$staged())

      clock$now <- "2026-06-01T00:00:00Z"
      claim <- utils::tail(current()$revisions, 1)[[1]]$claim
      current(record_revision(current(), claim, reason = "Checked again"))
      controller$restore(saved$forms)
      expect_match(steps$freeze$status(), "The record changed since chat")
      expect_null(steps$freeze$staged())
    },
    now = "2026-06-01T00:00:00Z"
  )
})

test_that("a kept draft must fit what it is kept with", {
  skip_if_not_installed("ellmer")
  local_mocked_bindings(now_utc = function() "2026-06-01T00:00:00Z")
  prior <- adoption_prior()
  record <- believed(prior)
  d <- ask_june(record)$draft
  freeze <- function(x, draft) {
    forecast_form_build(x, "freeze", d$values, "Ada", draft)$record
  }
  frozen <- freeze(record, d)
  expect_identical(frozen$forecasts[[1]]$form_draft, d)
  # The record has moved on.
  expect_error(freeze(frozen, d), class = "suppose_reference")
  scenario <- rate_scenario(prior, "Lower", 40, assumed_rate = 0.1)
  expect_snapshot(error = TRUE, {
    record_rate(record, scenario, "Ada", "Look", TRUE, form_draft = d)
  })
  expect_error(
    record_rate(record, scenario, "Ada", "Look", TRUE, form_draft = list()),
    class = "suppose_error"
  )
  # A saved record cannot swap in another kind of draft.
  tampered <- frozen
  f <- frozen$forecasts[[1]]
  other <- ask_forecast(
    record,
    "What if?",
    "scenario",
    label = "Lower"
  )$draft
  f$form_draft <- other
  f$id <- NULL
  f$type <- NULL
  tampered$forecasts <- list(seal(f, "suppose_forecast"))
  expect_error(validate_record(tampered), class = "suppose_reference")
})

test_that("chat opens the form it filled in, through the whole app", {
  skip_if_no_app()
  skip_if_not_installed("ellmer")
  local_mocked_bindings(now_utc = function() "2026-06-01T00:00:00Z")
  shiny::testServer(
    function(input, output, session) {
      state <- inquiry_server(input, output, session, believed())
    },
    {
      session$setInputs(author = "Ada")
      message <- "What if we charged $6,500?"
      ask <- function() {
        id <- state$assistant$begin(message)
        tools <- state$assistant$tools(id)
        names(tools) <- vapply(tools, function(t) t@name, character(1))
        tools$draft_forecast(
          step = "scenario",
          source_quote = message,
          reason = "Price",
          label = "Higher price"
        )
        id
      }
      ask()
      state$assistant$cancel()
      session$flushReact()
      expect_length(state$forms(), 0)
      id <- ask()
      state$assistant$finish(id, "Prepared.")
      session$flushReact()
      expect_named(state$forms(), "forecast_scenario")
      expect_match(output$`forecast-scenario_status`, "Chat filled in")
      expect_length(state$record()$rates, 1)

      do.call(
        session$setInputs,
        stats::setNames(
          state$forms()[[1]]$values,
          paste0("forecast-scenario_", names(state$forms()[[1]]$values))
        )
      )
      session$setInputs(`forecast-scenario_keep` = 1)
      expect_length(state$record()$rates, 2)
      expect_length(state$forms(), 0)
    }
  )
})

test_that("a second range does not borrow the certainty of the first", {
  skip_if_not_installed("ellmer")
  record <- elicitation_record(adoption_claim())
  first <- ask_forecast(
    record,
    "10% to 30%, and I am 90% sure",
    "belief",
    offer = "Migration at $5,000",
    lower_percent = 10,
    upper_percent = 30,
    probability_percent = 90
  )
  second <- function(message, ...) {
    ask_forecast(
      record,
      message,
      "belief",
      second_offer = "Migration at $3,500",
      second_lower_percent = 15,
      second_upper_percent = 45,
      ...,
      existing = held(first$draft)
    )
  }
  unsure <- second("For the cheaper offer, maybe 15-45%")
  expect_null(unsure$draft$values$probability_percent)
  expect_identical(unsure$draft$values$upper_percent, 30)
  expect_match(unsure$reply$preview$status, "not a belief with numbers")
  sure <- second(
    "For the cheaper offer 15-45%, also 90% sure",
    probability_percent = 90
  )
  expect_identical(sure$draft$values$probability_percent, 90)
  expect_match(sure$reply$preview$status, "Preview only")
})
