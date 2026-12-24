# The drawer panel for files that chat offers from the sandbox. It shows what a
# file holds and where it came from. Nothing enters the record until the person
# adds it.
artifact_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tags$details(
    id = ns("panel"),
    shiny::tags$summary("Files from the sandbox"),
    shiny::tags$p(
      "When code in the sandbox makes something for your record, chat can offer it here. You decide whether to add it."
    ),
    shiny::uiOutput(ns("waiting")),
    shiny::tags$div(
      role = "status",
      `aria-live` = "polite",
      shiny::textOutput(ns("status"))
    ),
    shiny::uiOutput(ns("kept"))
  )
}

# `forms` holds the waiting files among chat's other drafts. `followup()` puts
# text in the composer, and `open_attached()` shows something from the record.
artifact_server <- function(
  id,
  current,
  forms,
  guard,
  author = function() "You",
  followup = function(message) NULL,
  open_attached = function(kind, id) NULL
) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    status <- shiny::reactiveVal("")
    drafts <- distinct_reactive(function() artifact_drafts(forms()))
    chosen <- shiny::reactive({
      shiny::req(length(drafts()) > 0)
      name <- input$file %||% ""
      drafts()[[
        if (name %in% names(drafts())) name else artifact_first(drafts())
      ]]
    })
    # What the person corrected about a table of predictors.
    corrected <- shiny::reactive({
      artifact_corrected(chosen(), function(field) {
        input[[artifact_input(chosen(), field)]]
      })
    })
    # Only predictors read the record here, so a snapshot is parsed once.
    content <- shiny::reactive({
      v <- chosen()$values
      artifact_content(v$kind, v$text, current(), corrected(), author())
    })
    basis <- shiny::reactive(proposal_basis_id(current()))
    # What a person did last is old news in another conversation, and once chat
    # offers something else.
    inquiry <- distinct_reactive(function() {
      current()$revisions[[1]]$claim$id
    })
    shiny::observeEvent(inquiry(), status(""))
    seen <- list()
    shiny::observeEvent(drafts(), {
      offered <- unique(lapply(unname(drafts()), artifact_request))
      if (length(setdiff(offered, seen))) {
        status("")
      }
      seen <<- union(seen, offered)
    })

    output$waiting <- shiny::renderUI({
      waiting <- drafts()
      if (!length(waiting)) {
        return(shiny::tags$p(class = "hint", "No file is waiting for you."))
      }
      shiny::tagList(
        if (length(waiting) > 1L) {
          shiny::selectInput(
            ns("file"),
            paste(length(waiting), "files are waiting"),
            stats::setNames(
              names(waiting),
              vapply(waiting, artifact_label, character(1))
            ),
            selected = artifact_first(waiting),
            selectize = FALSE,
            width = "100%"
          )
        },
        shiny::uiOutput(ns("about")),
        shiny::uiOutput(ns("picture")),
        shiny::uiOutput(ns("findings")),
        shiny::uiOutput(ns("origin")),
        shiny::uiOutput(ns("decide"))
      )
    })
    output$about <- shiny::renderUI({
      shiny::tagList(
        shiny::tags$h4(
          class = "record-step-heading",
          artifact_label(chosen())
        ),
        switch(
          chosen()$values$kind,
          model_world = artifact_world_ui(content()),
          projection = projection_about_ui(content()),
          # Typing does not draw the fields again, and what someone typed is
          # still there after a look at another file.
          predictors = artifact_predictors_ui(
            shiny::isolate(current()),
            chosen(),
            shiny::isolate(corrected()),
            function(field) ns(artifact_input(chosen(), field))
          )
        )
      )
    })
    output$picture <- shiny::renderUI({
      shiny::req(chosen()$values$kind != "predictors")
      shiny::tagList(
        shiny::plotOutput(ns("plot"), height = "auto"),
        # The plot's own text says as much to people who cannot see it.
        shiny::tags$p(
          class = "hint",
          `aria-hidden` = "true",
          shiny::textOutput(ns("caption"), inline = TRUE)
        )
      )
    })
    plotted <- shiny::reactive({
      shiny::req(chosen()$values$kind != "predictors")
      artifact_plot(chosen()$values$kind, content())
    })
    output$plot <- shiny::renderPlot(
      print(plotted()$plot),
      height = function() plotted()$height,
      res = 90,
      alt = shiny::reactive(plotted()$alt)
    )
    output$caption <- shiny::renderText(plotted()$caption)
    output$findings <- shiny::renderUI({
      switch(
        chosen()$values$kind,
        model_world = artifact_limitations_ui(content()),
        projection = projection_findings_ui(content())
      )
    })
    output$origin <- shiny::renderUI({
      artifact_origin_ui(current(), chosen(), chosen()$values)
    })

    # A click names the draft that was on screen, which can have changed since.
    button <- function(action, label, class = "btn btn-default") {
      shiny::tags$button(
        type = "button",
        class = class,
        onclick = sprintf(
          "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
          ns(action),
          chosen()$id
        ),
        label
      )
    }
    output$decide <- shiny::renderUI({
      stale <- !identical(chosen()$base_id, basis())
      # A correction that does not work says so here, before anyone adds it.
      obstacle <- tryCatch(
        artifact_obstacle(current(), chosen()$values$kind, content()),
        suppose_error = function(e) cli::ansi_strip(conditionMessage(e))
      )
      shiny::tagList(
        if (stale) {
          shiny::tags$p(
            class = "record-alert",
            "Your record changed after chat offered this file. Check that the file still belongs in it."
          )
        } else if (!is.null(obstacle)) {
          shiny::tags$p(class = "record-alert", obstacle)
        },
        shiny::tags$div(
          class = "record-step-actions",
          if (stale) {
            button("confirm", "It still belongs")
          } else if (is.null(obstacle)) {
            button("add", "Add to my record", "btn btn-primary")
          },
          button("change", "Ask for a change"),
          button("decline", "Decline")
        )
      )
    })
    act <- function(action, code) {
      shiny::observeEvent(input[[action]], {
        tryCatch(
          {
            if (!identical(input[[action]], chosen()$id)) {
              abort_suppose(
                "Chat offered a new version of this file. Review that one.",
                "stale"
              )
            }
            code(chosen())
          },
          error = function(e) status(cli::ansi_strip(conditionMessage(e)))
        )
      })
    }
    act("add", function(d) {
      guard()
      x <- current()
      added <- add_artifact(
        x,
        d,
        content(),
        author(),
        edited = !identical(corrected(), d$values$table)
      )
      # The other files were offered for the record that this one is now part of.
      rest <- forms()
      rest[[d$form]] <- NULL
      forms(rebase_artifact_drafts(rest, x, added))
      current(added)
      status("Added to your record.")
    })
    act("confirm", function(d) {
      guard()
      saved <- forms()
      saved[[d$form]] <- rebase_draft(d, current())
      forms(saved)
      status("Checked against your record as it is now.")
    })
    # This changes no record, so it needs no guard.
    act("decline", function(d) {
      saved <- forms()
      saved[[d$form]] <- NULL
      forms(saved)
      status("Declined. Your record is unchanged.")
    })
    act("change", function(d) {
      followup(sprintf(
        "Please change %s (%s) and offer it again. What should change: ",
        d$values$title,
        basename(d$values$path)
      ))
    })
    output$status <- shiny::renderText(status())

    kept <- distinct_reactive(function() current()$artifacts)
    output$kept <- shiny::renderUI({
      if (!length(kept())) {
        return(NULL)
      }
      x <- shiny::isolate(current())
      shiny::tagList(
        shiny::tags$h4(class = "record-step-heading", "Added, latest first"),
        lapply(rev(kept()), function(a) {
          artifact_kept_ui(x, a, ns("open"))
        })
      )
    })
    shiny::observeEvent(input$open, {
      a <- Find(
        function(a) identical(a$attached_id, input$open),
        current()$artifacts
      )
      if (!is.null(a)) {
        open_attached(a$kind, a$attached_id)
      }
    })
    list(
      status = status,
      # What waits, so that chat does not offer it again.
      form_state = function() {
        waiting <- artifact_waiting(forms())
        if (length(waiting)) {
          list(values = list(waiting = waiting), version = object_id(waiting))
        }
      }
    )
  })
}

# The record with a file's content, and with where it came from.
add_artifact <- function(x, draft, content, author, edited = FALSE) {
  check_seal(draft, "suppose_form_draft")
  if (!identical(draft$base_id, proposal_basis_id(x))) {
    abort_suppose(
      "Your record changed after chat offered this file. Check that it still belongs, then add it.",
      "stale"
    )
  }
  kind <- draft$values$kind
  obstacle <- artifact_obstacle(x, kind, content)
  if (!is.null(obstacle)) {
    abort_suppose("{obstacle}", "artifact")
  }
  x <- switch(
    kind,
    model_world = record_model_world(x, content),
    projection = record_projection(x, content),
    predictors = record_predictors(x, content)
  )
  record_artifact(
    x,
    draft$values,
    content$id,
    draft$source_quote,
    draft$reason,
    author,
    edited = edited
  )
}

# Each version of a file has inputs of its own, so nothing typed for one counts
# for another.
artifact_input <- function(draft, field) {
  paste(field, object_id(draft$values), sep = "_")
}

# What the draft says about its table, with what the person typed instead.
artifact_corrected <- function(draft, typed) {
  table <- draft$values$table
  for (field in names(table)) {
    value <- typed(field)
    if (!is.null(value)) {
      if (field == "predictor_units") {
        value <- comma_words(value)
      }
      if (!identical(as.character(table[[field]]), value)) {
        table[[field]] <- value
      }
    }
  }
  table
}

rebase_draft <- function(draft, x) {
  draft$id <- NULL
  draft$base_id <- proposal_basis_id(x)
  seal(draft, "suppose_form_draft")
}

# Adding one file changes the record, but not whether the next one belongs.
rebase_artifact_drafts <- function(forms, before, after) {
  basis <- proposal_basis_id(before)
  for (name in names(artifact_drafts(forms))) {
    if (identical(forms[[name]]$base_id, basis)) {
      forms[[name]] <- rebase_draft(forms[[name]], after)
    }
  }
  forms
}

artifact_request <- function(draft) draft$context$request_id

# The first file that chat offered in its latest response with files.
artifact_first <- function(drafts) {
  requests <- lapply(drafts, artifact_request)
  latest <- utils::tail(requests, 1)
  names(drafts)[[match(latest, requests)]]
}

artifact_label <- function(draft) {
  paste0(
    artifact_kinds[[draft$values$kind]]$label,
    ": ",
    draft$values$title
  )
}

artifact_world_ui <- function(w) {
  made <- w$provenance
  notes <- list(
    world_format_group_scope(w),
    world_format_autocor_note(w),
    world_format_censoring_note(w),
    world_format_truncation_note(w)
  )
  shiny::tagList(
    inquiry_field("Model", c(w$formula, w$assumptions)),
    inquiry_field("Scope", w$scope),
    inquiry_field("Data", w$source),
    inquiry_field(
      "Fit",
      c(
        sprintf(
          "%s %s. Maximum R-hat: %s. Divergent transitions: %s.",
          made$engine,
          made$version,
          if (is.null(made$max_rhat)) {
            "not available"
          } else {
            format(round(made$max_rhat, 3))
          },
          made$divergences %||% "not available"
        ),
        made$diagnostics
      )
    ),
    lapply(Filter(Negate(is.null), notes), function(note) {
      shiny::tags$p(class = "record-alert", note)
    })
  )
}

artifact_table_note <- function() {
  shiny::tags$p(
    class = "record-alert",
    "Code prepared this table. Check that it holds what was measured, and nothing simulated or filled in."
  )
}

# `input_id()` gives the input for a field that the person can correct.
artifact_predictors_ui <- function(x, draft, table, input_id) {
  measured <- stats::setNames(
    vapply(x$observations, `[[`, character(1), "id"),
    vapply(
      x$observations,
      function(a) {
        sprintf(
          "%s (%s rows)",
          a$data$source,
          format_count(length(a$data$rows))
        )
      },
      character(1)
    )
  )
  data <- measurement_table(draft$values$text)
  shiny::tagList(
    artifact_table_note(),
    shiny::selectInput(
      input_id("measurements_id"),
      "Measurements that these describe",
      measured,
      selected = table$measurements_id,
      selectize = FALSE,
      width = "100%"
    ),
    shiny::textInput(
      input_id("predictor_units"),
      paste(
        "Units of",
        paste(setdiff(names(data), "observation_id"), collapse = ", ")
      ),
      paste(table$predictor_units, collapse = ", "),
      width = "100%"
    ),
    shiny::textInput(
      input_id("source"),
      "Where these numbers come from",
      table$source,
      width = "100%"
    ),
    predictor_rows_ui(
      lapply(seq_len(nrow(data)), function(i) as.list(data[i, ])),
      names(data)
    )
  )
}

artifact_limitations_ui <- function(content) {
  shiny::tags$details(
    shiny::tags$summary("Limitations"),
    shiny::tags$ul(lapply(content$limitations, shiny::tags$li))
  )
}

# For the width of the drawer, which shows a plot's title and notes as text.
artifact_plot <- function(kind, content) {
  if (kind == "projection") {
    plot <- plot_projection(content, "loss")
    return(list(
      plot = projection_drawer_plot(plot, "loss"),
      height = projection_plot_height(content, "loss"),
      caption = gsub("\n", " ", plot$labels$subtitle, fixed = TRUE),
      alt = ggplot2::get_alt_text(plot)
    ))
  }
  at <- world_reference_index(content)
  plot <- plot_model_world(content)
  about <- world_plot_alt(content, at, 1L, world_summary(content, at))
  list(
    plot = plot +
      ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL) +
      ggplot2::theme(legend.position = "bottom"),
    height = 360,
    caption = paste(c(plot$labels$subtitle, about), collapse = ". "),
    alt = about
  )
}

artifact_origin_ui <- function(x, draft, artifact) {
  shiny::tags$details(
    shiny::tags$summary("Where this comes from"),
    inquiry_field("Your words", draft$source_quote),
    inquiry_field("Why chat offers it", draft$reason),
    artifact_file_ui(x, artifact, artifact)
  )
}

# `file` has the path, size and hash. `source` says which code was running.
artifact_file_ui <- function(x, file, source) {
  analysis <- artifact_analysis(x, source)
  shiny::tagList(
    inquiry_field(
      "File",
      c(
        file$path,
        paste(format_count(file$bytes), "bytes"),
        paste("SHA-256:", file$sha256)
      )
    ),
    if (!is.null(analysis)) {
      e <- analysis_view(analysis)$execution
      shiny::tagList(
        inquiry_field(
          "Code",
          "This code was running when the file last changed. Saved analyses has its output."
        ),
        execution_code_ui(e)
      )
    } else if (is.null(source$execution_id)) {
      shiny::tags$p(
        class = "hint",
        "Suppose did not see which code wrote this file."
      )
    } else {
      shiny::tags$p(
        class = "hint",
        "The code that wrote this file is not in your record."
      )
    }
  )
}

artifact_kept_ui <- function(x, a, open_id) {
  held <- Find(
    function(entry) identical(entry$id, a$attached_id),
    x[[artifact_collections[[a$kind]]]]
  )
  shiny::tags$details(
    shiny::tags$summary(paste0(
      artifact_kinds[[a$kind]]$label,
      ": ",
      artifact_title(a$kind, held)
    )),
    inquiry_field("Added by", paste(a$author, "on", a$created_at)),
    inquiry_field("Your words", a$source_quote),
    inquiry_field("Why", a$reason),
    if (a$edited) {
      shiny::tags$p(class = "hint", "Changed by hand before it was added.")
    },
    artifact_file_ui(x, a$file, a),
    if (a$kind %in% c("model_world", "projection")) {
      # The ID is a digest that the seal has checked.
      shiny::tags$button(
        type = "button",
        class = "btn btn-default",
        onclick = sprintf(
          "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
          open_id,
          a$attached_id
        ),
        switch(
          a$kind,
          model_world = "Explore this model",
          projection = "Open this comparison"
        )
      )
    }
  )
}
