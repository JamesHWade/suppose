# A scripted OpenAI-compatible provider in a background R process. A request
# that is not answering a tool gets one call to `tool_name`; a request that
# carries the tool's result gets a short text reply. Deputy then runs a real
# turn, so its permission checks apply as they do in the workbench. `more`
# holds the arguments of further calls to make in the same response, and
# `tool_name` can then name one tool for each. "<results>" in an argument
# becomes the folder that the description of Console's tool names.
local_scripted_provider <- function(
  tool_name,
  arguments,
  more = list(),
  env = parent.frame()
) {
  skip_if_not_installed("callr")
  skip_if_not_installed("httpuv")
  port <- httpuv::randomPort()
  process <- callr::r_bg(
    function(port, tool_name, calls) {
      json <- function(x) {
        as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"))
      }
      usage <- list(
        prompt_tokens = 10L,
        completion_tokens = 5L,
        total_tokens = 15L
      )
      reply <- function(body) {
        about <- unlist(lapply(body$tools, function(t) {
          t$`function`$description
        }))
        found <- regexpr("[^`]*/console/results-[^`]*", about)
        folder <- regmatches(about, found)[1]
        arguments <- function(call) {
          if (is.na(folder)) {
            json(call)
          } else {
            gsub("<results>", folder, json(call))
          }
        }
        # ellmer puts a result made of text and images in a further message.
        roles <- vapply(body$messages, function(m) m$role, character(1))
        answering <- "tool" %in% roles
        calls <- lapply(seq_along(calls), function(i) {
          list(
            index = i - 1L,
            id = paste0("scripted_call_", i),
            type = "function",
            `function` = list(
              name = rep_len(tool_name, length(calls))[[i]],
              arguments = arguments(calls[[i]])
            )
          )
        })
        finish <- if (answering) "stop" else "tool_calls"
        if (!isTRUE(body$stream)) {
          message <- if (answering) {
            list(role = "assistant", content = "Scripted reply.")
          } else {
            list(role = "assistant", content = NULL, tool_calls = calls)
          }
          return(list(
            type = "application/json",
            text = json(list(
              id = "scripted",
              object = "chat.completion",
              model = "fixture",
              choices = list(list(
                index = 0L,
                message = message,
                finish_reason = finish
              )),
              usage = usage
            ))
          ))
        }
        delta <- if (answering) {
          list(role = "assistant", content = "Scripted reply.")
        } else {
          list(role = "assistant", tool_calls = calls)
        }
        chunk <- function(choices, extra = list()) {
          paste0(
            "data: ",
            json(c(
              list(
                id = "scripted",
                object = "chat.completion.chunk",
                model = "fixture",
                choices = choices
              ),
              extra
            )),
            "\n\n"
          )
        }
        list(
          type = "text/event-stream",
          text = paste0(
            chunk(list(list(index = 0L, delta = delta, finish_reason = NULL))),
            chunk(list(list(
              index = 0L,
              delta = structure(list(), names = character()),
              finish_reason = finish
            ))),
            chunk(list(), list(usage = usage)),
            "data: [DONE]\n\n"
          )
        )
      }
      httpuv::runServer(
        "127.0.0.1",
        port,
        list(call = function(req) {
          body <- jsonlite::fromJSON(
            rawToChar(req$rook.input$read()),
            simplifyVector = FALSE
          )
          out <- reply(body)
          list(
            status = 200L,
            headers = list(`Content-Type` = out$type),
            body = out$text
          )
        })
      )
    },
    args = list(
      port = port,
      tool_name = tool_name,
      calls = c(list(arguments), more)
    )
  )
  withr::defer(process$kill(), envir = env)
  deadline <- Sys.time() + 20
  repeat {
    listening <- tryCatch(
      {
        connection <- suppressWarnings(socketConnection(
          "127.0.0.1",
          port,
          open = "r+",
          timeout = 1
        ))
        close(connection)
        TRUE
      },
      error = function(e) FALSE
    )
    if (listening) {
      break
    }
    if (!process$is_alive()) {
      stop("The scripted provider stopped: ", process$read_all_error())
    }
    if (Sys.time() > deadline) {
      stop("The scripted provider did not start listening.")
    }
    Sys.sleep(0.1)
  }
  paste0("http://127.0.0.1:", port, "/v1")
}
