# Rebind the synthetic service export to this run's newly created review.
coating_delivery <- function(x, i, edit = identity) {
  files <- list.files(test_path("coating"), full.names = TRUE)
  packet <- jsonlite::read_json(files[[i]])
  for (j in seq_along(packet$members)) {
    r <- evidence_json(packet$members[[j]]$json)
    r$scope <- evidence_review(x, x$research_designs[[1]]$id, FALSE)
    r <- edit(r)
    text <- as.character(jsonlite::toJSON(
      r,
      auto_unbox = TRUE,
      null = "null",
      digits = NA
    ))
    packet$members[[j]] <- list(json = text, sha256 = evidence_hash(text))
  }
  packet$snapshot_id <- evidence_hash(paste0(
    vapply(packet$members, `[[`, "", "sha256"),
    collapse = ""
  ))
  packet
}

coating_review <- function() {
  x <- suppose_worked_example("regression", seed = 1)
  v <- coating_design_values(x)
  v$threshold <- 8
  v$preference <- "Require 8 MPa"
  d <- research_design_form_preview(x, v)
  record_research_design(x, d, "low-6", "A", "Cooler in a tie", TRUE)
}

preview_delivery <- function(
  x,
  i,
  edit = identity,
  role = "update",
  exposure = "explored"
) {
  preview_review_evidence(
    x,
    coating_delivery(x, i, edit),
    "A",
    "Check lab report",
    role,
    exposure
  )
}

test_that("a correction, retry and repeated reading keep their scientific identities offline", {
  original <- x <- coating_review()
  for (i in 1:5) {
    p <- preview_delivery(x, i)
    expect_identical(p$retry, i == 2)
    expect_equal(length(p$active), c(1, 1, 1, 2, 3)[i])
    expect_equal(
      length(unique(vapply(p$active, `[[`, "", "preparation"))),
      c(1, 1, 1, 1, 2)[i]
    )
    expect_error(attach_review_evidence(x, p), class = "suppose_review")
    newer <- attach_review_evidence(x, p, TRUE)
    if (i == 2) {
      expect_identical(x, newer)
    }
    if (i == 1) {
      expect_error(
        attach_review_evidence(newer, p, TRUE),
        class = "suppose_stale"
      )
    }
    x <- newer
  }
  path <- withr::local_tempfile()
  write_record(x, path)
  reopened <- read_record(path)
  expect_identical(object_id(x), object_id(reopened))
  rows <- evidence_rows(reopened)
  expect_length(rows, 4)
  chat <- inquiry_evidence(reopened, "readings")$groups[[1]]
  expect_identical(
    chat$summary,
    "3 active readings \u00b7 2 of 6 independent preparations"
  )
  expect_identical(
    vapply(chat$versions, function(r) r$active, logical(1)),
    c(FALSE, TRUE, TRUE, TRUE)
  )
  expect_identical(chat$versions[[2]]$supersedes, chat$versions[[1]]$result_id)
  expect_identical(chat$versions[[2]]$explanation, rows[[2]]$explanation)
  expect_identical(chat$versions[[2]]$attachment$role, "update")
  expect_identical(chat$versions[[2]]$attachment$reason, "Check lab report")
  brief <- inquiry_context_summary(list(base = reopened))
  expect_identical(brief$retained_counts$review_evidence, 4L)
  expect_identical(brief$latest_measurement[[1]]$summary, chat$summary)
  expect_identical(rows[[2]]$supersedes, rows[[1]]$result_id)
  expect_identical(rows[[2]]$measurement_id, rows[[1]]$measurement_id)
  expect_equal(
    vapply(active_readings(rows), `[[`, numeric(1), "value"),
    c(49200, 49300, 50100)
  )
  expect_equal(x$review_evidence[[1]]$attachment$data$rows[[1]]$converted, 50)
  expect_equal(x$review_evidence[[2]]$attachment$data$rows[[1]]$converted, 49.2)
  expect_identical(x$regressions, original$regressions)
  expect_identical(x$observations, original$observations)
  expect_identical(x$research_designs, original$research_designs)
  expect_error(
    planner_review(x, x$research_designs[[1]]$id, "campaign", "spec", 1),
    class = "suppose_stale"
  )
  expect_true(preview_delivery(reopened, 1)$retry)
  expect_error(preview_delivery(reopened, 6), class = "suppose_lossy")
})

test_that("unsupported or stale sources cannot be silently relabeled", {
  x <- coating_review()
  for (name in c("original", "correction")) {
    expect_error(
      preview_review_evidence(x, decision_example_read(name), "A", "B"),
      class = "suppose_source"
    )
  }
  r <- evidence_packet(coating_delivery(x, 1))[[1]]
  for (kind in c("prediction", "replay", "simulator")) {
    expect_error(
      evidence_check_row(utils::modifyList(r, list(origin = kind)), r$scope),
      class = "suppose_source"
    )
  }
  for (state in c("censored", "failed", "not_detected", "infeasible")) {
    expect_error(
      evidence_check_row(utils::modifyList(r, list(status = state)), r$scope),
      class = "suppose_lossy"
    )
  }
  expect_error(preview_delivery(x, 6), class = "suppose_lossy")
  expect_null(x$review_evidence)
  expect_error(preview_delivery(x, 3), class = "suppose_stale")
  expect_error(
    preview_delivery(x, 1, role = "assessment", exposure = "unseen"),
    class = "suppose_exposure"
  )
  expect_error(
    preview_delivery(x, 1, exposure = "prior"),
    class = "suppose_exposure"
  )
  expect_error(
    preview_delivery(x, 1, function(r) {
      r$scope$fit_id <- "wrong"
      r
    }),
    class = "suppose_stale"
  )
  expect_error(
    preview_delivery(x, 1, function(r) {
      r$preparation <- "P09"
      r
    }),
    class = "suppose_reference"
  )
  expect_error(
    preview_delivery(x, 1, function(r) {
      r$actual <- NULL
      r
    }),
    class = "suppose_settings"
  )
  packet <- coating_delivery(x, 1)
  packet$members[[1]]$json <- paste0(packet$members[[1]]$json, " ")
  expect_error(
    preview_review_evidence(x, packet, "A", "B"),
    class = "suppose_integrity"
  )
  newer <- record_revision(
    x,
    revise_claim(
      tail(x$revisions, 1)[[1]]$claim,
      "A",
      "Retarget",
      scope = "Another coating"
    ),
    reason = "New scope"
  )
  expect_error(preview_delivery(newer, 1), class = "suppose_stale")
})

test_that("zero, missing and unavailable uncertainty survive separately", {
  x <- coating_review()
  p <- preview_delivery(x, 1, function(r) {
    r$value <- 0
    r$uncertainty <- NULL
    r
  })
  expect_equal(p$data$rows[[1]]$converted, 0)
  expect_null(p$active[[1]]$uncertainty)
  x <- attach_review_evidence(x, p, TRUE)
  missing <- preview_delivery(x, 3, function(r) {
    r$value <- NULL
    r$status <- "missing"
    r
  })
  expect_length(missing$data$missing_ids, 1)
  expect_null(missing$data$rows[[1]]$converted)
  expect_error(
    preview_delivery(x, 1, function(r) {
      r$observation_id <- "renamed"
      r
    }),
    class = "suppose_reference"
  )
  expect_error(
    preview_delivery(x, 3, function(r) {
      r$raw_sha256 <- strrep("0", 64)
      r
    }),
    class = "suppose_stale"
  )
  expect_error(
    preview_delivery(x, 3, function(r) {
      r$supersedes <- "wrong"
      r
    }),
    class = "suppose_stale"
  )
})

test_that("specimen numbers can restart without replacing an earlier experiment", {
  x <- coating_review()
  x <- attach_review_evidence(x, preview_delivery(x, 1), TRUE)
  original <- evidence_rows(x)[[1]]
  design <- research_design_form_preview(x, coating_design_values(x))
  x <- record_research_design(x, design, "low-6", "A", "New batch", TRUE)
  second <- function(r) {
    r$scope <- evidence_review(x, x$research_designs[[2]]$id, FALSE)
    r$experiment_id <- "second"
    r$attempt_id <- paste0("second-", r$attempt_id)
    r$raw_sha256 <- evidence_hash(r$attempt_id)
    r$processing_revision <- r$result_id <- paste0("second-", r$result_id)
    r$observation_id <- paste0("obs-", r$result_id)
    if (!is.null(r$supersedes)) {
      r$supersedes <- paste0("second-", r$supersedes)
    }
    r
  }
  expect_error(
    preview_delivery(x, 1, function(r) {
      r <- second(r)
      r$attempt_id <- original$attempt_id
      r
    }),
    class = "suppose_duplicate"
  )
  x <- attach_review_evidence(x, preview_delivery(x, 1, second), TRUE)
  expect_error(
    preview_delivery(x, 3, function(r) {
      r <- second(r)
      r$supersedes <- original$result_id
      r
    }),
    class = "suppose_stale"
  )
  correction <- preview_delivery(x, 3, second)
  expect_length(correction$active, 1)
  x <- attach_review_evidence(x, correction, TRUE)
  path <- withr::local_tempfile()
  write_record(x, path)
  active <- active_readings(evidence_rows(read_record(path)))
  expect_identical(active, list(original, correction$active[[1]]))
})
