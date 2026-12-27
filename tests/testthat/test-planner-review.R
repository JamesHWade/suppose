reviewed_fixture <- function(choice = "low") {
  f <- research_design_fixture()
  d <- research_design_test_preview(f)
  x <- record_research_design(
    f$record,
    d,
    choice,
    "Ren\u00e9e",
    "Save material",
    TRUE
  )
  list(
    x = x,
    plan_id = x$research_designs[[1]]$id,
    campaign_id = "12345678-1234-4321-aaaa-123456789abc",
    spec_sha256 = strrep("a", 64),
    base_intent_version = 3L
  )
}

review_receipt <- function(args, review) {
  list(
    version = "reviewed-design-receipt/1",
    operation = "link_review",
    campaign_id = args$campaign_id,
    spec_sha256 = args$spec_sha256,
    review_id = args$plan_id,
    review_sha256 = review$review_sha256,
    receipt_id = "receipt-4",
    intent_version = 4L,
    campaign_version = 8L
  )
}

test_that("a review preserves an override and survives reopening with exact bytes", {
  args <- reviewed_fixture()
  review <- do.call(planner_review, args)
  payload <- jsonlite::parse_json(review$review_json)
  expect_identical(payload$choice, "low")
  expect_identical(payload$recommended, list("replicated"))
  expect_identical(payload$reviewer, "Ren\u00e9e")
  expect_identical(payload$reason, "Save material")
  expect_length(payload$candidates, 5L)
  expect_identical(payload$claim_id, tail(args$x$revisions, 1)[[1]]$claim$id)
  expect_identical(
    payload$predictor_units,
    args$x$research_designs[[1]]$design$predictor_units
  )
  expect_identical(
    review$review_sha256,
    digest::digest(
      charToRaw(review$review_json),
      algo = "sha256",
      serialize = FALSE
    )
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_record(args$x, path)
  args$x <- read_record(path)
  expect_identical(do.call(planner_review, args), review)
  receipt <- review_receipt(args, review)
  expect_identical(
    do.call(inspect_planner_receipt, c(args, list(receipt = receipt))),
    receipt
  )
})

test_that("only the current review can be prepared, but history remains inspectable", {
  args <- reviewed_fixture()
  receipt <- review_receipt(args, do.call(planner_review, args))
  x <- args$x
  claim <- revise_claim(
    tail(x$revisions, 1)[[1]]$claim,
    "A",
    "Retarget",
    scope = "new coating"
  )
  args$x <- record_revision(x, claim, reason = "Change scope")
  expect_condition(do.call(planner_review, args), class = "suppose_stale")
  expect_identical(
    do.call(inspect_planner_receipt, c(args, list(receipt = receipt))),
    receipt
  )
  expect_null(do.call(planner_review, reviewed_fixture("none")))
})

test_that("a different operation, review, destination or revision cannot substitute", {
  args <- reviewed_fixture()
  receipt <- review_receipt(args, do.call(planner_review, args))
  check <- function(value) {
    do.call(inspect_planner_receipt, c(args, list(receipt = value)))
  }
  for (field in c(
    "version",
    "operation",
    "review_id",
    "review_sha256",
    "campaign_id",
    "spec_sha256"
  )) {
    other <- receipt
    other[[field]] <- "other"
    expect_condition(check(other), class = "suppose_reference")
  }
  expect_condition(
    check(c(receipt, list(operation = "link_review"))),
    class = "suppose_reference"
  )
  receipt$intent_version <- 5L
  expect_condition(check(receipt), class = "suppose_reference")
})

test_that("a new review replaces only the choice available for sharing", {
  args <- reviewed_fixture()
  x <- args$x
  first <- do.call(planner_review, args)
  settings <- research_design_settings(x, args$plan_id)
  settings$candidates$cost <- 1e6
  revised <- do.call(design_regression, c(list(x), settings))
  args$x <- record_research_design(
    x,
    revised,
    "middle",
    "A",
    "Override to explore",
    TRUE
  )
  expect_condition(do.call(planner_review, args), class = "suppose_stale")
  args$plan_id <- args$x$research_designs[[2]]$id
  second <- do.call(planner_review, args)
  expect_false(identical(first$review_sha256, second$review_sha256))
  expect_identical(jsonlite::parse_json(second$review_json)$recommended, list())
  args$base_intent_version <- 4L
  expect_false(identical(
    do.call(planner_review, args)$review_sha256,
    second$review_sha256
  ))
})
