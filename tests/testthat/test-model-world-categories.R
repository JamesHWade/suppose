test_that("category probabilities are checked, summarized and plotted", {
  skip_if_not_installed("brms")
  skip_if_not_installed("ggplot2")

  cats_ord <- c("low", "mid", "high")
  d_ord <- data.frame(
    x = seq(1, 10, length.out = 15),
    rating = ordered(rep(cats_ord, 5), levels = cats_ord)
  )
  fit_ord <- make_mock_brmsfit(
    rating ~ x,
    data = d_ord,
    family = brms::cumulative("logit")
  )
  scen <- data.frame(x = seq(1, 10, by = 1))

  make_3d_epred <- function(n_d, n_s, cats) {
    arr <- array(
      0,
      dim = c(n_d, n_s, length(cats)),
      dimnames = list(NULL, NULL, cats)
    )
    for (j in seq_len(n_s)) {
      p1 <- max(0.05, 0.7 - 0.06 * j)
      p3 <- max(0.05, 0.05 + 0.06 * j)
      p2 <- 1 - p1 - p3
      for (i in seq_len(n_d)) {
        eps <- (i - n_d / 2) / (n_d * 20)
        q1 <- pmin(0.9, pmax(0.02, p1 + eps))
        q3 <- pmin(0.9, pmax(0.02, p3 - eps))
        q2 <- 1 - q1 - q3
        arr[i, j, ] <- c(q1, q2, q3)
      }
    }
    arr
  }

  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      make_3d_epred(length(draw_ids), nrow(newdata), cats_ord)
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      matrix(
        rep(1:3, length.out = length(draw_ids) * nrow(newdata)),
        length(draw_ids),
        nrow(newdata)
      )
    },
    code = {
      # Reject numeric threshold
      expect_error(
        inspect_defaults(fit_ord, scen, "x", c(x = "mg"), threshold = 2),
        class = "suppose_input"
      )
      # Reject invalid category name
      expect_error(
        inspect_defaults(
          fit_ord,
          scen,
          "x",
          c(x = "mg"),
          threshold_category = "bogus"
        ),
        class = "suppose_category"
      )
      w_ord <- inspect_defaults(
        fit_ord,
        scen,
        "x",
        c(x = "mg"),
        threshold_category = "mid"
      )
      expect_identical(world_outcome_type(w_ord), "ordinal")
      expect_identical(w_ord$categories, cats_ord)
      expect_null(w_ord$threshold)
      s_mid <- world_summary(w_ord, 5L, threshold_category = "mid")
      s_high <- world_summary(w_ord, 5L, threshold_category = "high")
      expect_gt(s_mid$expected_at_least[2], s_high$expected_at_least[2])
      expect_s3_class(plot_model_world(w_ord, scenario = 5L), "ggplot")

      # Validation rejects probabilities not summing to 1
      bad_sum <- unclass(w_ord)
      bad_sum$id <- bad_sum$type <- NULL
      bad_sum$expected[[1]][[1]] <- c(0.5, 0.5, 0.5)
      bad_sum <- seal(bad_sum, "suppose_model_world")
      expect_error(validate_model_world(bad_sum), class = "suppose_record")

      # Tamper detection on saved multi-category review summary
      rec <- record_model_implication(
        elicitation_record(claim("Ordinal check", "A")),
        w_ord,
        claim("Probability of at least mid rises with dose.", "A"),
        position = "qualify",
        reason = "Proportional odds assumption.",
        challenge = "Check category-specific slopes.",
        author = "A",
        reviewed = TRUE,
        scenario = 5L,
        threshold_category = "mid"
      )
      tampered <- rec
      r <- unclass(tampered$model_implications[[1]])
      r$id <- r$type <- NULL
      r$summary$future_at_least <- 0.99999
      tampered$model_implications[[1]] <- seal(r, "suppose_model_implication")
      expect_error(validate_record(tampered), class = "suppose_record")

      # Category ordering mismatch fails world_comparable()
      w_reordered <- unclass(w_ord)
      w_reordered$id <- w_reordered$type <- NULL
      w_reordered$categories <- rev(cats_ord)
      w_reordered <- seal(w_reordered, "suppose_model_world")
      expect_false(world_comparable(w_ord, w_reordered))
    }
  )

  # Categorical family with categorical varying predictor (discrete grouped bar plot!)
  cats_nom <- c("alpha", "beta", "gamma")
  d_nom <- data.frame(
    group = factor(rep(c("G1", "G2"), each = 6), levels = c("G1", "G2")),
    choice = factor(rep(cats_nom, 4), levels = cats_nom)
  )
  fit_nom <- make_mock_brmsfit(
    choice ~ group,
    data = d_nom,
    family = brms::categorical("logit")
  )
  with_mock_brms_preds(
    epred_fn = function(object, newdata, draw_ids, ...) {
      make_3d_epred(length(draw_ids), nrow(newdata), cats_nom)
    },
    predict_fn = function(object, newdata, draw_ids, ...) {
      matrix(
        rep(cats_nom, length.out = length(draw_ids) * nrow(newdata)),
        length(draw_ids),
        nrow(newdata)
      )
    },
    code = {
      expect_error(
        inspect_defaults(
          fit_nom,
          data.frame(group = c("G1", "G2")),
          "group",
          c(group = "arm"),
          target_category = "missing"
        ),
        class = "suppose_category"
      )
      w_nom <- inspect_defaults(
        fit_nom,
        data.frame(group = c("G1", "G2")),
        "group",
        c(group = "arm"),
        target_category = "beta"
      )
      expect_identical(world_outcome_type(w_nom), "categorical")
      expect_identical(world_varying_type(w_nom), "categorical")
      s_nom <- world_summary(w_nom, 1L, target_category = "beta")
      expect_identical(s_nom$target_category, "beta")
      p_nom <- plot_model_world(w_nom, scenario = 1L)
      expect_s3_class(p_nom, "ggplot")
      geom_classes <- vapply(
        p_nom$layers,
        function(l) class(l$geom)[1],
        character(1)
      )
      expect_true("GeomCol" %in% geom_classes)
      expect_false("GeomRibbon" %in% geom_classes)
    }
  )
})

test_that("the ordinal example keeps a review of another threshold category", {
  skip_if_not_installed("ggplot2")
  w <- suppose_model_example("ordinal")
  expect_identical(world_outcome_type(w), "ordinal")
  expect_identical(w$categories, c("poor", "fair", "good", "excellent"))
  expect_identical(w$threshold_category, "good")
  expect_equal(w$provenance$divergences, 0)
  expect_lt(w$provenance$max_rhat, 1.01)

  s_fair <- world_summary(w, 13L, threshold_category = "fair")
  s_good <- world_summary(w, 13L, threshold_category = "good")
  s_exc <- world_summary(w, 13L, threshold_category = "excellent")
  expect_gt(s_fair$expected_at_least[2], s_good$expected_at_least[2])
  expect_gt(s_good$expected_at_least[2], s_exc$expected_at_least[2])
  expect_s3_class(
    plot_model_world(w, scenario = 13L, threshold_category = "excellent"),
    "ggplot"
  )

  rec <- record_model_implication(
    elicitation_record(claim("Ordinal dose check", "A")),
    w,
    claim("High dose gives strong probability of good or better.", "A"),
    position = "qualify",
    reason = "Assumes proportional odds.",
    challenge = "Collect panel ratings at 9 mg.",
    author = "A",
    reviewed = TRUE,
    scenario = 19L,
    threshold_category = "excellent"
  )
  expect_identical(rec$model_implications[[1]]$threshold_category, "excellent")
  path <- withr::local_tempfile(fileext = ".json")
  write_record(rec, path)
  expect_equal(read_record(path), rec)

  inventory <- world_inventory(w)
  expect_identical(inventory$outcome_type, "ordinal")
  expect_identical(inventory$threshold_category, "good")

  skip_if_no_app()
  expect_match(
    world_panels(w)[["consequences"]],
    "P(Y &gt;= good)",
    fixed = TRUE
  )
  current <- shiny::reactiveVal(NULL)
  shiny::testServer(
    model_world_server,
    args = list(current = current, guard = function() NULL, model = w),
    {
      session$setInputs(
        model = w$id,
        mounted = 1,
        scenario = 8,
        threshold_category = "excellent",
        realization = 4,
        comparison = "none",
        claim = "Probability of excellent increases at 8 mg.",
        position = "qualify",
        reason = "Proportional odds may fail at high dose.",
        challenge = "Blind sensory test at 8 mg.",
        author = "D"
      )
      session$setInputs(reviewed = TRUE)
      session$setInputs(retain = 1)
      expect_length(current()$model_implications, 1)
      r <- current()$model_implications[[1]]
      expect_identical(r$threshold_category, "excellent")
      expect_null(r$threshold)
      expect_equal(r$realization, 4L)
    }
  )
})

test_that("category probabilities are the model's own, in category order", {
  skip_if_not_installed("brms")
  grades <- c("poor", "fair", "good")
  d <- data.frame(
    x = 1:9,
    y = factor(rep(grades, 3), levels = grades, ordered = TRUE)
  )
  fit <- brms_fit_with_draws(
    y ~ x,
    d,
    cbind(
      `b_Intercept[1]` = rep(-1, 1000),
      `b_Intercept[2]` = 1,
      b_x = 0.5,
      disc = 1,
      `Intercept[1]` = -1,
      `Intercept[2]` = 1
    ),
    family = brms::cumulative()
  )
  w <- inspect_defaults(
    fit,
    data.frame(x = 0:2),
    "x",
    c(x = "mg"),
    threshold_category = "fair",
    draws = 1000
  )
  below <- stats::plogis(c(-1, 1) - 0.5 * 2)
  expect_equal(
    w$expected[[1]][[3]],
    c(below[1], below[2] - below[1], 1 - below[2])
  )
  s <- world_summary(w, 3L)
  expect_equal(s$expected_at_least[2], 1 - below[1])
  expect_equal(s$future_at_least, 1 - below[1], tolerance = 0.1)
})
