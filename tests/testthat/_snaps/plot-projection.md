# the loss plot marks the suggested size by the rule behind it

    Code
      writeLines(strwrap(ggplot2::get_alt_text(plot), 80))
    Output
      How much is lost with fewer predictors? Points left of the dashed line predict
      worse than the reference model. Bars show one standard error each way. Size 0,
      no predictors: -30.0, standard error 6.0. Size 1, adds heat: -4.0, standard
      error 2.0. Size 2, adds flow: 0.5, standard error 1.0; suggested by projpred.
      Size 3, adds probe: 0.0, standard error 0.0; the reference model. heat and
      probe move together (correlation 0.99), so either may stand in for the other.
      Selecting a predictor does not show that it is a cause.

# the ranking plot shows where each fold found each term

    Code
      writeLines(strwrap(ggplot2::get_alt_text(plot), 80))
    Output
      Do the folds find the predictors in the same order? Share of folds. heat:
      position 1 in 100%. flow: position 2 in >99%. probe: position 2 in <1%,
      position 3 in 90%. heat and probe move together (correlation 0.99), so either
      may stand in for the other. Selecting a predictor does not show that it is a
      cause.

