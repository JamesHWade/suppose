# each possible decision says what it gives up and what it leaves open

    Code
      for (option in options) {
        writeLines(c(option$label, projection_option_lines(p, option), ""))
      }
    Output
      Keep the reference model
      Nothing changes: every predictor stays.
      Measuring them all costs 47 USD for each run.
      It uses both oven and probe, which move together (correlation 0.98). One of them may be enough.
      
      Use size 0: no predictors
      Its expected log predictive density is 15.2 below that of the reference model (standard error 7.0).
      Measuring its predictors costs 0 instead of 47 USD for each run.
      
      Use size 1: oven
      Its expected log predictive density is 11.4 below that of the reference model (standard error 4.3).
      Measuring its predictors costs 40 instead of 47 USD for each run.
      It uses oven but not probe. They move together (correlation 0.98), so these data cannot show which one matters. probe costs 2 instead of 40 USD for each run.
      
      Use size 2: oven, (1 | site)
      Its expected log predictive density is 2.7 above that of the reference model (standard error 2.2).
      Measuring its predictors costs 40 instead of 47 USD for each run.
      It uses oven but not probe. They move together (correlation 0.98), so these data cannot show which one matters. probe costs 2 instead of 40 USD for each run.
      
      Use size 3: oven, (1 | site), flow
      Its expected log predictive density is 0.6 above that of the reference model (standard error 1.6).
      Measuring its predictors costs 45 instead of 47 USD for each run.
      It uses oven but not probe. They move together (correlation 0.98), so these data cannot show which one matters. probe costs 2 instead of 40 USD for each run.
      
      Use probe, (1 | site), which the comparison did not score
      The comparison did not score these terms together, so it cannot say what they lose.
      Measuring its predictors costs 2 instead of 47 USD for each run.
      It uses probe but not oven. They move together (correlation 0.98), so these data cannot show which one matters.
      
    Code
      writeLines(projection_diagnostic_lines(p))
    Output
      Reference model: largest R-hat 1.002, smallest effective sample size 756, divergent transitions 0.
      Models refitted for the folds: largest R-hat 1.006, smallest effective sample size 759, divergent transitions 0.

# a comparison without costs or fold refits reads well too

    Code
      writeLines(projection_diagnostic_lines(p))
    Output
      Reference model: largest R-hat 1.200, smallest effective sample size 40, divergent transitions 7.
      Leave-one-out: Pareto k is above 0.50 for 3 of 40 observations.
    Code
      writeLines(projection_suggestion_text(p))
    Output
      projpred suggests no size.
    Code
      writeLines(projection_option_lines(p, projection_options(x, p)$size_1))
    Output
      Its expected log predictive density is 4.0 below that of the reference model (standard error 2.0).
      It uses heat but not probe. They move together (correlation 0.99), so these data cannot show which one matters.

