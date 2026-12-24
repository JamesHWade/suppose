# printed forecasts and assessments explain the comparison

    Code
      f$record$forecasts[[1]]
    Message
      
      -- Frozen forecast --
      
      Migration at $5,000, for 40 from: Accounts on the legacy plan
      Frozen 2026-06-01T00:00:00Z. Deadline 2026-08-01T00:00:00Z.
      Based on the belief <id>.
      90.0% prediction interval: 3 to 14 events, median 7.
      Chance of at least 8, the fewest that reach 20.0%: 0.481.
      Results will come from June orders.
    Code
      modeled$forecasts[[1]]
    Message
      
      -- Frozen forecast --
      
      10% discount, for 40 from: Accounts on the legacy plan
      Frozen 2026-06-01T00:00:00Z. Deadline 2026-08-01T00:00:00Z.
      Based on the model Cohort conversion: a binomial rate world, at discount = 15,
      eligible = 150.
      90.0% prediction interval: 11 to 21 events, median 16.
      Chance of at least 8, the fewest that reach 20.0%: 0.998.
      Results will come from June orders.
    Code
      last_assessment(assess_june(f, june_orders()))
    Message
      
      -- Forecast assessment --
      
      Complete: 9 of 40.
      Inside the prediction interval. The threshold was reached.
      This compares one cohort with the frozen forecast. It does not show whether the
      claim is true.
    Code
      last_assessment(assess_june(f, said, june_orders(june_totals(6, 37))))
    Message
      
      -- Forecast assessment --
      
      Incomplete: 6 of 37 known outcomes, 3 not known.
      Worst case 6 events (15.0%), best case 9 (22.5%).
      Inside the prediction interval. The unknown outcomes decide whether the
      threshold is reached.
      Left out <id>: It holds what people said, not what they did.
      Unknown outcomes are not counted as 0 or 1. The bounds hold whatever they turn
      out to be.
    Code
      last_assessment(assess_june(f, june_orders(june_totals(12, offer = "Migration at $4,000"))))
    Message
      
      -- Forecast assessment --
      
      Not the cohort that was forecast: 12 of 40.
      offer: forecast for Migration at $5,000; results say Migration at $4,000.
      These results are not about the cohort that was forecast. They neither support
      nor contradict the forecast.
    Code
      assess_june(f, june_orders())
    Message
      
      -- adoption --
      
      Revision 1 (draft): Initial claim
      
      -- Attached cohort results 
      Revision 1: 1 cohort from June orders; 0 not known yet; behavioral observation,
      use assessment, exposure unseen.
      
      -- Results about a rate 
      Revision 1 (belief): What we expect
      
      -- Forecasts 
      Revision 1: Migration at $5,000, 40 from June orders; deadline
      2026-08-01T00:00:00Z.
      2026-08-02T00:00:00Z: Complete: 9 of 40
      
      -- Current interpretation 
      At least 20% of eligible accounts will buy the migration service.
      Target: Share of eligible accounts that buy within 60 days
      Scope: Accounts on the legacy plan, offered the service at $5,000

