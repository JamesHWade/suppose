# printed beliefs, predictions and scenarios say what they mean

    Code
      first
    Message
      
      -- Judgment about a rate --
      
      Migration at $5,000
      Product lead: My 90% interval.
    Code
      one
    Message
      
      -- Proposed belief about a rate --
      
      Migration at $5,000: 18.6%, central 90% interval 10.0% to 30.0%. Beta(7.72,
      32.7), worth about 40 earlier outcomes.
      Largest mismatch with the stated rates: 0.0 percentage points. Within
      tolerance: TRUE.
      Matching a judgment is not evidence that it is right.
    Code
      predict_rate(one, 120)
    Message
      
      -- What the belief implies --
      
      Underlying rate: 18.6%, central 90% interval 10.0% to 30.0%. Chance it is at
      least 20.0%: 0.412.
      In a cohort of 120: 10 to 38 events, median 22. Chance of at least 24, the
      fewest that reach 20.0%: 0.441.
      74.8% of the variance in the cohort's rate comes from not knowing the
      underlying rate; the rest is chance.
    Code
      predict_rate(rate_prior(adoption_claim(), list(first, second)), 120)
    Message
      
      -- What the belief implies --
      
      -- Migration at $5,000 
      Underlying rate: 18.6%, central 90% interval 10.0% to 30.0%. Chance it is at
      least 20.0%: 0.412.
      In a cohort of 120: 10 to 38 events, median 22. Chance of at least 24, the
      fewest that reach 20.0%: 0.441.
      74.8% of the variance in the cohort's rate comes from not knowing the
      underlying rate; the rest is chance.
      
      -- Migration at $3,500 
      Underlying rate: 26.2%, central 90% interval 15.0% to 40.0%. Chance it is at
      least 20.0%: 0.803.
      In a cohort of 120: 16 to 50 events, median 31. Chance of at least 24, the
      fewest that reach 20.0%: 0.786.
      78.6% of the variance in the cohort's rate comes from not knowing the
      underlying rate; the rest is chance.
      
      -- Migration at $3,500, compared with Migration at $5,000 
      Difference in rates: 7.5 percentage points, central 90% interval -8.3 to 23.8.
      Relative lift: 40.5%, central 90% interval -32.3% to 197.5%.
      Chance of a higher underlying rate: 0.781. Chance of a higher rate in these
      cohorts: 0.739.
    Code
      rate_scenario(one, "Higher price", cohort_size = 120, conditions = c(price = "$6,500"),
      assumed_rate = 0.12)
    Message
      
      -- Scenario: Higher price --
      
      Migration at $5,000
      price: $6,500
      Assumed rate: 12.0%.
      In a cohort of 120: 9 to 20 events, median 14. Chance of at least 24, the
      fewest that reach 20.0%: 0.008.
      A scenario, not a forecast: it has no probability, no deadline and no
      commitment.
      The rate is assumed, so only chance variation between cohorts remains.

