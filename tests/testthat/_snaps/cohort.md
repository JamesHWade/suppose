# printed results say whether people did it or said it

    Code
      cohort_import(cohort_rows(events = c(14, NA), trials = c(60, 55)))
    Message
      
      -- Cohort results --
      
      2 cohorts from Orders export. What people did.
      Migration at $5,000: 14 of 60; 55 not known yet.
      Use: update. Prior exposure: unseen.
    Code
      cohort_import(unit_rows(c(1, 1, 0)), evidence_kind = "interview_or_survey",
      role = "exploration", exposure = "prior", source = "Customer interviews")
    Message
      
      -- Cohort results --
      
      3 people or accounts from Customer interviews. What people said, not what they
      did.
      Migration at $5,000: 2 of 3.
      Use: exploration. Prior exposure: prior.

