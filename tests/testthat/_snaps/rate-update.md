# printed updates and records explain what changed

    Code
      update_rate(prior, cohort_import(), independent = TRUE)
    Message
      
      -- Updated belief about a rate --
      
      Migration at $5,000: 23 of 115 moved the rate from 18.6% to 19.6%, central 90%
      interval 14.8% to 25.2%. The chance it is at least 20.0% went from 0.412 to
      0.456.
    Code
      update_rate(prior, cohort_import(cohort_rows(c(20, 80, NA), c(100, 100, 12))),
      independent = TRUE)
    Message
      
      -- Updated belief about a rate --
      
      Migration at $5,000: 100 of 200 moved the rate from 18.6% to 44.8%, central 90%
      interval 39.6% to 50.1%. The chance it is at least 20.0% went from 0.412 to
      more than 0.999.
      The results are surprising under the original belief (tail area 0.00017). Look
      again at both before relying on the update.
      The cohorts differ by more than chance (tail area 2.2e-17), so one shared rate
      may be too certain.
      12 outcomes are not known yet and left out. That is safe only if they would
      turn out like the rest.
    Code
      adoption_record()
    Message
      
      -- adoption --
      
      Revision 1 (draft): Initial claim
      
      -- Attached cohort results 
      Revision 1: 4 people or accounts from Customer interviews; 1 not known yet;
      interview or survey, use exploration, exposure prior.
      Revision 1: 2 cohorts from Orders export; 0 not known yet; behavioral
      observation, use update, exposure unseen.
      
      -- Results about a rate 
      Revision 1 (belief): What we expect
      Revision 1 (update): After two cohorts
      Revision 1 (scenario): Would a higher price still work?
      
      -- Current interpretation 
      At least 20% of eligible accounts will buy the migration service.
      Target: Share of eligible accounts that buy within 60 days
      Scope: Accounts on the legacy plan, offered the service at $5,000

