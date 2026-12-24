# a comparison reads as text

    Code
      print(p)
    Message
      
      -- Smaller versions of Mock world --
      
      Reference model: `yield ~ heat + flow + probe` (gaussian), 40 observations.
      Scores leave out one observation at a time, and the search was repeated each
      time.
       size        adds elpd_diff  se cost     found_by
          0 (Intercept)     -30.0 6.0    0             
          1        heat      -4.0 2.0  120 70% of folds
          2        flow       0.5 1.0  125 80% of folds
          3       probe       0.0 0.0  133             
      Size 3 has every term, so it is the reference model itself.
      Cost is counted in USD, once for each predictor.
      projpred suggests size 2: heat, flow. That is a rule of thumb, not a decision.
      heat and probe move together (correlation 0.99).
      Predictors in a pair can stand in for each other in these data. Selecting one
      does not show that it is the cause.
      Check: R-hat reaches 1.030 for the reference model, so its chains may not
      agree.
      Check: Effective sample size could not be read for the reference model.
      Check: 1 divergent transition for the reference model.
      Check: Leave-one-out is unreliable for 2 of 40 observations (Pareto k above
      0.50). K-fold validation does not rely on it.

# the way to validate has to be chosen, and has to be complete

    Code
      compare_submodels(fit, world)
    Condition
      Error in `compare_submodels()`:
      ! Choose a `validation_scheme`; there is no default.
      i "loo" leaves out one observation at a time. "kfold" leaves out whole groups, blocks of time, or folds you choose.
    Code
      compare_submodels(fit, world, "varsel")
    Condition
      Error in `compare_submodels()`:
      ! Choose a `validation_scheme`; there is no default.
      i "loo" leaves out one observation at a time. "kfold" leaves out whole groups, blocks of time, or folds you choose.
    Code
      compare_submodels(fit, world, "loo", folds = rep(1:2, 20), group = "heat")
    Condition
      Error in `compare_submodels()`:
      ! `folds` and `group` apply only to `validation_scheme = "kfold"`.
    Code
      compare_submodels(fit, world, "loo", loo_perturb_alpha = 0)
    Condition
      Error in `compare_submodels()`:
      ! `loo_perturb_alpha` must be one number above zero.
    Code
      compare_submodels(fit, world, "kfold")
    Condition
      Error in `compare_submodels()`:
      ! "kfold" needs exactly one of `group`, `time` or `folds`, to say which observations stay together.
      i For random folds, supply `folds = sample(rep_len(1:5, 40))`.
    Code
      compare_submodels(fit, world, "kfold", time = 1:40, folds = 1:40)
    Condition
      Error in `compare_submodels()`:
      ! "kfold" needs exactly one of `group`, `time` or `folds`, to say which observations stay together.
      i For random folds, supply `folds = sample(rep_len(1:5, 40))`.
    Code
      compare_submodels(fit, world, "kfold", time = 1:40, loo_perturb_alpha = 5)
    Condition
      Error in `compare_submodels()`:
      ! `loo_perturb_alpha` applies only to `validation_scheme = "loo"`.
    Code
      compare_submodels(fit, world, "kfold", group = "site")
    Condition
      Error in `compare_submodels()`:
      ! `group` needs one value for each of the 40 rows of the fitting data, with none missing.
      i Or name one of its columns: "yield", "heat", "flow", and "probe". A fit keeps only the columns its formula uses.
    Code
      compare_submodels(fit, world, "kfold", time = rep("may", 40))
    Condition
      Error in `compare_submodels()`:
      ! `time` must hold finite numbers, such as days since the start.
    Code
      compare_submodels(fit, world, "kfold", folds = rep(1, 40))
    Condition
      Error in `compare_submodels()`:
      ! `folds` must have at least two different values.

# a category seen in one fold only is caught before any refit

    Code
      compare_submodels(fit, world, "kfold", group = "site")
    Condition
      Error in `compare_submodels()`:
      ! "site" has levels found in only one fold: "a", "b", "c", and "d".
      x Their effects cannot be learned when that fold is left out.
      i Choose folds that share every level, or model "site" as a group-level term.

# splitting a known group needs a reason

    Code
      compare_submodels(fit, world, "loo")
    Condition
      Error in `compare_submodels()`:
      ! Leave-one-out leaves out only part of a "site" group, so the scores would describe new observations of known groups.
      i To test predictions for a new group, use `validation_scheme = "kfold"` and `group`.
      i If known groups are what you will predict, say so in `known_groups_reason`.
    Code
      compare_submodels(fit, world, "kfold", folds = rep(1:2, each = 20))
    Condition
      Error in `compare_submodels()`:
      ! These folds leave out only part of a "site" group, so the scores would describe new observations of known groups.
      i To test predictions for a new group, use `validation_scheme = "kfold"` and `group`.
      i If known groups are what you will predict, say so in `known_groups_reason`.

---

    Code
      compare_submodels(fit, world, "kfold", group = "site", known_groups_reason = "Same sites.")
    Condition
      Error in `compare_submodels()`:
      ! `known_groups_reason` does not apply: no group in this model is split by the validation.

# each predictor is paid for once, and an offset always

    Code
      compare_submodels(fit, world, "loo", predictor_costs = c(heat = 1))
    Condition
      Error in `compare_submodels()`:
      ! Say what `predictor_costs` are counted in with `cost_units`.
    Code
      compare_submodels(fit, world, "loo", cost_units = "USD")
    Condition
      Error in `compare_submodels()`:
      ! `cost_units` needs `predictor_costs`.
    Code
      compare_submodels(fit, world, "loo", predictor_costs = c(heat = 1, humidity = 2),
      cost_units = "USD")
    Condition
      Error in `compare_submodels()`:
      ! `predictor_costs` must name every predictor in the model once.
      x Missing: "flow" and "probe". Use 0 if one is free.
      x Not in the model: "humidity".
    Code
      compare_submodels(fit, world, "loo", predictor_costs = c(heat = 1, flow = -2,
        probe = 0), cost_units = "USD")
    Condition
      Error in `compare_submodels()`:
      ! `predictor_costs` must be named numbers, each zero or more.

# only the fit a snapshot describes can be compared under it

    Code
      compare_submodels(yield_fit(shift = 1), world, "loo")
    Condition
      Error in `compare_submodels()`:
      ! This fit is not the one `world` describes.
      i Their fingerprints differ. Use the original fit, or call `inspect_model()` on this one.
    Code
      compare_submodels(fit, unclass(world)["id"], "loo")
    Condition
      Error in `check_seal()`:
      ! Expected a valid <suppose_model_world> record.

# every family says how it was projected, and is scored on the outcome

    Code
      limits
    Output
      $gaussian
      character(0)
      
      $lognormal
      [1] "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
      
      $student
      [1] "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
      [2] "Submodels keep the reference model's nu instead of finding their own."                                                                                     
      
      $gamma
      [1] "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
      [2] "Submodels keep the reference model's shape instead of finding their own."                                                                                  
      
      $beta
      [1] "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
      [2] "Submodels keep the reference model's phi instead of finding their own."                                                                                    
      
      $poisson
      character(0)
      
      $negbinomial
      [1] "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
      [2] "Submodels keep the reference model's shape instead of finding their own."                                                                                  
      
      $bernoulli
      character(0)
      
      $binomial
      [1] "One observation is one row with all of its trials, so a whole row is left out at a time."
      
      $cumulative
      [1] "The search worked on the scale of the linear predictor, which approximates a search on the outcome's own scale. The scores are on the outcome's own scale."
      [2] "Submodels keep the reference model's category thresholds instead of finding their own."                                                                    
      
      $categorical
      [1] "A term enters a submodel for every outcome category at once."
      

# an outcome category must be known to every fold

    Code
      compare_submodels(fit, family_world(fit), "kfold", folds = rep(1:2, 20))
    Condition
      Error in `compare_submodels()`:
      ! "grade" has levels found in only one fold: "high", "low", and "mid".
      x A model fitted without that fold would not know they can happen.
      i Choose folds that share every level.

# models projpred cannot reduce are refused by name

    Code
      for (model in models) {
        tryCatch(compare_submodels(model, world, "loo"), suppose_unsupported = function(
          e) cat(conditionMessage(e), "\n\n"))
      }
    Output
      Submodels of a censored "binomial" model cannot be compared. 
      
      projpred cannot project a model with `trunc()`. 
      
      projpred cannot project a "categorical" model with `offset()`. 
      
      Submodels of a "gaussian" model need the "identity" link, not "log". 
      
      projpred cannot project a model with correlation terms such as `ar()`.
      i If a model without them passes your checks, use it as the reference, with `validation_scheme = "kfold"` and `time`. 
      
      projpred cannot project a nonlinear formula. 
      
      projpred cannot project a model with its own formula for "sigma". 
      
      This adapter requires an MCMC sampling fit (`algorithm = "sampling"`), not "meanfield". 
      
      Custom Stan code (`stanvars`) requires a separate prediction contract. 
      
      Models requiring external `data2` matrices (such as spatial car/sar models) are not supported. 
      

# projpred's warnings are kept, and its failures retain nothing

    Code
      compare_submodels(fit, world, "loo")
    Condition
      Error in `compare_submodels()`:
      ! projpred could not compare submodels of this model; nothing was retained.
      Caused by error in `during_search()`:
      ! singular fit

# a record keeps a comparison with its model, and nothing else changes

    Code
      record_projection(x, p)
    Condition
      Error in `record_projection()`:
      ! The record does not hold the reference model of this comparison. Add its snapshot with `record_model_world()` first.

