# a submodel is a snapshot that stands beside its reference

    Code
      writeLines(c(reduced$title, reduced$formula, reduced$priors))
    Output
      Mock world, using only heat + flow
      yield ~ heat + flow
      A submodel has no priors of its own. The reference model's snapshot lists the priors behind it.
    Code
      writeLines(reduced$structure)
    Output
      Submodel formula: yield ~ heat + flow
      A projection of a larger model (yield ~ heat + flow + probe) onto fewer terms. It was fitted to that model's predictions, not to the data.
      Likelihood: gaussian ; link: identity
      Predictions condition on the supplied inputs; predictor frequencies are not modeled.
      Each simulated experiment uses one shared parameter draw and conditionally independent outcomes at the supplied rows.
      The Gaussian likelihood permits negative outcomes. It uses a common residual SD across these scenarios.
    Code
      writeLines(reduced$limitations)
    Output
      No causal identification is inferred.
      No external-model refitting, sensitivity reweighting or automatic experiment design.
      This snapshot contains a finite scenario grid and posterior draw subset; probabilities have Monte Carlo error.
      A submodel imitates the reference model, so it inherits that model's mistakes.
      The scenarios' values of probe play no part. The remaining terms stand in for what was left out, as they moved together in the fitting data.
      What the left-out terms explained counts as unexplained variation here.
    Code
      writeLines(reduced$provenance$diagnostics)
    Output
      R-hat, effective sample size and divergences are those of the reference model. They do not say how closely the submodel imitates it.

# someone chooses the submodel, from what was compared

    Code
      project_submodel(fit, world, comparison)
    Condition
      Error in `project_submodel()`:
      ! Choose a submodel with `size` or with `terms`.
      i The comparison suggests size 1. That is a rule of thumb, not a decision.
    Code
      project_submodel(fit, world, comparison, size = 1, terms = "heat")
    Condition
      Error in `project_submodel()`:
      ! Choose a submodel with `size` or with `terms`.
      i The comparison suggests size 1. That is a rule of thumb, not a decision.
    Code
      project_submodel(fit, world, comparison, size = 4)
    Condition
      Error in `check_number()`:
      ! `size` must be one finite number between 0 and 3.
    Code
      project_submodel(fit, world, comparison, size = 3)
    Condition
      Error in `project_submodel()`:
      ! With every term, this is the reference model itself. Use `world`.
    Code
      project_submodel(fit, world, comparison, terms = c("probe", "heat", "flow"))
    Condition
      Error in `project_submodel()`:
      ! With every term, this is the reference model itself. Use `world`.
    Code
      project_submodel(fit, world, comparison, terms = "humidity")
    Condition
      Error in `project_submodel()`:
      ! The comparison did not look at "humidity".
      i It looked at "heat", "flow", and "probe".
    Code
      project_submodel(fit, world, comparison, terms = c("heat", "heat"))
    Condition
      Error in `project_submodel()`:
      ! `terms` must name different terms.
    Code
      project_submodel(fit, world, comparison, size = 1, draws = 101)
    Condition
      Error in `project_submodel()`:
      ! The model has fewer posterior draws than `draws`.

# a group-level term follows the snapshot's prediction level

    Code
      project_submodel(fit, worlds[[scope]], comparison, size = 2)
    Condition
      Error in `project_submodel()`:
      ! projpred cannot average a submodel over "site", as `world` does.
      i Make `world` with `group_scope = "new_group"`, or leave the term out.

---

    Code
      said
    Output
      $new_group
      [1] "This submodel has no effect of site. Its expected outcomes leave out how much that differs, so they look more certain than the reference model's. Compare simulated outcomes instead."
      
      $`new_group kept`
      [1] "Prediction level (group_scope): site = new_group. Each simulated experiment draws one effect for each new group."
      
      $observed_group
      [1] "This submodel has no effect of site, so it predicts the same for every one."
      
      $`observed_group kept`
      [1] "Prediction level (group_scope): site = observed_group."
      
      $population_mean
      character(0)
      

# an offset stays in the formula, and other parameters stay as they were

    Code
      said(stats::poisson())
    Output
      count ~ flow + offset(log(days))
      A submodel imitates the reference model, so it inherits that model's mistakes.
      heat is not in this submodel, so its predictions do not change with it.
      A Poisson or binomial submodel cannot show the variation that left-out terms explained, so real outcomes may vary more than these.
    Code
      said(brms::negbinomial(), list(shape = 5))
    Output
      count ~ flow + offset(log(days))
      A submodel imitates the reference model, so it inherits that model's mistakes.
      heat is not in this submodel, so its predictions do not change with it.
      What the left-out terms explained counts as unexplained variation here.
      The submodel keeps the reference model's shape instead of finding its own.
      The submodel was found on the scale of the linear predictor, which approximates finding it on the outcome's own scale.

