# Should I split the six preparations?

Open **Record → Plan the next measurement → Compare complete batches** on a retained synthetic coating decision. To create one, open the regression example with seed 1, try the synthetic coating decision, set the required advantage to 8 MPa and retain a choice. The batch panel replays the latest compatible original review. Its six preparations are a historical budget. Review the model, treatment of repeated readings and remaining resources separately before planning today.

At 7 MPa, stop. At 8 MPa, six at 140 °C and six at 160 °C tie. Add a batch with three preparations at each setting, all cured for 60 minutes. With a total cost of 0.01000 per alternative, the split leads at +0.12827 MPa equivalent. At a split cost of 0.02000 its value drops to +0.11827, below either single-temperature batch at +0.12070. Setting its cost to 0.0175 illustrates a ranking the default simulation cannot resolve.

## What the scores mean

The value is the expected reduction in regret from choosing the wrong cure, less the total cost of a batch. Stopping has incremental value zero. The alternatives compete for the same six preparations. A repeat instrument reading does not count as an independent preparation.

For a matrix of setting rows X, model scale V and contrast c, the conditional covariance of the setting means, divided by the noise variance, is X V X′ plus the diagonal of reciprocal preparation counts. Conditioning on both settings at once accounts for shared uncertainty. Adding the separate benefits would incorrectly favor the split even after the setup charge.

Under linear loss the exact score integrates the distribution of the updated contrast mean. Squared loss penalizes a missed advantage by its square. In both cases posterior symmetry means the best action changes when the expected advantage crosses the threshold. Quadratic costs must be supplied separately in squared MPa equivalents.

The simulations reuse the same posterior draws and potential preparation readings across alternatives. For linear loss the per-case improvement integrates out the true advantage conditional on each batch. For squared loss it compares realized regret before and after observing each batch. Equivalent designs share a pooled estimate. The error for a lead is the standard deviation of paired differences divided by the square root of the number of cases. The 1.96 standard error rule is a pointwise precision check. It does not quantify uncertainty about a future lab result or guarantee the entire ranking.

Saving appends a batch review to a schema 21 record. It preserves the recommendation, alternatives, individual choice and reason. It neither updates the model nor sends a request to a planner.

## Repeat the browser check

Use a directory containing the evidence walkthrough's exported record, receipt, scope and review. From the package root with Chrome and Playwright available, run

```sh
node dev/verify-decision-history.cjs
node dev/verify-batches.cjs "$case_dir/browser/attached.json" "$output"
Rscript --vanilla dev/verify-batches.R "$case_dir" "$output"
```

The browser verifies the empty state, edits, eligibility, near tie, nonlinear comparison, cancellation and fresh review. It saves an override, a stop and a recommended choice, then restarts. The separate R process verifies the decisions and checks the earlier record and receipt. Run the numerical references and invalidation tests with `testthat::test_local(filter = "batch-comparison")`.
