# Inspect external decisions alongside a reviewed design

Suppose keeps the question, claim revision, model, preferences, reviewed design
and assessment. A scientist can inspect a planner's decision alongside that
review. Only the planner can accept an action into its campaign, reserve resources
or decide to stop. The measurement service owns the actual attempt, analytical
assessment, uncertainty and versioned evidence.

Use data-only records as in [ADR-0001](0001-portable-model-world-snapshots.md)
and explicit review as in [ADR-0002](0002-sandboxed-console-and-staged-artifact-handoff.md).
Local design and review continue to work when no planner is available. A saved
choice confers no authority to run an experiment.

## What crosses the boundary

| Stage | Retain | Check before use |
| --- | --- | --- |
| Reviewed intent | Record and basis IDs, claim ID and revision from the linked regression, fit ID, model, target contrast, conditions and units, feasible options, repeat budget, preference, cost, reviewer, reason and chosen option | Resolve the original regression. Keep all tied recommendations alongside the one reviewed choice. A changed basis needs another review. |
| Planner reply | Planner and campaign identity, campaign and intent revisions, action ID, decision ID and revision, policy, alternatives, choice, reason, remaining resources and ordered inputs | Match the independently retained scope and decision digest. Treat missing capability or access as unavailable. Keep zero resources distinct from unknown resources. |
| Evidence item | Origin, contract, snapshot ID and digest, canonical members, attempt revision, experiment and attempt input digests, observation and assessment digests | Resolve the original snapshot and any later correction separately. Keep planner input order distinct from canonical member order. Compare intended with actual conditions. |
| Assessment | Evidence role and limitations, applicable claim and model revisions, assessment rule and human review | Only eligible measured outcomes can enter the measurement import path. A simulation run remains evidence about a simulator. |

The version 2 example carries an intent revision and input references. It does
not carry the full reviewed question, the linked Suppose model or a signed
authorization. Keep that context on the inquiry side. The association in the
example is synthetic. Proving that a planner received a particular reviewed
intent still requires a receipt for that intent.

## Capability decisions

| Capability | Available evidence | Remaining work |
| --- | --- | --- |
| Inspect current state | The [public BO-MCP](https://github.com/AccelerationConsortium/bo-mcp) REST adapter in [measure-service #186](https://github.com/JamesHWade/measure-service/pull/186) reads configuration, suggestions, results and reported uncertainty. HTTP tests use fixtures. | Check access as two different principals. Do not infer historical evidence from current parameter values or iteration. |
| Recover a decision | A read-only planner fixture and the installed measurement service reopen the two snapshots after restart. The R check below inspects a saved report. | Require an independently authorized historical read and receipt. A second planner can supply the same scoped reply through its own reader. If it lacks history, show that limit. |
| Draft | A local reviewed design supplies candidate settings, reasons and constraints. | Negotiate support for the actual action, units, observation model, eligibility and costs. Preserve an explicit stop reason when no option is worthwhile. |
| Commit and deliver | Neither operation is enabled by the review. | Require separate confirmation and permissions, expected revisions, retry keys and receipts. Settle one charge per accepted action. Keep delivery and recovery in [measure-service #7](https://github.com/JamesHWade/measure-service/issues/7). |

Evaluate the optional upstream engine on its moving `main` branch. Record
observed versions, source digest and revision when available. Leave an unknown
revision unset. A locally scored candidate supplies no evidence of a persistent
remote campaign.

## Reproduce the two checks

Run the [R probe](../../dev/verify-planner-inspection.R) from the Suppose checkout.
The argument is a local checkout containing the [saved service report](https://github.com/JamesHWade/measure-service/blob/b491a59992c6ad70e043846bf2cdc6c15f430903/docs/reference-data/decision-history.json)
and [coating reference](https://github.com/JamesHWade/measure-service/blob/b491a59992c6ad70e043846bf2cdc6c15f430903/examples/coating_decision.json).
These are development fixtures. No Python service, network connection or
planner account is needed for this check.

```sh
Rscript --vanilla dev/verify-planner-inspection.R ../measure-service
```

**Chromatography.** The [synthetic review and receipt](../../dev/planner-review.json)
select one response. Its file digest identifies those exact example bytes.
Fresh runs generate different IDs. The R probe checks the retained identifiers
and digests and rejects a mismatched scope. It cannot authenticate a server
or independently reconstruct the original measurements from the summary.

The intent was 8 min and the simulator ran 9 min. B's resolution of 1.6
exceeded the 1.5 minimum. C had no assignment, so acceptance was unknown and
the decision requested review with 12 min remaining. Reprocessing changed B
to zero. The corrected observation fails the criterion on the same attempt.
It cannot replace the evidence used in the original decision.

**Coating strength.** Independently, the [local design example](../../vignettes/research-design.Rmd)
compares 160 °C with 140 °C after 60 minutes. The probe checks all 16 gross
benefits, subtracts the cost of each alternative once and compares the four
recommendations. At a penalty of 7 MPa for the hotter protocol, the benefit of
six preparations is about 0.00027 MPa equivalent, below the 0.01 cost. At
8 MPa the choice is close enough that information is worth about 0.131 MPa
equivalent. Either six-preparation option uses the entire budget. Reopening
the review preserves the tie and the single choice of `low-6`.

## Considered Options

- **Make a planner mandatory.** Local design and record review would depend on
  a service account and external availability.
- **Rebuild the campaign in Suppose.** Two systems could disagree about pending
  actions, available resources or the evidence used at decision time.
- **Automatically import every result.** This would admit simulated values as
  physical measurements and bypass review of provenance and evidence role.

## Consequences

The probe changes no package API or accepted record schema. The existing
record retains the reviewed design. A future adapter needs an explicit link
between that review and a planner receipt, with an independent positive check
for measured-table import. Keep record changes and dispatch in
[#23](https://github.com/JamesHWade/suppose/issues/23) and the broader decision
case in [#22](https://github.com/JamesHWade/suppose/issues/22).
