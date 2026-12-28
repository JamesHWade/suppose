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
example is synthetic. The review receipt below answers which question a
planner received. Linking that question to an accepted action and its
evidence needs a separate decision record.

## Bind the review to one destination

Keep two identifiers. The local review ID covers the sealed choice, including
the original design, reviewer, reason and time. The request digest covers
the exact UTF-8 bytes of a `reviewed-design/1` message. It includes the review
ID, the destination campaign UUID, specification digest and starting intent
version. The same review sent to another campaign has a different digest.
Keep the trusted planner address separately. Never route a request using
an address supplied in a reply.

Use [the coating workflow](../../vignettes/research-design.Rmd) to prepare
the message. A choice of `none` yields no message. A newer review or changed
basis requires a fresh review. The planner must check the settings and units
it supports and show the choice to an owner before committing a link. Keep
the request bytes and the returned `reviewed-design-receipt/2` with the
original record. It names the operation `link_review`, both IDs, the request
digest, the specification, the campaign and intent versions at approval
and the receipt ID. The authorized reader checks that proposal by ID. A
later change to the goal cannot rewrite the receipt. For legacy version 1
receipts only, the intent must be the successor of the reviewed version.

The host may supply a session-specific destination to `suppose_app()`.
Previewing reads the current goal at the trusted address. Before submission
the workbench shows the exact material that will become visible to all
campaign members. A contributor can share a draft. Only an owner can link
it. A link changes no success criteria and never schedules a run.

A fresh read of the original review ID and intent version can recover the
same proposal after a lost reply. A failed or forbidden read leaves the
outcome unknown. Use the original scope with the standalone receipt reader
after the campaign goal or local review changes.

[The R client check](../../dev/verify-review-receipt.R) has two modes.
In a fresh directory, supply `scope.json` with `campaign_id`, `spec_sha256`
and `base_intent_version`. Run `prepare` to create a synthetic record and
the request. After a separate owner approval, put the matched history
receipt in `receipt.json` and run `inspect` in a new process.

```sh
Rscript --vanilla dev/verify-review-receipt.R prepare "$review_dir"
Rscript --vanilla dev/verify-review-receipt.R inspect "$review_dir"
```

The client checks consistency. Authentication, membership and approval
belong to the planner. The link grants no authority to reserve a resource,
dispatch, or count a result as consumed.

## Capability decisions

| Capability | Available evidence | Remaining work |
| --- | --- | --- |
| Inspect current state | The [public BO-MCP](https://github.com/AccelerationConsortium/bo-mcp) REST adapter in [measure-service #186](https://github.com/JamesHWade/measure-service/pull/186) reads configuration, suggestions, results and reported uncertainty. Two local users exercised these routes across restart. | Check the deployed identity boundary. Current settings and iteration cannot identify historical evidence. |
| Link a review | A second planner accepted the synthetic coating review through its existing owner approval. Two restarted applications returned the same receipt to the measurement client, denied a nonmember and preserved the budget. R checked the saved record in a fresh process. | The link conveys one choice and the alternatives. A batch needs a joint score. |
| Recover a decision | A read-only planner fixture and the installed measurement service reopen the two snapshots after restart. The R check below inspects a saved report. | Require an independently authorized historical read and receipt. A second planner can supply the same scoped reply through its own reader. If it lacks history, show that limit. |
| Draft | A local reviewed design supplies candidate settings, reasons and constraints. | Negotiate support for the actual action, units, observation model, eligibility and costs. Preserve an explicit stop reason when no option is worthwhile. |
| Commit and deliver | Neither operation is enabled by the review. | Require separate confirmation and permissions, expected revisions, retry keys and receipts. Settle one charge per accepted action. Keep delivery and recovery in [measure-service #7](https://github.com/JamesHWade/measure-service/issues/7). |

Evaluate the optional upstream engine on its moving `main` branch. Record
observed versions, source digest and revision when available. Leave an unknown
revision unset. A locally scored candidate supplies no evidence of a persistent
remote campaign.

### Local observations on December 27, 2026

The API, server and engine all reported 0.1.0 at upstream
[`56d590b`](https://github.com/AccelerationConsortium/bo-mcp/commit/56d590b91ac120d0f22a3e41e770843d271808cd).
The API Python source digest was
`46f468699bace0887ccfe7d4435b0bcd8d549cf0fc85ad151993ffa8ef3a69a5`.
The local MCP server listed 22 tools, including generation, submission,
diagnostics and lifecycle operations. The inspection client uses REST
with an API key. It issues no generation or submission requests.

On the disposable campaign, all four reads returned HTTP 403 for a second
authenticated user before and after restart. The owner saw an initial design,
one pending suggestion and one reported zero with standard deviation 0.3.
Diagnostics identified BoTorch as the campaign backend and warned about
limited data. The capabilities response described BoTorch while its
metadata identified BayBE as the server default. Use campaign provenance
to say what ran. The intent route returned HTTP 404.

Separately, the installed local synthetic campaign used three training
points, a single-task Gaussian process and log expected improvement
(`qLogExpectedImprovement`). It consumed four evaluations in total.
The engine reported BoTorch 0.19.0, GPyTorch 1.15.2, Torch 2.16.0 and source
tree digest `f7f9b9003ff61e05e0f93629e07e0a21b0b6947ff9fafbc7428822c1e6887fb9`.
That installation reported no source revision. These observations do
not constrain future installations.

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

The existing record retains the reviewed design. The request and receipt
stay alongside it, so reopening a record needs no planner. An independent
positive check for measured-table import is still needed. Keep record
changes and dispatch in
[#23](https://github.com/JamesHWade/suppose/issues/23) and the broader decision
case in [#22](https://github.com/JamesHWade/suppose/issues/22).

### Follow-up on measured evidence

The [synthetic coating replay](../../dev/review-evidence.md) now exercises
positive import under #23 with a separate manual table. Schema 20 keeps a
reviewed attachment beside its ordered snapshot. Existing model inputs and
assessments retain their original evidence versions. The simulated
chromatography check remains read-only. The example establishes neither a
physical source identity nor permission to dispatch work.
