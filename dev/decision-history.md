# Inspect a decision after a correction

Open `suppose_app()`, select **Record**, then **Decision history**. Select
**Try the simulated chromatography case**. This local example stays outside
your conversation and record. You can use it offline.

1. At the decision, B cleared the minimum of 1.5. C had no assignment, so
   the scientist chose to review the evidence.
2. Select **Compare correction**. The corrected resolution for B is zero.
   C is still missing. Expand **Evidence references** to compare the two
   snapshots and the result the correction replaces. Close and reopen the
   section to return to the original decision.
3. Expand **Planned and actual**. Nine minutes met the ten-minute limit,
   missed the five-minute preference and exceeded the plan by one minute.
   The example has no exact-duration test and no spending receipt. Twelve
   minutes remained when the decision was recorded.

The two files in [the example](../inst/decision-history/) split the
[service report](https://github.com/JamesHWade/measure-service/blob/b491a59992c6ad70e043846bf2cdc6c15f430903/docs/reference-data/decision-history.json)
into the original and the later correction. Each file has a separate byte
digest. The labels for C and the timing rules describe the
[fixed simulation](https://github.com/JamesHWade/measure-service/blob/b491a59992c6ad70e043846bf2cdc6c15f430903/examples/measurement_replay.py).
The summary cannot authenticate a server, certify an instrument result or
link a measurement to the open record. There is no upload or dispatch.

## Reproduce

Run from the package root. The first command needs a measure-service checkout
with the saved report identified by [the receipt](planner-review.json).
The second needs Chrome and Playwright available to Node.

```sh
Rscript --vanilla dev/verify-planner-inspection.R ../measure-service
node dev/verify-decision-history.cjs
```

The first check reconstructs the service report from both installed files.
The browser check changes the attempt ID in a temporary installation,
verifies that only the original appears, restores the correction and retries
the read. It compares the downloaded record before and after, then opens
the case in a new process at phone width.
