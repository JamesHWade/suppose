# Inspect a decision after a correction

Open `suppose_app()` locally and select **Record** → **Decision history**.
From the decision workspace, choose **History** → **Open a local report in
Record**. The files stay outside your conversation and inquiry. This view
cannot attach measurements, refit a model or send work to a planner.

## Open a new synthetic run

1. Choose the measure-service `decision-history.json` and the separate
   `receipt.json` saved when the planner recorded the choice. Keep that
   receipt independently. A receipt copied from the report cannot detect
   edits to both the decision and its digest.
2. Select **Open report**. Read the choice, reason and options first.
   **Evidence references** identifies the experiment, attempt revision,
   original snapshot, observation and result. **Planned and actual** compares
   the durations. The minutes left at decision time cannot tell you what
   the planner charged.
3. Select **Compare correction**. The replacement must identify the same
   contract, attempt and revision, name the result it supersedes and carry
   new result, observation and snapshot IDs. If this check fails, you can
   still inspect the original. Collapse and reopen **Decision history** to
   return to the original. After restarting the app, select both files again.

Suppose checks one `simulator_latent` observation in a `measurement-decision/2`
report. The receipt has two fields, `scope` and `decision_sha256`. Suppose
matches all seven scope fields and recomputes the digest of the decision,
including its original evidence references. If either check fails, it shows
no decision. Both files must be valid UTF-8 JSON, each at most 128,000 bytes.

This is an offline check. Only the service can check current access and
resolve the referenced records. The decision digest does not cover the
report's readings, acceptance labels, result IDs, durations or correction.
The report also omits the detailed analyte assignments and timing rules.
The view quotes the original reason and leaves those gaps open.

## Try the bundled case

Select **Try the simulated chromatography case**. You can use it offline
without selecting any files.

1. At the decision, B's resolution of 1.6 cleared the minimum of 1.5. C had
   no assignment, so acceptance was unknown. The scientist chose to review
   the evidence.
2. Select **Compare correction**. B's corrected resolution is zero, so the
   method fails the criterion. C is still missing. Expand **Evidence
   references** to compare the two snapshots and the result the correction
   replaces.
3. Expand **Planned and actual**. Nine minutes met the ten-minute limit,
   missed the five-minute preference and exceeded the plan by one minute.
   The example has no exact-duration test and no spending receipt. Twelve
   minutes remained when the decision was recorded.

The two files in [the example](../inst/decision-history/) split the
[service report](https://github.com/JamesHWade/measure-service/blob/b491a59992c6ad70e043846bf2cdc6c15f430903/docs/reference-data/decision-history.json)
into the original and the later correction. Each file has a separate byte
digest. The labels for C and the timing rules describe the
[fixed simulation](https://github.com/JamesHWade/measure-service/blob/b491a59992c6ad70e043846bf2cdc6c15f430903/examples/measurement_replay.py).

## Reproduce

Run from the package root. The first command needs a measure-service checkout
with the saved report identified by [the receipt](planner-review.json).
The second needs Chrome and Playwright available to Node.

```sh
Rscript --vanilla dev/verify-planner-inspection.R ../measure-service
node dev/verify-decision-history.cjs
```

The first check reconstructs the service report from both installed files.
The browser check also opens that report with the scope and digest from
the saved example receipt. To exercise a fresh run, pass the directory
containing the two JSON files from the synthetic planner replay.

```sh
node dev/verify-decision-history.cjs /path/to/replay
```

The browser check rejects an edited reason, keeps the original when the
replacement points to another result, and compares the downloaded inquiry
before and after inspection. It reopens the files in a new process at phone
width. All failure cases use temporary copies.
