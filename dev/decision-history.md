# Inspect a decision after a correction

Reopen the linked investigation and choose **History**. Select a decision
to see the original choice, reason and alternatives alongside any correction.
The list shows previews. Selecting one checks current access, the exact
decision revision and the evidence behind it. No files are needed.

In the synthetic separation study, C was missing when the scientist chose
to review the evidence. Acceptance was unknown. The correction changes B's
resolution from 1.6 to zero. C is still missing and the method is now
unacceptable. Reassess the choice against the corrected evidence. The run
took nine minutes instead of eight. Twelve minutes remained at the decision,
but there is no receipt for time spent.

**Evidence references** shows which snapshot informed the choice and which
result the correction replaced. If the correction fails verification, the
original stays visible. Use **Refresh history** to check access again.
Denied access and an unavailable service share a message because the reader
reports both as unavailable. A failed read clears the live view. History
cannot attach measurements, refit a model or dispatch work.

## Record what you decided next

If the host enables recording and the correction checks out, History asks
**What did you decide next?** Only the current campaign owner can record a
decision. Local reports, examples and saved offline copies stay read-only.

1. Choose one of the original options and explain why. For example, choose
   **Revise the method** because B's resolution is now zero and C still has
   no assignment.
2. Choose **Preview decision**. Check the campaign ID, choice and reason.
   Expand **All decision and evidence references** to check the corrected
   snapshot and the new revision. Every campaign member can read this record.
   An edit clears the preview. **Cancel** discards it without recording.
3. Choose **Confirm and record decision** once. History reloads after a
   successful save, an identical earlier save or a conflict. If someone else
   recorded a different decision first, open that revision to read it.
   If the outcome is unknown, choose **Refresh history** and check the list
   before trying again. Suppose never resends the decision automatically.

The new revision cites the corrected snapshot. It leaves remaining time
unknown because there is no spending receipt. You can still open the
original choice against its own snapshot. Recording leaves the inquiry
unchanged.

## Carry one decision offline

Choose **Save investigation for offline review** while viewing a verified
decision. Reopen that one file with **Reopen a saved record**, then select
**History**. With a planner configured, select **View saved offline copy**
from the history list. The offline copy checks for accidental edits and
matches the decision against its enclosed receipt. Anyone who can rewrite
the whole file could also replace that receipt. The copy cannot establish
current access or independently verify the underlying evidence.

The ordinary **Save file** download still contains only the inquiry.
Offline review data stays outside the inquiry and its conversation.

## Configure a trusted session

The host supplies the existing `suppose_app(planner = ...)` function.
Keep the association in trusted host storage across restarts. For each
member, return the authorized endpoint ending in `/api/v1/`, campaign ID
and API key, plus a `history` list. For example, a host that already
resolves the signed-in member's investigation can return this configuration.

```r
function(session) {
  link <- lookup_member_investigation(session)
  if (is.null(link)) return(NULL)
  list(
    endpoint = link$endpoint,
    campaign_id = link$campaign_id,
    api_key = link$api_key,
    history = list(
      record_id = link$record_id,
      claim_id = link$initial_claim_id,
      receipts = link$receipts,
      allow_record = isTRUE(link$allow_record),
      python = link$python,
      data_dir = link$data_dir
    )
  )
}
```

The host retains the record name and the first claim's content ID when
linking the investigation. It supplies independent receipts as a list of
`scope` and `decision_sha256` pairs. The planner index can supply receipts for
new revisions. Conflicting receipts for the same revision stop the review.
Never obtain the association, paths, destination or credentials from a
browser or imported record.

Install httr2 and processx in R. Use absolute paths for the member's
evidence store and a Python interpreter with measure-service installed.
Suppose invokes `python -I -m measure_service.decision_history` for each
list or read. The member's key stays in the child environment. The adapter
needs the planner's member-only decision index and exact revision routes.
The host must isolate evidence stores between members.

Omit `history$allow_record` or set it to `FALSE` for read-only History.
Set it to `TRUE` only for a session that may record a reassessment. The
planner checks current ownership at confirmation. Install the matching
`python -I -m measure_service.decision_record` command in the same environment.
It prepares a draft without writing. Suppose checks the exact draft against
the selected decision, correction, choice and reason. The server holds those
bytes until confirmation and retains the returned receipt for the session.
After restart, the host and the planner index supply receipts as usual.

## Inspect a separate report

For an unlinked synthetic run, choose **Record** → **Inspect a local
decision report**. You can also reach it from **History** → **Examples
and local reports** → **Open a local report in Record**.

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
   still inspect the original. Collapse and reopen the report panel to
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

From **History** choose **Examples and local reports** → **Try the
chromatography example**. You can use it offline without selecting any files.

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

For the connected browser test, set `MEASURE_BO_HISTORY_ROOT` to the
planner checkout with its installed environment. Run the measure-service
qualification script in its own installed environment with Chrome and
Playwright available. The launcher creates a disposable campaign and
provides the host configuration privately.

```sh
uv run --project ../measure-service ../measure-service/examples/qualify_bo_decision.py \
  --client /usr/bin/env NODE_PATH="$NODE_PATH" "$(command -v node)" \
  "$PWD/dev/verify-connected-history.cjs"
```

The test reopens the investigation in a fresh Shiny process and Chrome
profile, revokes membership, checks the cleared view and opens the offline
copy without credentials. It compares ordinary inquiry downloads and counts
file pickers. The launcher checks planner and measurement state.

To test recording, use a disposable campaign with an owner and a viewer.

```sh
uv run --project ../measure-service ../measure-service/examples/qualify_bo_decision.py \
  --with-owner --client /usr/bin/env NODE_PATH="$NODE_PATH" "$(command -v node)" \
  "$PWD/dev/verify-reassessment.cjs"
```

Chrome checks a viewer refusal, edits, cancellation, a double click and two
competing previews. One test host discards the command's reply after an
identical submission. The scientist must refresh History to resolve the
uncertainty. After restarting the planner, Shiny and Chrome, the test opens
both revisions at phone width and compares their snapshot IDs.

### Local reports and examples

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
