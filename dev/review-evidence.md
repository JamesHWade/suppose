# Reopen the coating decision with new evidence

Five deliveries describe three active readings from two preparations. A retry
adds nothing. Reprocessing changes a reading from 50.0 to 49.2 MPa. The next
reading, 49.3 MPa, comes from the same specimen. Only the last report, 50.1
MPa, adds another preparation.

## Replay from a checkout

Use the development dependencies of Suppose, Chrome and Playwright for Node.
Set `SERVICE` to the [service checkout with the example](https://github.com/JamesHWade/measure-service/blob/12cc9e0c829c27db101633c22067880b6c52a5f6/examples/coating_evidence.py)
and install that checkout in its own environment. All inputs are synthetic.
The directory below is new. A review ID from another run will fail validation.

```sh
Rscript --vanilla dev/verify-planner-inspection.R "$SERVICE"
case_dir=$(mktemp -d)
export CASE_DIR="$case_dir"
printf '%s\n' '{"campaign_id":"00000000-0000-4000-8000-000000000007","spec_sha256":"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa","base_intent_version":1}' > "$case_dir/scope.json"
Rscript --vanilla dev/verify-review-receipt.R prepare "$case_dir"
"$SERVICE/.venv/bin/python" "$SERVICE/examples/coating_evidence.py" "$case_dir/review.json" "$case_dir/reports"
node dev/verify-review-evidence.cjs "$case_dir/record.json" "$case_dir/reports" "$case_dir/browser"
Rscript --vanilla dev/verify-review-evidence.R "$case_dir" "$case_dir/reports" "$case_dir/browser"
```

For an existing synthetic six-preparation review, keep its matching
`record.json`, `review.json` and `scope.json` together. Skip the preparation
commands. With a corresponding `receipt.json`, the last command also verifies
that exact historical link offline.

## Try it yourself

Run `Rscript --vanilla dev/run-review-walkthrough.R "$case_dir/record.json"`.
Under **Record → Measured observations → Review incoming measurements**, select
the first JSON file. Supply the reviewer and reason, select **Model update**
and **Already explored**, then preview. Inspect the confirmed cure conditions,
specimen, uncertainty and unit conversion. Cancel once. Preview again and
attach. Try files 02 through 05 in order. Decline the correction once before
accepting it. File 06 must stop the entire numeric import because it contains a
bound. Keep the source file for inspection.

Save and reopen the record. Under **Review for reassessment**, the two P01
readings need a decision about repeated measurements. P02 can inform a model
update. Keeping the original decision leaves both versions of P01 available.

## Inspect in R

```r
pkgload::load_all()
case_dir <- Sys.getenv("CASE_DIR") # set this to the directory from the replay
x <- read_record(file.path(case_dir, "record.json"))
packet <- jsonlite::read_json(file.path(case_dir, "reports", "01-first.json"))
p <- preview_review_evidence(x, packet, "Reviewer", "Inspect the synthetic lab report",
                             role = "update", exposure = "explored")
p$data$rows[[1]]$converted # 50 MPa
p$active[[1]]$uncertainty  # 200 kPa standard uncertainty
x <- attach_review_evidence(x, p, reviewed = TRUE)
```

This narrow exchange accepts the synthetic manual strength table only. Its
hashes detect edits. They cannot verify a lab identity, physical preparation
or the truth of a declared setting. Refused reports stay with the source.
Use the original CSV path for other local measurements.

Schema 20 retains the reviewed attachments separately in `review_evidence`.
The ordinary fit inputs stay unchanged to avoid counting earlier corrections
or repeats as independent evidence. The existing regression test workflow
still requires a prediction and rule fixed before outcomes and an explicit
unseen declaration. Use `record_regression_test_data()` with the exact active
attachment and planned IDs for corrections to those frozen tests. This
example never creates a prospective test, refits, dispatches or spends.
