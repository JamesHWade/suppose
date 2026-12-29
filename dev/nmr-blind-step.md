# Replay one synthetic blind measurement

Run the planner's NMR or batch identification example across measure-service,
Suppose and bo-mcp-crucible. The replay creates a temporary campaign on
`127.0.0.1`. A synthetic contributor drafts the choice and a synthetic owner
approves it. Measure-service verifies the receipt with that planner before it
reads the chosen result. No instrument or external account is involved.

## Run the examples

Start in the Suppose checkout. Set `MEASURE` and `PLANNER` to local checkouts
with the generalized examples. This replay uses the planner's test fixtures
and needs its development dependencies, including pytest and uvicorn. It also
needs uv, R with the Suppose development dependencies and the measure-service
NMR dependencies for the NMR case. Each Python checkout defaults to its own
`.venv/bin/python`. Set `MEASURE_PYTHON` or `PLANNER_PYTHON` to use another
interpreter with those dependencies.

```sh
export MEASURE=/path/to/measure-service
export PLANNER=/path/to/bo-mcp-crucible
runs=$(mktemp -d)
dev/nmr-blind-step.sh "$runs/nmr"
dev/nmr-blind-step.sh "$runs/batch" --case batch_identity
dev/nmr-blind-step.sh "$runs/nmr-stop" --stop
dev/nmr-blind-step.sh "$runs/batch-stop" --case batch_identity --stop
```

Each invocation requires a new output directory. With planner `6b470cc6` and
measure-service `cc134c5`, the NMR example chooses HSQC at a cost of 0.002
wrong reports per minute. The batch example chooses FTIR at 0.12 risk points
per mg with limits of 10 mg and 60 minutes. The `--stop` flag selects each
example's higher cost. The planner then chooses `none`. Measure-service still
verifies approval and leaves the sealed file closed. There is no outcome,
support update or record for a stop.

To check Suppose alone, run
`Rscript --vanilla dev/verify-candidate-support.R demo "$(mktemp -d)"`.
The demo uses stand-in files and skips live approval.

## What the replay saves

| File | Written by | What it keeps |
| --- | --- | --- |
| `offer.json` | measure-service | The question, hypotheses, resources, feasible experiments and counts for each experiment's own outcomes |
| `belief.json`, `commitment.json` | Suppose | Starting weights, smoothed probabilities and the exact offer digest |
| `policy.json`, `choice.json` | Planner replay | Losses, resource costs and limits, the chosen experiment or `none`, and the offer and belief digests |
| `review.json`, `receipt.json` | Planner replay | The exact `reviewed-measurement/1` request and committed `reviewed-design-receipt/2` |
| `outcome.json` | measure-service | The single revealed result, choice and review digests, and receipt ID |
| `support.json`, `record.json` | Suppose | Updated weights, diagnostics and the four exchange files |

The offer, belief, choice and outcome use `blind-measurement-*/1`. Digests
cover their exact bytes. Keep the files as written. The replay checks the
outcome against the saved receipt before it calls `update_support()`.
The temporary campaign goes away when the replay finishes. Reopening a
record checks the file chain offline. Only measure-service contacts the
planner to verify approval at reveal time.

## Reopen the result

After the update, `record_support()` attaches the frozen commitment and result
to the current claim revision. The script writes `record.json`, starts a fresh
R process, checks all four files against the saved entry and tries to save the
same result again. Repeat that check with the saved files from the NMR run.

```sh
Rscript --vanilla dev/verify-candidate-support.R inspect "$runs/nmr"
```

The record keeps the simulation separate from measured observations. Reopen
the record without either of the other packages. Use the path to the saved
record in place of the example path.

```r
saved <- suppose::read_record("/tmp/new-directory/record.json")
entry <- saved$support_updates[[1]]
entry$result
```

One offer can yield one result per record, even across revisions. The rule
uses the digest of the exact offer bytes, as the simulator does. Retrying,
changing the choice or replacing a failure with a completed run raises
`suppose_duplicate`. New results need new offers. Independent copies of a
record cannot detect each other's later writes.

## Reproduce the original NMR v0 file formats (`nmr-blind-*/1`)

The historical run used measure-service `fcdcd70`, planner `d046e2d2` and
Suppose `7714504` before the switch to `blind-measurement-*/1` and live approval
gating. If you need that historical replay, check out those three commits in
scratch space.

```sh
replay=$(mktemp -d)
mkdir "$replay/measure" "$replay/planner" "$replay/suppose"
git -C "$MEASURE" archive fcdcd70 src examples/nmr_blind_step.py \
  examples/nmr_blind_step_case.json examples/nmr_blind_step_sealed.json | \
  tar -xf - -C "$replay/measure"
git -C "$PLANNER" archive d046e2d2 scripts/nmr_blind_choice.py \
  packages/bo-engine/src packages/bo-mcp-server/src | tar -xf - -C "$replay/planner"
git -C . archive 7714504 | tar -xf - -C "$replay/suppose"
MEASURE_PYTHON="${MEASURE_PYTHON:-$MEASURE/.venv/bin/python}" \
PLANNER_PYTHON="${PLANNER_PYTHON:-$PLANNER/.venv/bin/python}" \
MEASURE="$replay/measure" PLANNER="$replay/planner" \
  "$replay/suppose/dev/nmr-blind-step.sh" "$replay/run"
```

The simulator alone reads the sealed file. The replay writes its record to
`$replay/run/record.json`.

Suppose can reopen the [original record](../tests/testthat/nmr-blind-step/record.json)
with `read_record()`. It preserves the historical files without adding a
receipt. New updates and new entries require the current format.

### Original NMR result

The planner valued HMBC at 0.360, NOESY at 0.340 and HSQC at 0.328, as the drop
in the chance of reporting the wrong structure from 0.75. HMBC came back
unresolved. Support moved from 0.25 each to 0.222, 0.364, 0.070 and 0.344 for H1
to H4. H3 lost ground. H2 and H4 remain too close to call.

The [fixtures](../tests/testthat/nmr-blind-step/) retain the original offer,
choice, revealed outcome and record. The answer stays sealed. The
current [contract test](../tests/testthat/test-candidate-support.R) exercises
the generalized `blind-measurement-*/1` format, including per-experiment
outcome sets and approval receipt references.

## Limits

- The rates are invented. The simulated planes and the hidden ones come from the
  same model, so this cannot show how support would behave on real spectra.
- Digests show the order of the files. Anyone who has read the sealed file can
  still build a valid chain.
- The starting weights must not come from a 1D fit of the same sample. The offer
  does not model shift errors shared between 1D and 2D spectra.

See the separate [public spectra check](nmr-public-check.md) for the observed
HSQC and HMBC signal counts and why the simulation still uses invented rates.
