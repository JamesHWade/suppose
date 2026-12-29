# One blind measurement step across three packages

A synthetic check of the handoff between measure-service, Suppose and the
planner using the technique-neutral `blind-measurement-*/1` files (both the
cross-technique batch-release case and the 4-isomer 2D NMR case). Each
experiment declares its own observable outcome labels and resources, and
`measure-service` requires a live planner-verified `reviewed-design-receipt/2`
before opening a sealed result.

| File | Written by | Names the digest of |
| --- | --- | --- |
| `offer.json` (`blind-measurement-offer/1`) | measure-service | |
| `belief.json` (`blind-measurement-belief/1`) | `commit_support()` | the offer |
| `choice.json` (`blind-measurement-choice/1`) | the planner | the offer and the belief |
| `outcome.json` (`blind-measurement-outcome/1`) | measure-service | the offer, choice, and approved review receipt |

`update_support()` follows those digests back before it changes a weight. Each
digest covers the exact bytes of a file, so don't reformat one.

```sh
Rscript --vanilla dev/verify-candidate-support.R demo "$(mktemp -d)"
```

For the full three-package replay with a local loopback planner, owner approval,
live receipt verification and Suppose `freeze`/`update`/`inspect`, run
`packages/bo-mcp-server/tests/crucible/test_reviewed_measurement.py` from
`bo-mcp-crucible` with `SUPPOSE_PATH`, `MEASURE_PATH` and `MEASURE_PYTHON` set.

## Reproduce the original NMR v0 file formats (`nmr-blind-*/1`)

The historical run below used measure-service `fcdcd70`, planner `d046e2d2` and
Suppose `7714504` before the switch to `blind-measurement-*/1` and live approval
gating. If you need that historical replay, check out those three commits in
scratch space:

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

## Reopen the result

After the update, `record_support()` attaches the frozen commitment and result
to the current claim revision. The script writes `record.json`, starts a fresh
R process, checks all four files against the saved entry and tries to save the
same result again. To repeat just that check, run
`Rscript --vanilla dev/verify-candidate-support.R inspect /tmp/new-directory`.

The record keeps the simulation separate from measured observations. Reopen
the record without either of the other packages using the R API.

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

## The recorded run

The planner valued HMBC at 0.360, NOESY at 0.340 and HSQC at 0.328, as the drop
in the chance of reporting the wrong structure from 0.75. HMBC came back
unresolved. Support moved from 0.25 each to 0.222, 0.364, 0.070 and 0.344 for H1
to H4. H3 lost ground. H2 and H4 remain too close to call.

The [fixtures](../tests/testthat/nmr-blind-step/) retain those three v0
(`nmr-blind-*/1`) files from the `7714504` run; the answer stays sealed. The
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
