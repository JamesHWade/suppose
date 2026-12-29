# One blind NMR step across three packages

A synthetic check of the handoff between measure-service, Suppose and the
planner. It uses no spectra, network, instrument or campaign.

| File | Written by | Names the digest of |
| --- | --- | --- |
| `offer.json` | measure-service | |
| `belief.json` | `commit_support()` | the offer |
| `choice.json` | the planner | the offer and the belief |
| `outcome.json` | measure-service | the offer and the choice |

`update_support()` follows those digests back before it changes a weight. Each
digest covers the exact bytes of a file, so don't reformat one.

```sh
Rscript --vanilla dev/verify-candidate-support.R demo "$(mktemp -d)"
MEASURE=../measure-service PLANNER=../bo-mcp-crucible dev/nmr-blind-step.sh /tmp/new-directory
```

The first command needs only Suppose and writes stand-ins for the other two
packages. The second needs checkouts that contain `examples/nmr_blind_step.py`
and `scripts/nmr_blind_choice.py`. Set `MEASURE_PYTHON` or `PLANNER_PYTHON` if
a checkout shares another directory's virtual environment.

## Reproduce the original file formats

The run below uses measure-service `fcdcd70` and planner `d046e2d2`. A newer
`blind-measurement-choice/1` file cannot replace `nmr-blind-choice/1`. If
either checkout has moved on, set `MEASURE` and `PLANNER` to their local
repositories and extract the original files into scratch space. This leaves
both working trees alone.

```sh
replay=$(mktemp -d)
mkdir "$replay/measure" "$replay/planner"
git -C "$MEASURE" archive fcdcd70 src examples/nmr_blind_step.py \
  examples/nmr_blind_step_case.json examples/nmr_blind_step_sealed.json | \
  tar -xf - -C "$replay/measure"
git -C "$PLANNER" archive d046e2d2 scripts/nmr_blind_choice.py \
  packages/bo-engine/src packages/bo-mcp-server/src | tar -xf - -C "$replay/planner"
MEASURE_PYTHON="${MEASURE_PYTHON:-$MEASURE/.venv/bin/python}" \
PLANNER_PYTHON="${PLANNER_PYTHON:-$PLANNER/.venv/bin/python}" \
MEASURE="$replay/measure" PLANNER="$replay/planner" \
  dev/nmr-blind-step.sh "$replay/run"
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

The [contract test](../tests/testthat/test-candidate-support.R) rebuilds the
belief from the offer and checks it against the planner's choice. The
[fixtures](../tests/testthat/nmr-blind-step/) contain the other three files.
The answer stays sealed.

## Limits

- The rates are invented. The simulated planes and the hidden ones come from the
  same model, so this cannot show how support would behave on real spectra.
- Digests show the order of the files. Anyone who has read the sealed file can
  still build a valid chain.
- The starting weights must not come from a 1D fit of the same sample. The offer
  does not model shift errors shared between 1D and 2D spectra.

See the separate [public spectra check](nmr-public-check.md) for the observed
HSQC and HMBC signal counts and why the simulation still uses invented rates.
