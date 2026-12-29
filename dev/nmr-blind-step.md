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
and `scripts/nmr_blind_choice.py`.

## The recorded run

The planner valued HMBC at 0.360, NOESY at 0.340 and HSQC at 0.328, as the drop
in the chance of reporting the wrong structure from 0.75. HMBC came back
unresolved. Support moved from 0.25 each to 0.222, 0.364, 0.070 and 0.344 for H1
to H4. H3 lost ground. H2 and H4 remain too close to call. The files are in
`tests/testthat/nmr-blind-step/`. The answer stays sealed.

## Limits

- The rates are invented. The simulated planes and the hidden ones come from the
  same model, so this cannot show how support would behave on real spectra.
- Digests show the order of the files. Anyone who has read the sealed file can
  still build a valid chain.
- The result is not kept in a Suppose record. Nothing detects a second outcome
  for the same choice.
- The starting weights must not come from a 1D fit of the same sample. The offer
  does not model shift errors shared between 1D and 2D spectra.
