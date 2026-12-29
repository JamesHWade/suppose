# How often did a reference position show a signal?

Keep the [blind step](nmr-blind-step.md) synthetic. In a small set of public
spectra, every eligible reference window contained a signal. So did two
windows shifted away from the expected positions. Lowering the intensity
cutoff changed the control counts substantially.

| Minimum intensity as a share of the plane maximum | HSQC carbon sites | HSQC offset controls | HMBC pairs | HMBC offset controls |
| --- | ---: | ---: | ---: | ---: |
| 0.5% | 20/20 | 8/20 | 10/10 | 1/10 |
| 1% (original check) | 20/20 | 1/20 | 10/10 | 1/10 |
| 2% | 20/20 | 0/20 | 10/10 | 0/10 |

The original HSQC control hit came from exercise 8. The window centered at
27.701 ppm reached 1.086% of the plane maximum. I checked the other two cutoffs
and added HMBC controls after seeing that result. Choosing 2% on these data
would need a fresh test on other compounds.

## Which spectra counted?

Noah Mayor and Julia Villiger at EPFL provide the
[teaching spectra](https://nmrdata.github.io/nmr-dataset-apprentis-full/) and
[reference structures](https://github.com/nmrdata/nmr-dataset-apprentis-full/tree/b81dd653b1d686e6e2e4a452add00af7baa8cbda/20_simple).
Seven compounds in the simple series have at least one hydrogen on every
carbon. None matches a candidate in the synthetic offer or a reference
structure in measure-service's 30-compound benchmark at `fcdcd70`. I checked
connectivity with RDKit, ignoring stereochemistry. These compounds were held
out from the synthetic example. Their identities were known for this check.

- The script checks that the decoupled carbon, HSQC and HMBC files share a
  sample identifier and use CDCl3. It compares the number of distinct carbon
  environments from the structure with the resolved carbon lines. Exercise 13
  had seven lines for eight environments and was excluded.
- For HSQC, exercises 1, 2, 6, 7, 8 and 11 contributed 20 carbon sites. Each
  site counts once, regardless of how many proton signals it has.
- For HMBC, only exercises 1, 6 and 11 have a two- or three-bond H-to-C path
  between every pair of distinct carbon environments. For those structures
  we can specify the pairs without inferring assignments from the HMBC data.
  The proton coordinate comes from the strongest HSQC signal at each carbon.
  Overlapping proton windows removed four of the 14 directed pairs.

## What the script counts

The [script](nmr-public-check.py) takes carbon maxima at least 40 points apart
and at least 10% of the tallest signal, within 5 to 155 ppm, excluding 76 to
78 ppm. Carbon windows extend 0.40 ppm either side of each reference. HSQC
searches 0.4 to 9 ppm along the proton axis. HMBC searches within 0.075 ppm of
the proton coordinate. An offset control shifts the carbon window by +5 ppm,
avoiding solvent and other reference windows.

A hit exceeds both the intensity cutoff and 12 times the estimated noise.
Intensity is the absolute deviation from the plane median. The noise estimate
is 1.4826 times the median absolute deviation. A window can catch noise, an
artifact or part of another signal. Counts in one plane can be correlated.

The optional comparison uses measure-service's `physics_fallback` predictions
and its default unsigned 2D matching rule. It matched 20 of 21 predicted HSQC
peaks to the site coordinates. For 2-butanol, the simulator predicted two
proton groups at the same carbon, while our check retains only one coordinate
per carbon. That difference alone can leave a prediction unmatched.

The simulator needs a detection probability per predicted peak and a mean
number of spurious peaks per plane. These window counts cannot supply either
quantity. The check also lacks NOESY, failed runs and an independent test of
candidate ranking. No rate in the planner or simulator changed.

## Repeat the check

From the Suppose checkout, point `MEASURE` at the measure-service checkout and
`MEASURE_PYTHON` at its NMR environment. The first run downloads about 195 MiB
from the pinned public revision. The [manifest](nmr-public-inputs.json) fixes
the 28 input digests. Later runs can use that directory offline.

```sh
spectra=$(mktemp -d)
export PYTHONPATH="$MEASURE/src"
uv run --no-project --python "$MEASURE_PYTHON" python -B dev/nmr-public-check.py "$spectra" --download --compare
for pct in 0.5 2; do
  uv run --offline --no-project --python "$MEASURE_PYTHON" python -B dev/nmr-public-check.py "$spectra" --min-percent "$pct"
done
```

Without measure-service, omit `--compare`. The check uses NumPy, SciPy, RDKit
and nmrglue 0.12. It uses that version's internal JCAMP decoder for individual
2D traces, checking the dimensions, each row's first value and the final value.
Each total in the JSON is a pair of counts, hits followed by eligible windows.
The HMBC pair indices start at zero in the sorted carbon list.
