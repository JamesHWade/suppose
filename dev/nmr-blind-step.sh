#!/bin/bash
# One joined synthetic blind NMR step, using local checkouts of all three packages.
#   MEASURE=<measure-service checkout> PLANNER=<bo-mcp checkout> dev/nmr-blind-step.sh NEW_DIR
# MEASURE_PYTHON and PLANNER_PYTHON name each package's own interpreter (default: its .venv).
# Nothing leaves this machine. The sealed file is only handed to the simulator's
# reveal command. Do not open it if you want to stay blind.
set -euo pipefail
export PYTHONDONTWRITEBYTECODE=1
dir=${1:?Give a new directory}
measure_python=${MEASURE_PYTHON:-${MEASURE:?}/.venv/bin/python}
planner_python=${PLANNER_PYTHON:-${PLANNER:?}/.venv/bin/python}
example="$MEASURE/examples/nmr_blind_step"
mkdir "$dir"
dir=$(cd "$dir" && pwd)
cd "$(dirname "$0")/.."

PYTHONPATH="$MEASURE/src" "$measure_python" "$example.py" offer "${example}_case.json" > "$dir/offer.json"
Rscript --vanilla dev/verify-candidate-support.R freeze "$dir"
# The reviewer owns this policy: each wrong report costs one, minutes cost nothing.
Rscript --vanilla -e '
  a <- commandArgs(TRUE)
  h <- names(jsonlite::read_json(file.path(a, "belief.json"))$prior)
  loss <- lapply(stats::setNames(h, paste("report", h)), function(r) as.list(stats::setNames(+(h != r), h)))
  jsonlite::write_json(list(
    loss = loss, loss_unit = "wrong reports", loss_per_minute = 0,
    conversion_basis = "Minutes are not charged in this check.", max_minutes = 120
  ), file.path(a, "policy.json"), auto_unbox = TRUE)
' "$dir"
PYTHONPATH="$PLANNER/packages/bo-mcp-server/src:$PLANNER/packages/bo-engine/src" "$planner_python" \
  "$PLANNER/scripts/nmr_blind_choice.py" "$dir/offer.json" "$dir/belief.json" "$dir/policy.json" > "$dir/choice.json"
if grep -q '"experiment":"none"' "$dir/choice.json"; then
  echo "The planner chose none. Nothing was opened and support is unchanged."
  exit 0
fi
PYTHONPATH="$MEASURE/src" "$measure_python" "$example.py" reveal \
  "$dir/offer.json" "$dir/choice.json" "${example}_sealed.json" "$dir/outcomes" > /dev/null
cp "$dir"/outcomes/*.json "$dir/outcome.json"
Rscript --vanilla dev/verify-candidate-support.R update "$dir"
Rscript --vanilla dev/verify-candidate-support.R inspect "$dir"
