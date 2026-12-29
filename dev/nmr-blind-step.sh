#!/bin/bash
# Synthetic replay only. Each checkout supplies its own dependencies.
set -euo pipefail
export PYTHONDONTWRITEBYTECODE=1
MEASURE=$(cd "${MEASURE:?Set MEASURE to the measure-service checkout}" && pwd)
export MEASURE
export MEASURE_PYTHON=${MEASURE_PYTHON:-$MEASURE/.venv/bin/python}
if [[ "$MEASURE_PYTHON" != /* ]]; then
  MEASURE_PYTHON="$PWD/$MEASURE_PYTHON"
fi
planner=$(cd "${PLANNER:?Set PLANNER to the planner checkout}" && pwd)
server="$planner/packages/bo-mcp-server"
export PYTHONPATH="$server/src:$planner/packages/bo-engine/src:$server"
unset BO_MCP_API_KEY
exec uv run --offline --no-project --python "${PLANNER_PYTHON:-$planner/.venv/bin/python}" \
  python -B "$(dirname "$0")/blind-measurement-step.py" "$@"
