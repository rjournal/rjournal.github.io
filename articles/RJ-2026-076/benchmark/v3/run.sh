#!/usr/bin/env bash
# Evaluation v3 launcher: K shards of a study script, then its summary.
# Portable (macOS and Linux). On macOS: waits for AC power and keeps the Mac
# awake for this shell only. Waits on the shard PIDs (never a bare `wait`;
# memory: sharded-runs-on-mac). Shards run under `nice` (env NICE, default 10)
# so that other users of a shared machine keep priority.
#   bash paper/benchmark/v3/run.sh e4_coverage.R [K] > paper/benchmark/v3/out/logs/e4_run.log 2>&1
# Env vars of the study script (E4_REPS, E4B_REPS_2000, MIDAS2_VENV, ...) pass through.
set -u
V3=$(cd "$(dirname "$0")" && pwd)
export V3_DIR=$V3
SCRIPT=$1
K=${2:-8}
NAME=${SCRIPT%.R}
mkdir -p "$V3/out/logs"
if [ "$(uname)" = "Darwin" ]; then
  until pmset -g batt | grep -q "AC Power"; do sleep 60; done
  caffeinate -i -s -w $$ &
fi
echo "START $NAME with $K shards on $(hostname) at $(date '+%Y-%m-%d %H:%M')"
pids=()
for k in $(seq 1 "$K"); do
  nice -n "${NICE:-10}" Rscript "$V3/$SCRIPT" run "$k" "$K" > "$V3/out/logs/${NAME}_shard_$k.log" 2>&1 &
  pids+=($!)
done
wait "${pids[@]}"
Rscript "$V3/$SCRIPT" summary > "$V3/out/logs/${NAME}_summary.log" 2>&1
echo "$NAME DONE $(date '+%Y-%m-%d %H:%M')"
