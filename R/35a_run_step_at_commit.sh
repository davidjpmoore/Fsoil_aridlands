#!/bin/bash
# 35a_run_step_at_commit.sh --------------------------------------------------------
# Run the production pipeline (01, 02, 07, 07b, 08, 14) at one commit in its own git
# worktree, for the step-by-step table of review/evidence_2026-12-15.md (R/35b).
# Usage (from anywhere in the repo):
#   R/35a_run_step_at_commit.sh <step_name> <commit> <work_dir>
# Writes <work_dir>/steps/<step_name>/{out/, run.log, commit.txt}; the worktree is
# <work_dir>/wt_<step_name>. Raw data in data/ is tracked; the gitignored met-station
# folder is linked in. Packages come from the project's renv library.
set -u
MAIN=$(git rev-parse --show-toplevel)
NAME=$1; COMMIT=$2; WORK=$3
WT=$WORK/wt_$NAME; OUT=$WORK/steps/$NAME
export R_LIBS=$MAIN/renv/profiles/macos/renv/library/macos/R-4.6/aarch64-apple-darwin23
rm -rf "$OUT"; mkdir -p "$OUT"
git -C "$MAIN" worktree add --detach "$WT" "$COMMIT" >/dev/null 2>&1 || { echo "worktree failed $NAME"; exit 1; }
mkdir -p "$WT/data/external" && ln -sfn "$MAIN/data/external/met_station" "$WT/data/external/met_station"
cd "$WT"
for s in 01_read_eddy 02_define_pulses 07_threshold15_RECO 07b_pnp_RECO 08_read_chamber 14_Robust_RsoilModels; do
  echo "[$(date +%H:%M:%S)] $s" >> "$OUT/run.log"
  Rscript "R/$s.R" >> "$OUT/run.log" 2>&1 || { echo "FAILED $s" >> "$OUT/run.log"; exit 1; }
done
cp -R out "$OUT/out"
git rev-parse --short HEAD > "$OUT/commit.txt"
echo "done" >> "$OUT/run.log"
