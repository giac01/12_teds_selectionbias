#!/bin/bash
# Helper for the 18_ imputation on the KCL CREATE cluster.
# Lives in the project folder and is copied to the cluster by the "upload" step,
# so the same script can be run on both machines.
#
# LOCAL (project folder):
#   bash 18_3_create_steps.sh upload     # copy scripts + input file to CREATE
#   bash 18_3_create_steps.sh download   # copy the 250 imputation outputs back
#
# CLUSTER (after: cd /users/k2583181/12_teds_selectionbias):
#   bash 18_3_create_steps.sh pilot      # submit imputation 1 only
#   bash 18_3_create_steps.sh check      # job status, pilot log, number of outputs
#   bash 18_3_create_steps.sh rest       # submit imputations 2-250
#   bash 18_3_create_steps.sh cleanup    # delete TEDS data from the cluster (ONLY after download)

set -euo pipefail

REMOTE_USER_HOST="k2583181@hpc.create.kcl.ac.uk"
REMOTE_DIR="/users/k2583181/12_teds_selectionbias"
SLURM_SCRIPT="18_3_imputation_cluster_slurm"
OUT_DIR="results/18_3_cluster"
N_IMPUTATIONS=250

case "${1:-}" in

  upload)
    rsync -av "$SLURM_SCRIPT" 18_3_imputation_cluster_task.R 18_3_create_steps.sh \
      "$REMOTE_USER_HOST:$REMOTE_DIR/"
    rsync -av results/18_2_cluster_input.Rds "$REMOTE_USER_HOST:$REMOTE_DIR/results/"
    echo
    echo "Uploaded. Now on CREATE:"
    echo "  cd $REMOTE_DIR && bash 18_3_create_steps.sh pilot"
    ;;

  pilot)
    mkdir -p logs
    sbatch --array=1 "$SLURM_SCRIPT"
    echo "Pilot submitted. Check it with: bash 18_3_create_steps.sh check"
    ;;

  check)
    echo "== Your jobs in the queue:"
    squeue -u "$USER" || true
    echo
    PILOT_LOG=$(ls -t logs/teds_18_imp_*_1.out 2>/dev/null | head -1 || true)
    if [ -n "$PILOT_LOG" ]; then
      echo "== Pilot log ($PILOT_LOG), last lines:"
      tail -n 12 "$PILOT_LOG"
      JOBID=$(basename "$PILOT_LOG" | sed -E 's/teds_18_imp_([0-9]+)_1\.out/\1/')
      echo
      echo "== seff for pilot job $JOBID:"
      seff "${JOBID}_1" || seff "$JOBID" || true
    else
      echo "No pilot log found yet."
    fi
    echo
    N_DONE=$(ls "$OUT_DIR"/imputation_*.Rds 2>/dev/null | wc -l || true)
    echo "== Imputations finished: $N_DONE of $N_IMPUTATIONS"
    ;;

  rest)
    if [ ! -f "$OUT_DIR/imputation_001.Rds" ]; then
      echo "The pilot output ($OUT_DIR/imputation_001.Rds) does not exist yet - check the pilot first."
      exit 1
    fi
    mkdir -p logs
    sbatch --array=2-$N_IMPUTATIONS "$SLURM_SCRIPT"
    echo "Submitted imputations 2-$N_IMPUTATIONS. Track progress with: bash 18_3_create_steps.sh check"
    echo "Failed tasks can be resubmitted, e.g. sbatch --array=17,52 $SLURM_SCRIPT (finished ones are skipped)."
    ;;

  download)
    mkdir -p "$OUT_DIR"
    rsync -av "$REMOTE_USER_HOST:$REMOTE_DIR/$OUT_DIR/" "$OUT_DIR/"
    N_DONE=$(ls "$OUT_DIR"/imputation_*.Rds 2>/dev/null | wc -l)
    echo
    echo "Local imputation files: $N_DONE of $N_IMPUTATIONS"
    if [ "$N_DONE" -eq "$N_IMPUTATIONS" ]; then
      echo "All there. Next: 18_4_imputation_combine.R, then on CREATE: bash 18_3_create_steps.sh cleanup"
    fi
    ;;

  cleanup)
    N_DONE=$(ls "$OUT_DIR"/imputation_*.Rds 2>/dev/null | wc -l || true)
    echo "This deletes results/18_2_cluster_input.Rds and $OUT_DIR ($N_DONE files) from THIS machine."
    echo "Run it on CREATE only, and only after 'download' has copied all $N_IMPUTATIONS files to your computer."
    read -r -p "Type 'delete' to continue: " ANSWER
    if [ "$ANSWER" = "delete" ]; then
      rm -f results/18_2_cluster_input.Rds
      rm -rf "$OUT_DIR"
      echo "Deleted."
    else
      echo "Nothing deleted."
    fi
    ;;

  *)
    echo "Usage: bash 18_3_create_steps.sh {upload|pilot|check|rest|download|cleanup}"
    echo "  local:   upload, download"
    echo "  CREATE:  pilot, check, rest, cleanup"
    exit 1
    ;;
esac
