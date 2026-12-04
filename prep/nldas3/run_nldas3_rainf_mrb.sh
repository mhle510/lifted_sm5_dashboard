#!/bin/bash
#SBATCH --job-name=nldas3_rainf_mrb
#SBATCH --array=2015-2025
#SBATCH --ntasks=1
#SBATCH --mem=32G
#SBATCH --time=03:00:00
#SBATCH --output=nldas3_rainf_mrb_%a.out   # written in the folder you run sbatch from
#
# One-time setup in this folder:
#   cp paths.example.sh paths.local.sh     # then edit paths.local.sh (git-ignored)
# Submit from this folder (account given on the command line, not stored in the repo):
#   sbatch -A <account> run_nldas3_rainf_mrb.sh
#   sbatch -A <account> --array=2015 run_nldas3_rainf_mrb.sh    # one year only

echo "Task ${SLURM_ARRAY_TASK_ID}, started $(date)"
cd "${SLURM_SUBMIT_DIR}"

if [ ! -f paths.local.sh ]; then
  echo "paths.local.sh not found in $(pwd). Copy paths.example.sh to paths.local.sh and edit it."
  exit 1
fi
source paths.local.sh       # sets LMOD_INIT, R_MODULE, NLDAS3_DAILY_DIR, NLDAS3_FILE_TEMPLATE, NLDAS3_OUT_DIR

# Batch jobs do not start a login shell, so the module command must be set up first.
source "${LMOD_INIT}"
module load "${R_MODULE}"   # needs lisfR, terra, ncdf4

set -eo pipefail            # stop at the first error (set after lmod, which trips on -u)
echo "R: $(which Rscript)"
export NLDAS3_DAILY_DIR NLDAS3_FILE_TEMPLATE NLDAS3_OUT_DIR
mkdir -p "${NLDAS3_OUT_DIR}"

Rscript 01_make_nldas3_rainf_mrb_nc.R "${SLURM_ARRAY_TASK_ID}" "${NLDAS3_OUT_DIR}"
echo "Finished $(date)"

# After all 11 jobs finish (optional single file, same chunking):
#   module load nco
#   cd "${NLDAS3_OUT_DIR}"
#   ncrcat -O -L 4 --cnk_dmn lon,16 --cnk_dmn lat,16 --cnk_dmn time,366 \
#          nldas3_rainf_daily_mrb_20{15..25}.nc nldas3_rainf_daily_mrb_2015_2025.nc
