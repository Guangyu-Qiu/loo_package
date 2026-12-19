#!/bin/bash
#SBATCH --job-name=looglm
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --array=1-27
#SBATCH --cpus-per-task=8
#SBATCH --mem=4G
#SBATCH --time=00:10:00
#SBATCH --output=looglm-%A_%a.out

set -euo pipefail

# 27 tasks: a 3 x 3 grid for each outcome, 10,000 LOO fits per task.
# Submit from the directory containing both scripts after making R available
# (for example, module load R/<version>) and installing looglm.
# Specify the account and partition in your sbatch command.
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
srun Rscript run_loo_chpc.R
