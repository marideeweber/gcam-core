#!/bin/bash
###SBATCH -q standard
#SBATCH -n 1
###SBATCH -l pmem=40GB
#SBATCH -t 90
#SBATCH -A beto_uq
#SBATCH --array=1-551
###SBATCH -p short
#SBATCH -o outfiles/%A.%a.out
#SBATCH -e errfiles/%A.%a.err

module load R/4.4.3
module load java/24.0.2
Rscript generate_beto_uq_queries.R $SLURM_ARRAY_TASK_ID
