#!/bin/sh
#SBATCH --partition=slurm
#SBATCH --nodes=1
#SBATCH --time=500
#SBATCH --job-name=run_gcam_ensemble
#SBATCH -A beto_uq
#SBATCH --array=0-599%100
#SBATCH -o outfiles/%A.%a.out
#SBATCH -e errfiles/%A.%a.err

# Source global definitions
if [ -f /etc/bashrc ]; then
    . /etc/bashrc
fi

# Load Modules
export JAVA_HOME=/usr/lib/jvm/java-17-openjdk-17.0.14.0.7-2.el9.x86_64
module load R/4.4.3
module load gcc/15.1.0
module load apptainer/1.4.1
module load intelmpi
export RENV_PATHS_CACHE=/rcfs/projects/GCAM/renv


cd /rcfs/projects/beto_uq/beto_uq_paper/exe/

FILES=(/rcfs/projects/beto_uq/ensemble_generation/ensemble_sonly_20260821/config_files/*)

CONFIG=${FILES[$SLURM_ARRAY_TASK_ID]}

echo "Run ID: ${SLURM_ARRAY_TASK_ID}"
echo "CONFIG:  ${CONFIG}"

date
time ./gcam.exe -C$CONFIG -Llog_conf.xml
date