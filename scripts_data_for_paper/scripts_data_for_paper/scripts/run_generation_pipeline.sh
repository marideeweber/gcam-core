#!/bin/bash
#SBATCH -n 1
#SBATCH -t 500
#SBATCH -A beto_uq
#SBATCH -p slurm

module load R/4.4.3

python param_sampling.py
Rscript convert_csv_to_xml.R
python gen_config.py
