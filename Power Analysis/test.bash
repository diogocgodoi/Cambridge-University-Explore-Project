#!/bin/bash --login


#SBATCH --job-name Foraging
#SBATCH --output Foraging_%j.out
#SBATCH


# Load the R module
module load R/4.5.1

# Run the script
Rscript Visualised_Power_Analysis.R
