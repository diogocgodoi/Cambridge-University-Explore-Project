#!/bin/bash --login


#SBATCH --job-name Prepare_Data
#SBATCH --output Prepare_%j.out
#SBATCH --mem=128G                 # tune to your data size
#SBATCH --time=7-00:00:00


# Load the R module
module load R/4.5.1

# Run the script

Rscript 03.Prepare_Data.R 