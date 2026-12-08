#!/bin/bash --login

#SBATCH --job-name=JAGS
#SBATCH --output=JAGS_%j.out
#SBATCH --cpus-per-task=4        # one per chain
#SBATCH --mem=128G                 # tune to your data size
#SBATCH --time=7-00:00:00

# Load the R module
module load R/4.5.1

# Run the script
Rscript 04.JAGS.R