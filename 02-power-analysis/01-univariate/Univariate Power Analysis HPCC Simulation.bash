#!/bin/bash --login


#SBATCH --job-name Foraging
#SBATCH --output Foraging_%j.out
#SNATCH


# Load the R module
module load R/4.5.1

# Run the script
Rscript 'power analysis foraging study 2'.R
