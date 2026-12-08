#!/bin/bash --login


#SBATCH --job-name Compile_Data
#SBATCH --output Compile%j.out
#SBATCH


# Load the R module
module load R/4.5.1

# Run the script

Rscript 01.Compile_Data.R 