#!/bin/bash -l

# ==============================================================================
# SGE Job Script for Bayesian Command+ Model V2 (BU SCC)
# ==============================================================================

# Job name
#$ -N command_v2

# Combine output and error files
#$ -j y

# Output file location
#$ -o ~/coastal_carolina/logs/

# Email notifications
#$ -m beas
#$ -M asmith8@bu.edu

# Request resources
#$ -l h_rt=120:00:00     # 5 days runtime
#$ -pe omp 16            # 16 cores (parallel environment)
#$ -l mem_per_core=8G    # 8GB per core = 128GB total

# Use current working directory
#$ -cwd

# ==============================================================================
# Environment Setup
# ==============================================================================

# Load R module
module load R/4.3.1

# Set number of threads
export OMP_NUM_THREADS=16

# Create output and log directories if they don't exist
mkdir -p ~/coastal_carolina/output
mkdir -p ~/coastal_carolina/logs

# ==============================================================================
# Job Information
# ==============================================================================

echo "======================================================================="
echo "Job started on $(date)"
echo "======================================================================="
echo "Job ID: $JOB_ID"
echo "Job Name: $JOB_NAME"
echo "Node: $(hostname)"
echo "Working Directory: $(pwd)"
echo "Cores: $NSLOTS"
echo "======================================================================="
echo ""

# ==============================================================================
# Run the R Script
# ==============================================================================

# Change to working directory
cd ~/coastal_carolina

# Run the R script
echo "Starting R script execution..."
Rscript command24v2_scc.R

# Check if it completed successfully
if [ $? -eq 0 ]; then
    echo ""
    echo "======================================================================="
    echo "SUCCESS: R script completed successfully"
    echo "Completed on $(date)"
    echo "======================================================================="
else
    echo ""
    echo "======================================================================="
    echo "ERROR: R script failed with exit code $?"
    echo "Check output file for details"
    echo "Failed on $(date)"
    echo "======================================================================="
    exit 1
fi

echo ""
echo "All done! Check ~/coastal_carolina/output/ for results"
