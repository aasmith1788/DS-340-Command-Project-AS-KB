#!/bin/bash -l

# ==============================================================================
# SLURM Job Script for Bayesian Command+ Model V2
# ==============================================================================

# Job name (will appear in squeue)
#SBATCH --job-name=command_v2

# Output and error files (%j gets replaced with job ID)
#SBATCH --output=~/coastal_carolina/logs/command_v2_%j.out
#SBATCH --error=~/coastal_carolina/logs/command_v2_%j.err

# Resource requests
#SBATCH --time=48:00:00          # 48 hours max runtime
#SBATCH --nodes=1                # Single node
#SBATCH --ntasks=1               # Single task
#SBATCH --cpus-per-task=16       # 16 cores for parallel chains
#SBATCH --mem=128G               # 128GB RAM (Bayesian models need lots of memory)
#SBATCH --partition=compute      # Standard compute partition

# Email notifications (UPDATE WITH YOUR EMAIL!)
#SBATCH --mail-type=BEGIN,END,FAIL
#SBATCH --mail-user=asmith8@bu.edu

# ==============================================================================
# Environment Setup
# ==============================================================================

# Load R module (check available versions with: module avail R)
module load R/4.3.1

# Set number of threads for Stan/brms
export OMP_NUM_THREADS=$SLURM_CPUS_PER_TASK

# Create output and log directories if they don't exist
mkdir -p ~/coastal_carolina/output
mkdir -p ~/coastal_carolina/logs

# ==============================================================================
# Job Information
# ==============================================================================

echo "======================================================================="
echo "Job started on $(date)"
echo "======================================================================="
echo "Job ID: $SLURM_JOB_ID"
echo "Job Name: $SLURM_JOB_NAME"
echo "Node: $(hostname)"
echo "Working Directory: $(pwd)"
echo "CPUs Allocated: $SLURM_CPUS_PER_TASK"
echo "Memory Allocated: 128GB"
echo "Partition: $SLURM_JOB_PARTITION"
echo "======================================================================="
echo ""

# ==============================================================================
# Run the R Script
# ==============================================================================

# Change to your working directory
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
    echo "Check error log for details"
    echo "Failed on $(date)"
    echo "======================================================================="
    exit 1
fi

# ==============================================================================
# Cleanup (optional)
# ==============================================================================

# Uncomment to delete temporary files if needed
# rm -f ~/coastal_carolina/output/*.tmp

echo ""
echo "All done! Check ~/coastal_carolina/output/ for results"
