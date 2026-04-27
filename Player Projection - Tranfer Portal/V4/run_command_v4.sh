#!/bin/bash -l

# ==============================================================================
# SLURM Job Script for Bayesian Command+ Model V4
# ==============================================================================

#SBATCH --job-name=command_v4
#SBATCH --output=~/coastal_carolina/logs/command_v4_%j.out
#SBATCH --error=~/coastal_carolina/logs/command_v4_%j.err
#SBATCH --time=128:00:00
#SBATCH --nodes=1
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=16
#SBATCH --mem=128G
#SBATCH --partition=compute
#SBATCH --mail-type=BEGIN,END,FAIL
#SBATCH --mail-user=asmith8@bu.edu

# ==============================================================================
# Environment Setup
# ==============================================================================

module load R/4.3.1

export OMP_NUM_THREADS=$SLURM_CPUS_PER_TASK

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

cd ~/coastal_carolina

echo "Starting R script execution..."
Rscript command24v4_scc.R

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

echo ""
echo "All done! Check ~/coastal_carolina/output/ for results"
