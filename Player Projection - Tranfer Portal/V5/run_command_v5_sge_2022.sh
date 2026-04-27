#!/bin/bash -l
#$ -N command_v5_stage1_2022
#$ -pe omp 8
#$ -l h_rt=24:00:00
#$ -l mem_per_core=8G
#$ -j y
#$ -o $HOME/coastal_carolina/logs/command_v5_stage1_2022.log
#$ -m e
#$ -M asmith8@bu.edu

echo "========================================================="
echo "COMMAND+ V5 — STAGE 1 (Population Model, MCMC) — 2022"
echo "Job ID: $JOB_ID"
echo "Node:   $(hostname)"
echo "Start:  $(date)"
echo "========================================================="

mkdir -p ~/coastal_carolina/output_2022
mkdir -p ~/coastal_carolina/logs

module load R/4.3.1

export R_LIBS_USER=~/R/library
mkdir -p $R_LIBS_USER

Rscript ~/coastal_carolina/command22v5_stage1_scc.R

echo "========================================================="
echo "Job finished: $(date)"
echo "========================================================="
