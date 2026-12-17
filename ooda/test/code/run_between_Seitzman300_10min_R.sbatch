#!/usr/bin/env bash

#SBATCH --job-name=cr_300_10m_R
#SBATCH --partition=cglab
#SBATCH --account=cgratton-ic
#SBATCH --mail-user=praisek2@illinois.edu
#SBATCH --mail-type=BEGIN,END,FAIL
#SBATCH --time=08:00:00
#SBATCH --cpus-per-task=1
#SBATCH --mem=16G
#SBATCH --output=\\smb.researchdata.illinois.edu\illinois-las-psych-gratton\member_directories\praisek2\Arousal-Project\ooda\test\logs\prep_%j.out
#SBATCH --error=\\smb.researchdata.illinois.edu\illinois-las-psych-gratton\member_directories\praisek2\Arousal-Project\ooda\test\logs\prep_%j.out

set -euo pipefail

ROOT=\\smb.researchdata.illinois.edu\illinois-las-psych-gratton\member_directories\praisek2\Arousal-Project
OUT=${ROOT}/analysis_fisher_z/between_PD_sleepy_vs_alert_methods
SCRIPT=${OUT}/ooda_between_Alert_PD_vs_Sleepy_PD.r
ROUT=${OUT}/ooda_between_Alert_PD_vs_Sleepy_PD_R461.Rout

test -s "${SCRIPT}"
export R_LIBS_USER="${R_LIBS_USER:-${ROOT}/Rlibs}"
env -u LD_LIBRARY_PATH /usr/bin/R CMD BATCH "${SCRIPT}" "${ROUT}"
