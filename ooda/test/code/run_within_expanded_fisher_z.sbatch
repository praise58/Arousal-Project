#!/usr/bin/env bash
#SBATCH --job-name=cr_ext_wth_z
#SBATCH --partition=cglab
#SBATCH --account=cgratton-ic
#SBATCH --time=06:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=32G
#SBATCH --output=/u/yif/forCR/CR_expanded_Jake_table/logs_fisher_z/within_%j.out
#SBATCH --error=/u/yif/forCR/CR_expanded_Jake_table/logs_fisher_z/within_%j.err

set -euo pipefail
module load matlab

ROOT=/u/yif/forCR/CR_expanded_Jake_table
CODE=${ROOT}/code
INPUT=${ROOT}/inputs
OUTPUT=${ROOT}/analysis_fisher_z
REPO=/projects/illinois/las/psych/cgratton/member_directories/jchernicky/ana_pipeline/GrattonLab-General-Repo

mkdir -p "${OUTPUT}" "${ROOT}/logs_fisher_z"

matlab -batch "addpath('${CODE}','-begin'); addpath('${CODE}/utilities','-begin'); addpath('${REPO}'); addpath('/projects/illinois/las/psych/cgratton/Scripts/Scripts_general/FCprocessing'); run_ooda_within('sleepTable','${INPUT}/sleep_table_adjudicated.csv','groupTable','${INPUT}/PM_DemogClinInfo_Deidentified_06022026.csv','outRoot','${OUTPUT}','getConfigPath','${REPO}/get_config.m','treeFunctionsFile','/projects/illinois/las/psych/cgratton/Scripts/Scripts_general/OODA/Tree Functions.R','runR',false,'numPerms',1000,'writeEdgeStats',true,'minFrames',1500,'useFisherZ',true);"
