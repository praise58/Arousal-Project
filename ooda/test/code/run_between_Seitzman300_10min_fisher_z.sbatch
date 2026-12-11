#!/usr/bin/env bash
# Re-run the expanded between-PD analysis with Seitzman300 and the revised
# participant rule: >10 Sleepy minutes = Sleepy; otherwise Alert.

#SBATCH --job-name=cr_300_10m_prep
#SBATCH --partition=cglab
#SBATCH --account=cgratton-ic
#SBATCH --mail-user=praisek2@illinois.edu
#SBATCH --mail-type=BEGIN,END,FAIL
#SBATCH --time=06:00:00
#SBATCH --cpus-per-task=2
#SBATCH --mem=32G
#SBATCH --output=\\smb.researchdata.illinois.edu\illinois-las-psych-gratton\member_directories\praisek2\Arousal-Project\ooda\test\logs\prep_%j.out
#SBATCH --error=\\smb.researchdata.illinois.edu\illinois-las-psych-gratton\member_directories\praisek2\Arousal-Project\ooda\test\logs\prep_%j.out

set -euo pipefail
module load matlab

ROOT=\\smb.researchdata.illinois.edu\illinois-las-psych-gratton\member_directories\praisek2\Arousal-Project\ooda\test
CODE=${ROOT}/code
INPUT="${ROOT}/inputs"
OUTPUT=${ROOT}/analysis_fisher_z
REPO=/projects/illinois/las/psych/cgratton/member_directories/jchernicky/ana_pipeline/GrattonLab-General-Repo

mkdir -p "${OUTPUT}" "${ROOT}/logs"

matlab -batch "addpath('${CODE}','-begin'); addpath('${CODE}/utilities','-begin'); addpath('${REPO}'); addpath('/projects/illinois/las/psych/cgratton/Scripts/Scripts_general/FCprocessing'); run_ooda_between_pd_conditions('sleepTable','${INPUT}/sleep_table_adjudicated.csv','groupTable','${INPUT}/PM_DemogClinInfo_Deidentified_06022026.csv','outRoot','${OUTPUT}','getConfigPath','${REPO}/get_config.m','treeFunctionsFile','${CODE}/utilities/Tree Functions.R','runR',false,'numPerms',1000,'minFrames',375,'sleepyGroupMinutes',10,'capFrames',0,'useFisherZ',true,'excludeSubjects',{'PM25040','PM24031','PM25050','PM25060'});"
