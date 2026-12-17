#!/usr/bin/env bash

#SBATCH --job-name=cr_300_10m_plot
#SBATCH --partition=cglab
#SBATCH --account=cgratton-ic
#SBATCH --time=00:45:00
#SBATCH --cpus-per-task=1
#SBATCH --mem=12G
#SBATCH --output=/projects/illinois/las/psych/cgratton/member_directories/praisek2/Arousal-Project/ooda/test/logs/prep_%j.out
#SBATCH --error=/projects/illinois/las/psych/cgratton/member_directories/praisek2/Arousal-Project/ooda/test/logs/prep_%j.err

set -euo pipefail
module load matlab

ROOT=/projects/illinois/las/psych/gratton/member_directories/praisek2/Arousal-Project/ooda/
CODE=${ROOT}/code
OUT=${ROOT}/analysis_fisher_z/between_PD_sleepy_vs_alert_methods
FC=/projects/illinois/las/psych/cgratton/member_directories/jchernicky/ana_pipeline/GrattonLab-General-Repo/FCProcess

matlab -batch "addpath('${FC}','-begin'); addpath('${CODE}/utilities','-begin'); atlas=atlas_parameters_GrattonLab('Seitzman300','/projects/illinois/las/psych/cgratton/Atlases'); plot_group_mean_matrices('${OUT}',atlas,'Between PD: >10 min Sleepy vs otherwise Alert'); plot_ooda_gstar_matrices('${OUT}',atlas,'fisher_z');"
