% visualizations for rebuild_corrmats

function vis_rebuild_corrmat(loc)

ooda_paths(loc)

addpath(genpath("C:\Users\tempu\Arousal-Project\toolbox"))
atlas_params = load("C:\Users\tempu\Arousal-Project\brain_masks\atlas_params_v3.mat");

subjects = 
nsleepy = load("C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_nsleepy_corrmats_Seitzman300_allruns\sub-PM01\sub-PM01_task-resting_corrmat_Seitzman300.mat");
nsleepy = nsleepy.corrmat;
sleepy = load("C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_sleepy_corrmats_Seitzman300_allruns\sub-PM01\sub-PM01_task-resting_corrmat_Seitzman300.mat");
sleepy = sleepy.corrmat;

SA = sleepy - nsleepy;

fout_str = 'C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_nsleepy_corrmats_Seitzman300_allruns\sub-PM01\sub-PM01_task-rest_corrmat_Seitzman300';

% untested
gcf = figure_corrmat_GrattonLab(SA,atlas_params,-.4,.4);
saveas(gcf,[fout_str '.tiff'],'tiff');
close(gcf);