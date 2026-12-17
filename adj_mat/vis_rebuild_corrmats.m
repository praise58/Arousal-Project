% visualizations for rebuild_corrmats

function vis_rebuild_corrmat(loc)

ooda_paths(loc)

addpath(genpath("C:\Users\tempu\Arousal-Project\toolbox"))
subjects = 
load("C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_nsleepy_corrmats_Seitzman300_allruns\sub-INET026\sub-INET026_task-rest_corrmat_Seitzman300.mat")

fout_str = 'C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_nsleepy_corrmats_Seitzman300_allruns\sub-INET026\sub-INET26_task-rest_corrmat_Seitzman300';

% untested
gcf = figure_corrmat_GrattonLab(corrmat,atlas_params,-1,1);
saveas(gcf,[fout_str '.tiff'],'tiff');
close(gcf);