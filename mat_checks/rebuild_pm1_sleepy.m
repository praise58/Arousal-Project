%% rebuilding pm sleepy .mat file.

m = load("C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_sleepy_corrmats_Seitzman300\sub-PM01\sub-PM01_task-resting_corrmat_Seitzman300.mat");

corrmat = m.corrmat;
cells = m.file_roi_timeseries;
time_concat = m.roi_timeseries_concat;
tmask = m.tmask;
tm_concat = m.tmask_concat;

time_concat = [cells{:}];

m.roi_timeseries_concat = time_concat;

save("C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\newpmsleepy.mat", "-struct", "m")