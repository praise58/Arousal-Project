addpath(genpath('/projects/illinois/las/psych/cgratton/networks-pm/software/GrattonLab-General-Repo'));
addpath(genpath("C:\Users\tempu\Arousal-Project\toolbox"))
addpath(genpath("C:\Users\tempu\Arousal-Project\toolbox\nifti"))

nii_file = 'C:\Users\tempu\Arousal-Project\adj_mat\sub-1_ses-2_task-resting_fmriprep_zmdt_resid_ntrpl_bpss_zmdt.nii';
mat_file = 'C:\Users\tempu\Arousal-Project\adj_mat\larger_sample_adj-mat\within_sleepy_corrmats_Seitzman300\sub-PM01\sub-PM01_task-resting_corrmat_Seitzman300.mat';
roi_data = load('C:\Users\tempu\Arousal-Project\brain_masks\group_mask_v3.mat');
roi_data = roi_data.group_mask;

% Timeseries from the original image
file_data = load_nii_wrapper(nii_file);
ts_new = roi_average_timecourse_arousal(file_data, roi_data);

m = load(mat_file, 'file_roi_timeseries', 'roi_timeseries_concat');
cells = m.file_roi_timeseries;

% 1. Compare the OG preprocessed file for run1 with the first saved run entry
saved1 = cells{1};
disp(size(ts_new)); disp(size(saved1));
if isequal(size(ts_new), size(saved1))
    fprintf('Max abs difference vs cells{1}: %g\n', max(abs(double(ts_new(:)) - double(saved1(:)))));
end

% 2. Does the OG preprocessed file match ANY saved run entry? (in case the order is different)
for k = 1:numel(cells)
    if isequal(size(cells{k}), size(ts_new))
        fprintf('cell %2d: max abs diff = %g\n', k, max(abs(double(ts_new(:)) - double(cells{k}(:)))));
    end
end

% 3. Does the OG preprocessed file sit at the START of roi_timeseries_concat?
w = size(ts_new, 2);
fprintf('Max abs diff vs first %d columns of roi_timeseries_concat: %g\n', w, ...
    max(abs(double(ts_new(:)) - double(reshape(m.roi_timeseries_concat(:, 1:w), [], 1)))));