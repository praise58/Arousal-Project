%% 2.19.2026 PK. I'm moving all of my visualizations to this script.
%% 2.2.2026 PK. This code checks how similar between subjects correlations are with each other.
% Each connectivity matrix is 286 x 286. I only need the upper triangle,
% minus the identity. That means I only need the matrices of (286 / 2) - 1.
% That would equal 142 x 142 matrices.

% Choose main_root:
if loc == "home"
    main_root = fullfile("C:\Users", "tempu", "Arousal-Project");
elseif loc == "lab"
    disp("You didn't write code for this loc")
    return
end

% Load toolboxes
addpath(genpath(fullfile(main_root, "toolbox")));
% Load atlas_params
atlas_params = load(fullfile(main_root, "brain_masks", "atlas_params_v3.mat"));
atlas_params = atlas_params.atlas_params;

%%-----------BUILD BTW MATRICES --- RUN FIRST -----------%%
% Between-matrices file location and load:
matricesPath = fullfile(main_root, "nbs", "larger_sample_nbs", "full_matrices_id-rm.mat");
between_matrices = load(matricesPath);
struct_name = fieldnames(between_matrices);
struct_name = struct_name{1};
between_matrices = between_matrices.(struct_name);

% 2.9.2026 PK. I need to make separate heatmaps for awake and sleepy, then subtract.
matrix_A = between_matrices(:, :, 1:94);
matrix_S = between_matrices(:, :, 95:146);

% Average the individual matrices by  condition.
avr_A = mean(matrix_A, 3);
avr_S = mean(matrix_S, 3);

% Compute the difference matrices
avr_AS = avr_A - avr_S;
avr_SA = avr_S - avr_A; % This is the main difference matrix

% 5.1.2026 PK. Average group networks by network
avr_A_avr = avg_network_corr(avr_A, atlas_params);
avr_S_avr = avg_network_corr(avr_S, atlas_params);
avr_SA_avr = avg_network_corr(avr_SA, atlas_params);


%%-----------BUILD WITHIN MATRICES --- RUN FIRST -----------%%
% Load within_matrices
within_matrices = load(fullfile(main_root, "nbs", "larger_sample_nbs", "within_matrices_all_runs_id-rm.mat")); % change path as needed
struct_name = fieldnames(within_matrices);
struct_name = struct_name{1};
within_matrices = within_matrices.(struct_name);

% !!![change range based on the concatenated precision matrices.]!!!%
WITHIN_A_IDX = 1:18;
WITHIN_S_IDX = 19:36;

A_prec_mat = within_matrices(:, :, WITHIN_A_IDX); 
S_prec_mat = within_matrices(:, :, WITHIN_S_IDX);
SA_prec_mat = S_prec_mat - A_prec_mat;

num_prec_subj = size(within_matrices, 3);
within_matrices_avr = nan(286, 286, num_prec_subj);
within_matrices_splitl = nan(286, 286, num_prec_subj);
within_matrices_splitu = nan(286, 286, num_prec_subj);

% Must make a mask that is sorted the same as the network labels
mask_order = atlas_params.sorti;      % display order your plot already uses
n = numel(mask_order);                % 286 ROIs

upper_mask = false(n); % creates n x n matrix of all 0
upper_mask(mask_order, mask_order) = triu(true(n)); % upper tri of 1s placed in mask_order
lower_mask = false(n);
lower_mask(mask_order, mask_order) = tril(true(n));


for i = 1:num_prec_subj
    within_matrix = within_matrices(:, :, i);

    % for the split matrices where tril contains FC by ROIs and...
    % triu contains FC by block-average.
    within_matrix_l = within_matrix .* lower_mask; 
    within_matrices_splitl(:, :, i) = within_matrix_l;

    within_matrix_avr = avg_network_corr(within_matrix, atlas_params);
    within_matrices_avr(:, :, i) = within_matrix_avr;

    within_matrix_u = within_matrix_avr .* upper_mask; 
    within_matrices_splitu(:, :, i) = within_matrix_u;

end

within_matrices_split = nan(286, 286, num_prec_subj);

for i = 1: num_prec_subj

    mat_l = within_matrices_splitl(:,:, i);
    mat_u = within_matrices_splitu(:,:, i);

    split = mat_l;
    split(upper_mask) = mat_u(upper_mask);

    within_matrices_split(:, :, i) = split;

end

A_prec_mat_avr = within_matrices_avr(:, :, WITHIN_A_IDX);
S_prec_mat_avr = within_matrices_avr(:, :, WITHIN_S_IDX);
SA_prec_mat_avr = S_prec_mat_avr - A_prec_mat_avr;

A_prec_mat_split = within_matrices_split(:, :, WITHIN_A_IDX);
S_prec_mat_split = within_matrices_split(:, :, WITHIN_S_IDX);
SA_prec_mat_split = S_prec_mat_split - A_prec_mat_split;

% I will use figure_corrmat_GrattonLab() from the Gratton Lab general repo to construct the heat maps.
% figure_corrmat_GrattonLab(matrix, atlasparams, varargin, titletext) varargin = -1, 1
addpath(genpath("C:\Users\tempu\Downloads\research\labs\gratton\Arousal Project Gratton Lab\GrattonLab-General-Repo-20251225T012749Z-1-001\GrattonLab-General-Repo\FCProcess"))
addpath(genpath("C:\Users\tempu\Downloads\research\labs\gratton\Arousal Project Gratton Lab\GrattonLab-General-Repo-20251225T012749Z-1-001\GrattonLab-General-Repo\motion_calc_utilities"))
load("C:\Users\tempu\Downloads\research\labs\gratton\Arousal-Project\brain_masks\atlas_params_v3.mat")
load("C:\Users\tempu\Downloads\research\labs\gratton\Arousal-Project\visualizations\better_jet_colormap.mat")
%% 2.16.2026 PK. Display just the averaged heatmaps within conditions for 
% btw subjects.

addpath(genpath("C:\Users\tempu\Arousal-Project\ooda"))

subj_list = ooda_subjects();

num_subj_cond = num_prec_subj/2;

for i = 1:num_subj_cond

    close all

    sub = subj_list(i);

    hA_title = sub + " FC High Arousal";
    hL_title = sub + " FC Low Arousal";
    hLA_title = sub + " FC Low - High";

    h1 = corr_mat_subplot(S_prec_mat_split(:, :, i), atlas_params, subplot(1, 3, 1), hL_title, -.6, .6);
    h2 = corr_mat_subplot(A_prec_mat_split(:, :, i), atlas_params, subplot(1, 3, 2), hA_title, -.6, .6);
    h3 = corr_mat_subplot(SA_prec_mat_split(:, :, i), atlas_params, subplot(1, 3, 3),hLA_title, -.2, .2);
   
    fname = sub + "_fc_matrices.tiff";

    exportgraphics(gcf, fullfile(main_root, "visualizations", "larger_sample_vis", fname), ...
        Resolution=600);
end
% btw
h1 = corr_mat_subplot(avr_A, atlas_params, subplot(1, 3, 1), "FC for High Arousal Group", -.8, .8);
h2 = corr_mat_subplot(avr_S, atlas_params, subplot(1, 3, 2), "FC for Low Arousal Group", -.8, .8);
h3 = corr_mat_subplot(avr_SA, atlas_params, subplot(1, 3, 3),"FC Low - High", -.2, .2);

% Averaged by network pair group level.
figure;
h7 = corr_mat_subplot(mat_u, atlas_params, subplot(1, 3, 1), "FC Low Arousal", -.4, .4);
h8 = corr_mat_subplot(avr_A_avr, atlas_params, subplot(1, 3, 2), "FC High Arousal", -.4, .4);
h9 = corr_mat_subplot(avr_SA_avr, atlas_params, subplot(1, 3, 3), "FC Low - High", -.2, .2);

drawnow;
exportgraphics(gcf, fullfile(main_root, 'visualizations\larger_sample_vis\full_fc_matrices_unavr.tiff'), 'Resolution', 1000);


%% 2.19.2026 PK. Visualize heatmap differences within subject conditions.

% INET024 FC
figure;
h4 = corr_mat_subplot(S_prec_mat(:, :, 9), atlas_params, subplot(1, 3, 1), "FC INET024 Low Arousal", -1, 1);
h5 = corr_mat_subplot(A_prec_mat(:, :, 9), atlas_params, subplot(1, 3, 2), "FC INET024 High Arousal", -1, 1);
h6 = corr_mat_subplot(SA_prec_mat(:, :, 9), atlas_params, subplot(1, 3, 3), "FC INET024 Low - High", -1, 1);

% PM01 FC
h4 = corr_mat_subplot(S_prec_mat(:, :, 18), atlas_params, subplot(1, 3, 1), "FC PM01 Low Arousal", -1, 1);
h5 = corr_mat_subplot(A_prec_mat(:, :, 18), atlas_params, subplot(1, 3, 2), "FC PM01 High Arousal", -1, 1);
h6 = corr_mat_subplot(SA_prec_mat(:, :, 18), atlas_params, subplot(1, 3, 3), "FC PM01 Low - High", -1, 1);
exportgraphics(gcf, 'C:\Users\tempu\Downloads\research\labs\gratton\Arousal-Project\visualizations\pm001_within-sub_fig.tiff', 'Resolution', 600);

% INET002 FC
figure;
h7 = corr_mat_subplot(A_prec_mat(:, :, 2), atlas_params, subplot(1, 3, 1), "FC INET002 High Arousal", -1, 1);
h8 = corr_mat_subplot(S_prec_mat(:, :, 2), atlas_params, subplot(1, 3, 2), "FC INET002 Low Arousal", -1, 1);
h9 = corr_mat_subplot(SA_prec_mat(:, :, 2), atlas_params, subplot(1, 3, 3), "FC INET002 Low - High", -1, 1);

% INET029
figure;
h4 = corr_mat_subplot(S_prec_mat(:, :, 14), atlas_params, subplot(1, 3, 1), "FC INET029 Low Arousal", -1, 1);
h5 = corr_mat_subplot(A_prec_mat(:, :, 14), atlas_params, subplot(1, 3, 2), "FC INET029 High Arousal", -1, 1);
h6 = corr_mat_subplot(SA_prec_mat(:, :, 14), atlas_params, subplot(1, 3, 3), "FC INET029 Low - High", -1, 1);
exportgraphics(gcf, fullfile(main_root, 'visualizations\larger_sample_vis\inet029_fc_matrices_unavr.tiff'), 'Resolution', 1000);


%% Visualize correlations by network
% PM01 FC
figure;
h4 = corr_mat_subplot(S_prec_mat_avr(:, :, 18), atlas_params, subplot(1, 3, 1), "FC PM001 Low Arousal", -1, 1);
h5 = corr_mat_subplot(A_prec_mat_avr(:, :, 18), atlas_params, subplot(1, 3, 2), "FC PM001 High Arousal", -1, 1);
h6 = corr_mat_subplot(SA_prec_mat_avr(:, :, 18), atlas_params, subplot(1, 3, 3), "FC PM001 Low - High", -.8, .8);
exportgraphics(gcf, fullfile(main_root, 'visualizations\larger_sample_vis\pm01_fc_matrices.tiff'), 'Resolution', 1000);

% INET017 FC
figure;
h4 = corr_mat_subplot(S_prec_mat_avr(:, :, 2), atlas_params, subplot(1, 3, 1), "FC INET017 Low Arousal", -1, 1);
h5 = corr_mat_subplot(A_prec_mat_avr(:, :, 2), atlas_params, subplot(1, 3, 2), "FC INET017 High Arousal", -1, 1);
h6 = corr_mat_subplot(SA_prec_mat_avr(:, :, 2), atlas_params, subplot(1, 3, 3), "FC INET017 Low - High", -1, 1);
exportgraphics(gcf, fullfile(main_root, 'visualizations\larger_sample_vis\inet017_fc_matrices.tiff'), 'Resolution', 1000);

% INET002 FC
figure;
h4 = corr_mat_subplot(S_prec_mat_avr(:, :, 3), atlas_params, subplot(1, 3, 1), "FC INET002 Low Arousal", -1, 1);
h5 = corr_mat_subplot(A_prec_mat_avr(:, :, 3), atlas_params, subplot(1, 3, 2), "FC INET002 High Arousal", -1, 1);
h6 = corr_mat_subplot(SA_prec_mat_avr(:, :, 3), atlas_params, subplot(1, 3, 3), "FC INET002 Low - High", -1, 1);

% INET029 this subj's awake and sleepy matrices are flipped somehow idk how
figure;
h4 = corr_mat_subplot(A_prec_mat_avr(:, :, 14), atlas_params, subplot(1, 3, 1), "FC INET029 Low Arousal", -1, 1);
h5 = corr_mat_subplot(S_prec_mat_avr(:, :, 14), atlas_params, subplot(1, 3, 2), "FC INET029 High Arousal", -1, 1);
h6 = corr_mat_subplot(flip, atlas_params, subplot(1, 3, 3), "FC INET029 Low - High", -1, 1);
exportgraphics(gcf, fullfile(main_root, 'visualizations\larger_sample_vis\inet029_fc_matrices.tiff'), 'Resolution', 1000);



%%-----------------------------------------------------------------------%%
%% Similarity Matrix
corr_array = {};
num_sub = size(between_matrices, 3);

for i = 1:num_sub
    matrix = between_matrices(:, :, i);

    % triu() only preserves the upper right triangle.
    tri = triu(matrix, 1);

    % Turns it into a vector.
    vec = tri(:);

    % Remove the 0s (repeats).
    vec(vec == 0) = [];

    % Store the subject's correlations in a cell array.
    corr_array{i} = vec;
end

btw_matrix = [corr_array{:}];

% Correlate each subject's vectorized correlations with every other
% subject's vectorized correlations.
btw_corr = corr(btw_matrix);

% 2.5.2026 PK. Visualize btw_corr using heatmap.
labels = {"A" + (1:20), "S" + (1:20)};
labels = [labels{:}];
labels = string(labels);

btw_corr_h = heatmap(labels, labels, btw_corr);
btw_corr_h.ColorLimits = [.09 1];
btw_corr_h.Colormap = turbo(200);
btw_corr_h.ColorbarVisible = 'on';
btw_corr_h.Title = "Between Subject Similarity Matrix";
btw_corr_h.XLabel = "Subjects";
btw_corr_h.YLabel = "Subjects";

%%-----------------------------------------------------------------------%%
