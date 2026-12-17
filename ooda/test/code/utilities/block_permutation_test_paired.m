function [passblocks, passblocks_full, results] = block_permutation_test_paired( ...
        atlas_params, all_data, mean_data_mat, diffType, outDir, ...
        group1_idx, group2_idx, nperms, makePlots)
% block_permutation_test_paired
%
% Within-person (paired) network-block permutation test.
%
% For each permutation, randomly flips the sign of each subject's
% condition-difference matrix (the valid paired permutation). Computes
% the mean absolute (or signed) difference within each network×network
% block, compares to the observed value, FDR-corrects across blocks, and
% optionally saves figures and a ranked table.
%
% Inputs:
%   atlas_params  : atlas structure from atlas_parameters_GrattonLab
%   all_data      : 300×300×N corrmat array (group1 subjects first,
%                   then group2 subjects, in matched order)
%   mean_data_mat : struct with fields .diff and .abs_diff (300×300)
%   diffType      : 'abs' (absolute difference, one-tailed) or
%                   'reg' (signed difference, two-tailed)
%   outDir        : output directory (must exist)
%   group1_idx    : indices into all_data for group 1 (e.g., alert)
%   group2_idx    : indices into all_data for group 2 (e.g., sleepy)
%                   Must be the same length as group1_idx (paired).
%   nperms        : number of permutations (default 1000)
%   makePlots     : 1 to save figures, 0 to skip (default 1)
%
% Outputs:
%   passblocks      : upper-triangle logical matrix, significant blocks
%   passblocks_full : full symmetric logical matrix, significant blocks
%   results         : struct with block means, z-scores, p-values, labels

if nargin < 8 || isempty(nperms),    nperms    = 1000; end
if nargin < 9 || isempty(makePlots), makePlots = 1;    end

if numel(group1_idx) ~= numel(group2_idx)
    error('block_permutation_test_paired: group1_idx and group2_idx must be the same length (paired design).');
end

% -------------------------------------------------------------------------
% Block definitions
% -------------------------------------------------------------------------
[blockIds, blockId_labels] = getBlockIds(atlas_params);
blockIds_pass = blockIds;
goodBlocks    = unique(blockIds_pass);
goodBlocks    = goodBlocks(goodBlocks > 0);

% Sort all_data and mean_data_mat into network order to match blockIds,
% which getBlockIds() builds using atlas_params.mods (native indices) and
% then reorders with atlas_params.sorti.
si = atlas_params.sorti;
all_data_sorted = all_data(si, si, :);
mean_data_mat_sorted.diff     = mean_data_mat.diff(si, si);
mean_data_mat_sorted.abs_diff = mean_data_mat.abs_diff(si, si);

mask = logical(triu(ones(size(mean_data_mat_sorted.diff)), 1));

% -------------------------------------------------------------------------
% Per-subject paired differences
% -------------------------------------------------------------------------
subject_diffs = all_data_sorted(:,:,group2_idx) - all_data_sorted(:,:,group1_idx);  % ROI×ROI×nPairs

nPairs = numel(group1_idx);

% -------------------------------------------------------------------------
% Permutation distribution (sign-flip test)
% -------------------------------------------------------------------------
% Fixed seed for the independent CR-expanded replication.
rng(20260818, 'twister');
perm_diffs_mat.diff     = zeros(nperms, atlas_params.num_rois, atlas_params.num_rois);
perm_diffs_mat.abs_diff = zeros(nperms, atlas_params.num_rois, atlas_params.num_rois);

for i = 1:nperms
    signs = (2 * randi([0,1], nPairs, 1)) - 1;   % random ±1 per subject
    perm_subject_diffs = subject_diffs .* reshape(signs, 1, 1, []);
    tmp = mean(perm_subject_diffs, 3);
    perm_diffs_mat.diff(i,:,:)     = tmp;
    perm_diffs_mat.abs_diff(i,:,:) = abs(tmp);
end

% -------------------------------------------------------------------------
% Block-level statistics
% -------------------------------------------------------------------------
GBblockMean       = zeros(1, length(goodBlocks));
GBblockMean_SIGNED = zeros(1, length(goodBlocks));
GBblockPvals      = zeros(1, length(goodBlocks));
GBblockPermZ      = zeros(1, length(goodBlocks));
perm_GBblockMean  = zeros(nperms, length(goodBlocks));

for gB = 1:length(goodBlocks)
    block_mask = (blockIds_pass == goodBlocks(gB));
    switch diffType
        case 'abs'
            GBblockMean(gB)        = mean(mean_data_mat_sorted.abs_diff(block_mask));
            GBblockMean_SIGNED(gB) = mean(mean_data_mat_sorted.diff(block_mask));
            for i = 1:nperms
                tmp_mat = squeeze(perm_diffs_mat.abs_diff(i,:,:));
                perm_GBblockMean(i,gB) = mean(tmp_mat(block_mask));
            end
            % Include ties (with numerical tolerance) and use Monte Carlo +1 correction.
            tol = 1e-12 * max(1, abs(GBblockMean(gB)));
            GBblockPvals(gB) = (1 + sum(perm_GBblockMean(:,gB) >= GBblockMean(gB) - tol)) / (nperms + 1);
        case 'reg'
            GBblockMean(gB) = mean(mean_data_mat_sorted.diff(block_mask));
            for i = 1:nperms
                tmp_mat = squeeze(perm_diffs_mat.diff(i,:,:));
                perm_GBblockMean(i,gB) = mean(tmp_mat(block_mask));
            end
            tol = 1e-12 * max(1, abs(GBblockMean(gB)));
            GBblockPvals(gB) = (1 + sum(abs(perm_GBblockMean(:,gB)) >= abs(GBblockMean(gB)) - tol)) / (nperms + 1);
    end
    GBblockPermZ(gB) = (GBblockMean(gB) - mean(perm_GBblockMean(:,gB))) / ...
                        std(perm_GBblockMean(:,gB));
end

% -------------------------------------------------------------------------
% FDR correction (q = 0.05)
% -------------------------------------------------------------------------
p_fdr_thresh = FDR(GBblockPvals, 0.05);
GBblockPvals_FDR = GBblockPvals;   % store raw; significance at p <= p_fdr_thresh

% -------------------------------------------------------------------------
% Reconstruct display matrices
% -------------------------------------------------------------------------
dispMat        = zeros(size(blockIds));   % z-scores
dispMat_mean   = zeros(size(blockIds));   % block means
dispMat_pval   = ones(size(blockIds));    % FDR p-values (default 1)
dispMat_signed = zeros(size(blockIds));   % signed means (abs mode only)

for gB = 1:length(goodBlocks)
    bm = (blockIds_pass == goodBlocks(gB));
    dispMat(bm)        = GBblockPermZ(gB);
    dispMat_mean(bm)   = GBblockMean(gB);
    dispMat_pval(bm)   = GBblockPvals(gB);
    if strcmp(diffType,'abs')
        dispMat_signed(bm) = GBblockMean_SIGNED(gB);
    end
end
dispMat        = dispMat        + dispMat';
dispMat_mean   = dispMat_mean   + dispMat_mean';
dispMat_pval   = min(dispMat_pval, dispMat_pval');

passblocks_full = dispMat_pval <= p_fdr_thresh;
passblocks      = logical(triu(passblocks_full, 1));

% Save full (unmasked) versions for uncorrected plots
dispMat_full      = dispMat;
dispMat_mean_full = dispMat_mean;
dispMat_signed_full = dispMat_signed + dispMat_signed';

% Mask non-significant values in display matrices
dispMat(~passblocks_full)      = 0;
dispMat_mean(~passblocks_full) = 0;

% -------------------------------------------------------------------------
% Plots
% -------------------------------------------------------------------------
if makePlots
    script_dir = fileparts(mfilename('fullpath'));
    addpath(script_dir);

    fig1 = figure_corrmat_network_generic_NOsort(dispMat, atlas_params, -10, 10);
    set(fig1, 'Visible', 'off');
    title(sprintf('Block z-score (%s diff, FDR p<0.05)', diffType));
    save_figure_pdf(fig1, fullfile(outDir, sprintf('block_%s_zscoremat_FDRcorr.pdf', diffType)));
    close(fig1);

    fig2 = figure_corrmat_network_generic_NOsort(dispMat_mean, atlas_params, -0.1, 0.1);
    set(fig2, 'Visible', 'off');
    title(sprintf('Block mean diff (%s, FDR p<0.05)', diffType));
    save_figure_pdf(fig2, fullfile(outDir, sprintf('block_%s_meanmat_FDRcorr.pdf', diffType)));
    close(fig2);

    if strcmp(diffType, 'abs')
        dispMat_signed = dispMat_signed + dispMat_signed';
        dispMat_signed(~passblocks_full) = 0;
        fig3 = figure_corrmat_network_generic_NOsort(dispMat_signed, atlas_params, -0.1, 0.1);
        set(fig3, 'Visible', 'off');
        title('Block signed mean diff (abs test, FDR p<0.05)');
        save_figure_pdf(fig3, fullfile(outDir, sprintf('block_%s_signedmeanmat_FDRcorr.pdf', diffType)));
        close(fig3);
    end

    % ----- Uncorrected p<0.05 plots (separate, exploratory) -----
    pass_unc = dispMat_pval <= 0.05;

    dispMat_z_unc     = dispMat_full;
    dispMat_unc       = dispMat_mean_full;
    dispMat_z_unc(~pass_unc)  = 0;
    dispMat_unc(~pass_unc)    = 0;

    fig4 = figure_corrmat_network_generic_NOsort(dispMat_z_unc, atlas_params, -10, 10);
    set(fig4, 'Visible', 'off');
    title(sprintf('Block z-score (%s diff, uncorrected p<0.05)', diffType));
    save_figure_pdf(fig4, fullfile(outDir, sprintf('block_%s_zscoremat_uncorr.pdf', diffType)));
    close(fig4);

    fig5 = figure_corrmat_network_generic_NOsort(dispMat_unc, atlas_params, -0.1, 0.1);
    set(fig5, 'Visible', 'off');
    title(sprintf('Block mean diff (%s, uncorrected p<0.05)', diffType));
    save_figure_pdf(fig5, fullfile(outDir, sprintf('block_%s_meanmat_uncorr.pdf', diffType)));
    close(fig5);

    if strcmp(diffType, 'abs')
        dispMat_signed_unc = dispMat_signed_full;
        dispMat_signed_unc(~pass_unc) = 0;
        fig6 = figure_corrmat_network_generic_NOsort(dispMat_signed_unc, atlas_params, -0.1, 0.1);
        set(fig6, 'Visible', 'off');
        title('Block signed mean diff (abs test, uncorrected p<0.05)');
        save_figure_pdf(fig6, fullfile(outDir, sprintf('block_%s_signedmeanmat_uncorr.pdf', diffType)));
        close(fig6);
    end
end

% -------------------------------------------------------------------------
% Save results
% -------------------------------------------------------------------------
results = struct( ...
    'GBblockMean',       GBblockMean, ...
    'GBblockMean_SIGNED',GBblockMean_SIGNED, ...
    'GBblockPermZ',      GBblockPermZ, ...
    'GBblockPvals',      GBblockPvals, ...
    'p_fdr_thresh',      p_fdr_thresh, ...
    'blockId_labels',    {blockId_labels}, ...
    'diffType',          diffType, ...
    'nperms',            nperms, ...
    'nPairs',            nPairs);

mean_data_mat = mean_data_mat_sorted; %#ok<NASGU>
save(fullfile(outDir, sprintf('block_%s_diff_BlockwiseTest.mat', diffType)), ...
    'results', 'perm_diffs_mat', 'mean_data_mat', 'passblocks', 'passblocks_full');

% Ranked table
[~, sorti] = sort(GBblockPermZ, 'descend');
fid = fopen(fullfile(outDir, sprintf('block_%s_blockRankings_table.txt', diffType)), 'w');
fprintf(fid, 'Pval\tFDR_thresh\tZ\tMean\tNames\n');
for i = 1:length(sorti)
    sig = GBblockPvals(sorti(i)) <= p_fdr_thresh;
    fprintf(fid, '%.4f\t%.4f\t%.3f\t%.5f\t%s%s\n', ...
        GBblockPvals(sorti(i)), p_fdr_thresh, GBblockPermZ(sorti(i)), ...
        GBblockMean(sorti(i)), blockId_labels{sorti(i)}, ...
        repmat('  *', 1, sig));
end
fclose(fid);

fprintf('Block permutation test done. Significant blocks (FDR p<%.3f): %d of %d\n', ...
    p_fdr_thresh, sum(GBblockPvals <= p_fdr_thresh), length(goodBlocks));
end


% =========================================================================
function [blockIds, blockId_labels] = getBlockIds(atlas_params)
blockIds = zeros(atlas_params.num_rois);
count    = 1;
blockId_labels_init = {};
for m1 = 1:length(atlas_params.mods)
    for m2 = 1:length(atlas_params.mods)
        blockIds(atlas_params.mods{m1}, atlas_params.mods{m2}) = count;
        blockId_labels_init{count} = [atlas_params.networks{m1} '-' atlas_params.networks{m2}]; %#ok<AGROW>
        count = count + 1;
    end
end
blockIds       = blockIds(atlas_params.sorti, atlas_params.sorti);
blockIds       = triu(blockIds, 1);
gblocks        = unique(blockIds);
gblocks        = gblocks(gblocks > 0);
blockId_labels = blockId_labels_init(gblocks);
end
