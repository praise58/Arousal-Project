function [mats, info] = ooda_load_runs(mat_file, n_nodes, min_frames)
% ooda_load_runs  One correlation matrix PER RUN from a subject's corrmat .mat file.
%
%   [mats, info] = ooda_load_runs(mat_file, n_nodes, min_frames)
%
%   mat_file    a sub-xxx_task-rest_corrmat_Seitzman300.mat file (one condition)
%   n_nodes     expected number of nodes (286)
%   min_frames  runs with fewer good (unmasked) frames than this are skipped
%
%   mats  n_nodes x n_nodes x nKeptRuns, raw r (one matrix per kept run)
%   info  struct: nRuns (runs this subject really has), nGood (good frames per run),
%         kept (logical per run)
%
% IMPORTANT: in these files the variables file_roi_timeseries and tmask are
% cell arrays that were not cleared between subjects, so they can hold extra,
% leftover runs from earlier subjects. The real runs are the first K cells whose
% timeseries, joined together, exactly equal roi_timeseries_concat. This function
% finds K that way and ignores the rest.
%
% Each run's matrix uses ALL of that run's good frames (the per-run tmask), not
% the 5-minute cut-off that was applied to the whole-subject matrix.

m = load(mat_file, 'file_roi_timeseries', 'tmask', 'roi_timeseries_concat');
cells = m.file_roi_timeseries(:)';
masks = m.tmask(:)';

widths = cellfun(@(c) size(c, 2), cells);
K = find(cumsum(widths) == size(m.roi_timeseries_concat, 2), 1);
if isempty(K)
    error('%s: run timeseries widths (total %d over %d cells) never add up to roi_timeseries_concat (%d columns).', ...
        mat_file, sum(widths), numel(widths), size(m.roi_timeseries_concat, 2));
end
if ~isequaln(horzcat(cells{1:K}), m.roi_timeseries_concat)
    error('%s: first %d run timeseries have the right width but different values from roi_timeseries_concat.', mat_file, K);
end

n_good = zeros(K, 1);
kept = false(K, 1);
mats = zeros(n_nodes, n_nodes, 0);
for k = 1:K
    ts = double(cells{k});
    good = logical(masks{k}(:))';
    if size(ts, 1) ~= n_nodes || numel(good) ~= size(ts, 2)
        error('%s run %d: timeseries/tmask size problem.', mat_file, k);
    end
    n_good(k) = nnz(good);
    if n_good(k) < min_frames
        continue
    end
    R = corrcoef(ts(:, good)');
    if any(isnan(R(:)))
        warning('%s run %d: NaN in correlation matrix (flat node?); run skipped.', mat_file, k);
        continue
    end
    kept(k) = true;
    mats(:, :, end + 1) = R; %#ok<AGROW>
end

info = struct('nRuns', K, 'nGood', n_good, 'kept', kept);
end
