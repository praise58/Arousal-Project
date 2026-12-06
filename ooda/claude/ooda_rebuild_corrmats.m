function M = ooda_rebuild_corrmats(varargin)
% ooda_rebuild_corrmats  Rebuild each subject's whole-subject correlation matrix
% from the timeseries already stored in the corrmat .mat files, using more
% (or all) of the good data. No nifti files or preprocessing are needed.
%
% How it works, per subject and condition:
%   1. Find the subject's real runs (the first K cells of file_roi_timeseries
%      that add up exactly to roi_timeseries_concat; later cells are leftovers).
%   2. Join the per-run good-frame masks (tmask) into one full mask. This keeps
%      motion-censored frames OUT, unlike a vector of all ones.
%   3. By default use ALL good frames. Optionally stop after 'minutes' of good data.
%   4. corrmat = correlation of the kept frames. Save to a NEW folder.
%
% Originals are never overwritten. New folders are the old folder name + suffix,
% e.g. within_nsleepy_corrmats_Seitzman300_allruns.
%
% Examples:
%   ooda_rebuild_corrmats('loc', 'home')    % ALL good frames from ALL runs (default)
%   ooda_rebuild_corrmats('loc', 'lab', 'minutes', 20, 'suffix', '_20min')   % cap at 20 min
%
% Afterwards the group analysis reads the new folders automatically
% (P.corrSuffix in ooda_paths.m must match 'suffix' used here).

% load necessary paths!
atlas_params = load("/Volumes/illinois-las-psych-gratton/member_directories/praisek2/Arousal-Project/brain_masks/atlas_params_v3.mat");
atlas_params = atlas_params.atlas_params;
roi_data = load("/Volumes/illinois-las-psych-gratton/member_directories/praisek2/Arousal-Project/brain_masks/group_mask_v3.mat"); %vox by 1
roi_data = roi_data.group_mask;

p = inputParser;
addParameter(p, 'loc', 'lab', @(x) any(strcmpi(string(x), ["home", "lab"])));
addParameter(p, 'minutes', Inf, @isnumeric);         % Inf = use all good frames in all runs
addParameter(p, 'suffix', '_allruns', @(x) ischar(x) || isstring(x));
addParameter(p, 'subjects', strings(0, 1), @(x) isstring(x) || iscellstr(x));
parse(p, varargin{:});
o = p.Results;
suffix = char(o.suffix);

P = ooda_paths(o.loc);
subjects = string(o.subjects(:));
if isempty(subjects)
    subjects = ooda_subjects();
end

conds = {'nsleepy', P.nsleepyRunDir; 'sleepy', P.sleepyRunDir};   % always read the ORIGINAL folders
M = table();

for c = 1:2
    cond = conds{c, 1};
    src_root = conds{c, 2};
    dst_root = [src_root suffix];
    for s = 1:numel(subjects)
        sub = subjects(s);
        hits = dir(fullfile(src_root, ['sub-' char(sub)], '*_corrmat_Seitzman300.mat'));
        if numel(hits) ~= 1
            error('%s %s: expected exactly 1 corrmat .mat file, found %d.', cond, sub, numel(hits));
        end
        src_file = fullfile(hits(1).folder, hits(1).name);

        m = load(src_file, 'file_roi_timeseries', 'tmask', 'roi_timeseries_concat');
        cells = m.file_roi_timeseries(:)';
        widths = cellfun(@(x) size(x, 2), cells);
        K = find(cumsum(widths) == size(m.roi_timeseries_concat, 2), 1);
        if isempty(K)
            error('%s %s: run timeseries widths (total %d over %d cells) never add up to roi_timeseries_concat (%d columns). File: %s', ...
                cond, sub, sum(widths), numel(widths), size(m.roi_timeseries_concat, 2), src_file);
        end
        if ~isequaln(horzcat(cells{1:K}), m.roi_timeseries_concat)
            error('%s %s: the first %d run cells have the right width but different values from roi_timeseries_concat. File: %s', ...
                cond, sub, K, src_file);
        end
        masks = cellfun(@(x) logical(x(:)), m.tmask(1:K), 'UniformOutput', false);
        mask = vertcat(masks{:});
        if numel(mask) ~= size(m.roi_timeseries_concat, 2)
            error('%s %s: tmask length does not match the timeseries.', cond, sub);
        end

        % TR: the PM dataset uses 0.594 s, the INET dataset 1.1 s (as in the matrix script).
        if startsWith(sub, "PM")
            TR = 0.594;
        else
            TR = 1.1;
        end

        n_total_good = nnz(mask);
        reached_cap = true;
        if isfinite(o.minutes)
            min_vols = ceil(60 * o.minutes / TR);
            idx = find(cumsum(mask) >= min_vols, 1, 'first');
            if isempty(idx)
                reached_cap = false;
                warning('%s %s: only %.1f min of good data (< %g min); using all of it.', ...
                    cond, sub, n_total_good * TR / 60, o.minutes);
            else
                mask(idx + 1:end) = false;
            end
        end

        ts = double(m.roi_timeseries_concat);
        corrmat = single(corrcoef(ts(:, mask)'));
        tmask_concat = uint8(mask(:));          %#ok<NASGU>
        minutes_included = o.minutes;           %#ok<NASGU>
        source_file = src_file;                 %#ok<NASGU>

        out_dir = fullfile(dst_root, ['sub-' char(sub)]);
        if ~exist(out_dir, 'dir')
            mkdir(out_dir);
        end
        save(fullfile(out_dir, hits(1).name), 'corrmat', 'tmask_concat', 'minutes_included', 'source_file');

        % untested
        figure_corrmat_GrattonLab(corrmat,atlas_params,-1,1);
        saveas(gcf,[fout_str '.tiff'],'tiff');
        close(gcf);

        M = [M; table(sub, string(cond), K, TR, n_total_good, nnz(mask), nnz(mask) * TR / 60, reached_cap, ...
            'VariableNames', {'subject', 'condition', 'n_runs', 'TR', 'good_frames_total', ...
            'good_frames_used', 'minutes_used', 'reached_cap'})]; %#ok<AGROW>
        fprintf('%s %s: %d runs, %d good frames used (%.1f min)\n', ...
            cond, sub, K, nnz(mask), nnz(mask) * TR / 60);
    end
end


writetable(M, fullfile(P.adjRoot, ['rebuild_manifest' suffix '.csv']));
fprintf('\nDone. New folders end in "%s". Manifest: rebuild_manifest%s.csv\n', suffix, suffix);
if any(~M.reached_cap)
    fprintf('WARNING: %d subject/condition(s) had less than %g minutes of good data.\n', nnz(~M.reached_cap), o.minutes);
end
end

