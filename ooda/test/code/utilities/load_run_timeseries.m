function [ts_masked, src, n_frames] = load_run_timeseries(cfg, sub, ses, run_num)
% Load one BOLD run's ROI timeseries from an FCProc corrmat .mat file.
%
% The FCProc files have varied across runs, so this supports common layouts:
%   - per-run cell arrays, e.g. file_roi_timeseries{run}
%   - 3-D numeric arrays, e.g. ROI x frame x run
%   - concatenated timeseries plus a run-index vector or run starts/lengths
%
% It intentionally returns empty if a concatenated session cannot be split
% into runs; using the whole session would contaminate alert/sleepy bins.

ts_masked = [];
src = "";
n_frames = 0;

sub_str = char(sub);
sub_dir = fullfile(cfg.outputDir, 'corrmats_Seitzman300', sprintf('sub-%s', sub_str));
stem = sprintf('sub-%s_ses-%d_task-rest_corrmat_Seitzman300', sub_str, ses);
f = fullfile(sub_dir, [stem '.mat']);
if ~isfile(f)
    return
end

d = load(f);
src = f;

[ts_run, tmask_run] = extract_per_run_timeseries(d, run_num);
if isempty(ts_run)
    [ts_run, tmask_run] = extract_from_concat(d, run_num);
end
if isempty(ts_run)
    warning('load_run_timeseries: could not isolate run %d in %s', run_num, f);
    return
end

ts_run = orient_timeseries(ts_run);
if isempty(ts_run)
    warning('load_run_timeseries: run %d has unexpected timeseries shape in %s', run_num, f);
    return
end

if isempty(tmask_run)
    tmask_run = true(size(ts_run, 2), 1);
else
    tmask_run = logical(tmask_run(:));
end

if numel(tmask_run) ~= size(ts_run, 2)
    warning('load_run_timeseries: tmask length does not match run %d in %s', run_num, f);
    return
end

ts_masked = ts_run(:, tmask_run);
n_frames = size(ts_masked, 2);
end

function [ts_run, tmask_run] = extract_per_run_timeseries(d, run_num)
ts_run = [];
tmask_run = [];

ts_fields = {'file_roi_timeseries', 'roi_timeseries', 'roi_timeseries_all', ...
             'roi_timeseries_runs', 'run_timeseries', 'timeseries_runs'};
for i = 1:numel(ts_fields)
    fld = ts_fields{i};
    if ~isfield(d, fld)
        continue
    end
    value = d.(fld);
    if iscell(value) && numel(value) >= run_num
        ts_run = value{run_num};
        tmask_run = get_per_run_tmask(d, run_num, size(orient_timeseries(ts_run), 2));
        return
    end
    if isnumeric(value) && ndims(value) == 3
        sz = size(value);
        if sz(3) >= run_num
            ts_run = value(:, :, run_num);
            tmask_run = get_per_run_tmask(d, run_num, size(orient_timeseries(ts_run), 2));
            return
        elseif sz(1) >= run_num
            ts_run = squeeze(value(run_num, :, :));
            tmask_run = get_per_run_tmask(d, run_num, size(orient_timeseries(ts_run), 2));
            return
        end
    end
end
end

function [ts_run, tmask_run] = extract_from_concat(d, run_num)
ts_run = [];
tmask_run = [];

if ~isfield(d, 'roi_timeseries_concat')
    return
end

ts = orient_timeseries(d.roi_timeseries_concat);
if isempty(ts)
    return
end

idx = get_run_frame_idx(d, run_num, size(ts, 2));
if isempty(idx)
    return
end

ts_run = ts(:, idx);
if isfield(d, 'tmask_concat')
    tmask = logical(d.tmask_concat(:));
    if numel(tmask) == size(ts, 2)
        tmask_run = tmask(idx);
    end
end
end

function tmask_run = get_per_run_tmask(d, run_num, n_frames)
tmask_run = [];
tmask_fields = {'tmask', 'tmasks', 'tmask_all', 'tmask_runs'};
for i = 1:numel(tmask_fields)
    fld = tmask_fields{i};
    if ~isfield(d, fld)
        continue
    end
    value = d.(fld);
    if iscell(value) && numel(value) >= run_num
        tmask_run = value{run_num};
        return
    end
    if isnumeric(value) || islogical(value)
        if ismatrix(value) && size(value, 2) >= run_num && size(value, 1) == n_frames
            tmask_run = value(:, run_num);
            return
        elseif ismatrix(value) && size(value, 1) >= run_num && size(value, 2) == n_frames
            tmask_run = value(run_num, :);
            return
        end
    end
end
end

function idx = get_run_frame_idx(d, run_num, n_total)
idx = [];

idx_fields = {'run_idx', 'run_index', 'run_indices', 'run_number', ...
              'run_numbers', 'run_labels', 'runs', 'run_ids', ...
              'bold_run', 'run_concat', 'run_index_concat'};
for i = 1:numel(idx_fields)
    fld = idx_fields{i};
    if ~isfield(d, fld)
        continue
    end
    v = d.(fld);
    if isnumeric(v) || islogical(v)
        v = double(v(:));
        if numel(v) == n_total
            idx = find(v == run_num);
            if ~isempty(idx)
                return
            end
        end
    end
end

start_fields = {'run_starts', 'run_start_idx', 'run_start_indices', 'run_onsets'};
end_fields = {'run_ends', 'run_end_idx', 'run_end_indices', 'run_offsets'};
for s = 1:numel(start_fields)
    sf = start_fields{s};
    if ~isfield(d, sf)
        continue
    end
    starts = double(d.(sf)(:));
    if numel(starts) < run_num
        continue
    end
    st = starts(run_num);
    en = [];
    for e = 1:numel(end_fields)
        ef = end_fields{e};
        if isfield(d, ef)
            ends = double(d.(ef)(:));
            if numel(ends) >= run_num
                en = ends(run_num);
                break
            end
        end
    end
    if isempty(en)
        if numel(starts) > run_num
            en = starts(run_num + 1) - 1;
        else
            en = n_total;
        end
    end
    if st == 0 || any(starts == 0)
        st = st + 1;
        en = en + 1;
    end
    idx = sanitize_idx(st:en, n_total);
    if ~isempty(idx)
        return
    end
end

len_fields = {'run_lengths', 'frames_per_run', 'nframes_per_run', 'run_nframes'};
for i = 1:numel(len_fields)
    fld = len_fields{i};
    if ~isfield(d, fld)
        continue
    end
    lens = double(d.(fld)(:));
    if numel(lens) < run_num
        continue
    end
    st = sum(lens(1:(run_num - 1))) + 1;
    en = st + lens(run_num) - 1;
    idx = sanitize_idx(st:en, n_total);
    if ~isempty(idx)
        return
    end
end
end

function idx = sanitize_idx(idx, n_total)
idx = round(double(idx(:)))';
idx = idx(idx >= 1 & idx <= n_total);
end

function ts = orient_timeseries(ts)
ts = double(squeeze(ts));
if isempty(ts) || ~ismatrix(ts)
    ts = [];
    return
end
if size(ts, 1) == 300
    return
elseif size(ts, 2) == 300
    ts = ts';
else
    ts = [];
end
end
