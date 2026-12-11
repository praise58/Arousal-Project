function plot_group_mean_matrices(out_dir, atlas_params, analysis_label)
% Export ordinary Alert and Sleepy group-mean connectivity matrices.
%
% The Fisher-z analysis stores group means in ooda_inputs.mat on the z
% scale.  For interpretation and plotting, each group mean is transformed
% back to Pearson r before the matrices are subtracted and network-sorted.

if nargin < 3 || isempty(analysis_label)
    analysis_label = "Analysis";
end

input_file = fullfile(out_dir, 'ooda_inputs.mat');
if ~isfile(input_file)
    error('Missing OODA input file: %s', input_file);
end

S = load(input_file, 'mean_data', 'analysis_scale', 'groups');
if ~isfield(S, 'mean_data')
    error('mean_data is missing from %s', input_file);
end

if isfield(S.mean_data, 'Alert_PD')
    alert_stored = S.mean_data.Alert_PD;
    sleepy_stored = S.mean_data.Sleepy_PD;
elseif isfield(S.mean_data, 'Alert')
    alert_stored = S.mean_data.Alert;
    sleepy_stored = S.mean_data.Sleepy;
else
    error('Could not find Alert/Sleepy mean fields in %s', input_file);
end

analysis_scale = "raw_r";
if isfield(S, 'analysis_scale')
    analysis_scale = string(S.analysis_scale);
end

if strcmpi(analysis_scale, "fisher_z")
    alert_r = tanh(alert_stored);
    sleepy_r = tanh(sleepy_stored);
    scale_note = 'Fisher-z averaged; displayed as r';
else
    alert_r = alert_stored;
    sleepy_r = sleepy_stored;
    scale_note = 'displayed as r';
end

validate_matrix(alert_r, atlas_params.num_rois, 'Alert');
validate_matrix(sleepy_r, atlas_params.num_rois, 'Sleepy');

% The self-correlation diagonal does not carry group-connectivity
% information and otherwise creates a bright red line in every figure.
diag_idx = 1:size(alert_r, 1)+1:numel(alert_r);
alert_r(diag_idx) = 0;
sleepy_r(diag_idx) = 0;
diff_r = sleepy_r - alert_r;

if isfield(S, 'groups')
    n_alert = nnz(S.groups == 1);
    n_sleepy = nnz(S.groups == 2);
else
    n_alert = NaN;
    n_sleepy = NaN;
end

si = atlas_params.sorti;
alert_sorted = alert_r(si, si);
sleepy_sorted = sleepy_r(si, si);
diff_sorted = diff_r(si, si);

write_and_plot(alert_sorted, out_dir, 'mean_alert_r', ...
    sprintf('%s: Alert mean (n=%g; %s)', analysis_label, n_alert, scale_note), ...
    atlas_params, -1, 1);
write_and_plot(sleepy_sorted, out_dir, 'mean_sleepy_r', ...
    sprintf('%s: Sleepy mean (n=%g; %s)', analysis_label, n_sleepy, scale_note), ...
    atlas_params, -1, 1);
write_and_plot(diff_sorted, out_dir, 'mean_sleepy_minus_alert_r', ...
    sprintf('%s: Sleepy - Alert mean (r difference)', analysis_label), ...
    atlas_params, -0.2, 0.2);

fprintf('Saved Alert, Sleepy, and Sleepy-minus-Alert mean figures in %s\n', out_dir);
end

function validate_matrix(mat, expected_n, label)
if ~isequal(size(mat), [expected_n expected_n])
    error('%s mean has size %s; expected %d-by-%d.', ...
        label, mat2str(size(mat)), expected_n, expected_n);
end
if any(~isfinite(mat(:)))
    error('%s mean contains non-finite values.', label);
end
sym_diff = mat - mat';
if max(abs(sym_diff(:))) > 1e-10
    error('%s mean is not symmetric.', label);
end
end

function write_and_plot(mat, out_dir, base, ttl, atlas_params, clim_low, clim_high)
writematrix(mat, fullfile(out_dir, [base '.csv']));
fig = figure_corrmat_network_generic_NOsort( ...
    mat, atlas_params, clim_low, clim_high, [], ttl);
set(fig, 'Visible', 'off');
drawnow;
save_figure_pdf(fig, fullfile(out_dir, [base '.pdf']));
print(fig, fullfile(out_dir, [base '.png']), '-dpng', '-r300');
close(fig);
end
