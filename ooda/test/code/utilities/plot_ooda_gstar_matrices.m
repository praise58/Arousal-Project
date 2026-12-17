function plot_ooda_gstar_matrices(out_dir, atlas_params, analysis_scale)
% Plot OODA G* edge vectors as full ROI matrices.

if nargin < 3 || isempty(analysis_scale)
    analysis_scale = "raw_r";
end

files = dir(fullfile(out_dir, '*_gstar_*.txt'));
if isempty(files)
    warning('No OODA G* files found in %s', out_dir);
    return
end

n = atlas_params.num_rois;
mask = triu(true(n), 1);

for i = 1:numel(files)
    in_file = fullfile(files(i).folder, files(i).name);
    vals = readmatrix(in_file);
    vals = vals(:);

    if numel(vals) ~= nnz(mask)
        warning('Skipping %s: expected %d edges, found %d.', ...
            in_file, nnz(mask), numel(vals));
        continue
    end

    mat = zeros(n);
    mat(mask) = vals;
    mat = mat + mat';
    if strcmpi(string(analysis_scale), "fisher_z")
        mat = tanh(mat);
    end
    mat = mat(atlas_params.sorti, atlas_params.sorti);

    [~, base] = fileparts(in_file);
    ttl = strrep(base, '_', ' ');
    if strcmpi(string(analysis_scale), "fisher_z")
        ttl = [ttl ' (Fisher-z analysis; displayed as r)'];
    end
    fig = figure_corrmat_network_generic_NOsort(mat, atlas_params, -1, 1, [], ttl);
    set(fig, 'Visible', 'off');
    drawnow;

    save_figure_pdf(fig, fullfile(out_dir, [base '.pdf']));
    print(fig, fullfile(out_dir, [base '.png']), '-dpng', '-r300');
    close(fig);
end

plot_gstar_sleepy_minus_alert(out_dir, atlas_params, analysis_scale);
end

function plot_gstar_sleepy_minus_alert(out_dir, atlas_params, analysis_scale)
sleepy_files = dir(fullfile(out_dir, '*_gstar_*Sleepy*.txt'));
if isempty(sleepy_files)
    sleepy_files = dir(fullfile(out_dir, '*_gstar_*sleepy*.txt'));
end
alert_files = dir(fullfile(out_dir, '*_gstar_*Alert*.txt'));
if isempty(alert_files)
    alert_files = dir(fullfile(out_dir, '*_gstar_*alert*.txt'));
end
if isempty(alert_files)
    alert_files = dir(fullfile(out_dir, '*_gstar_*Awake*.txt'));
end
if isempty(alert_files)
    alert_files = dir(fullfile(out_dir, '*_gstar_*awake*.txt'));
end

if isempty(sleepy_files) || isempty(alert_files)
    return
end

sleepy_file = fullfile(sleepy_files(1).folder, sleepy_files(1).name);
alert_file = fullfile(alert_files(1).folder, alert_files(1).name);

sleepy_mat = gstar_file_to_sorted_matrix(sleepy_file, atlas_params, analysis_scale);
alert_mat = gstar_file_to_sorted_matrix(alert_file, atlas_params, analysis_scale);
diff_mat = sleepy_mat - alert_mat;

out_base = 'ooda_gstar_sleepy_minus_alert';
if contains(lower(alert_files(1).name), 'awake')
    out_base = 'ooda_gstar_sleepy_minus_awake';
end

writematrix(diff_mat, fullfile(out_dir, [out_base '.csv']));
ttl = strrep(out_base, '_', ' ');
if strcmpi(string(analysis_scale), "fisher_z")
    ttl = [ttl ' (Fisher-z analysis; displayed as r difference)'];
end
fig = figure_corrmat_network_generic_NOsort(diff_mat, atlas_params, -0.2, 0.2, [], ttl);
set(fig, 'Visible', 'off');
drawnow;
save_figure_pdf(fig, fullfile(out_dir, [out_base '.pdf']));
print(fig, fullfile(out_dir, [out_base '.png']), '-dpng', '-r300');
close(fig);
end

function mat = gstar_file_to_sorted_matrix(in_file, atlas_params, analysis_scale)
n = atlas_params.num_rois;
mask = triu(true(n), 1);
vals = readmatrix(in_file);
vals = vals(:);
if numel(vals) ~= nnz(mask)
    error('Expected %d edges in %s, found %d.', nnz(mask), in_file, numel(vals));
end
mat = zeros(n);
mat(mask) = vals;
mat = mat + mat';
if strcmpi(string(analysis_scale), "fisher_z")
    mat = tanh(mat);
end
mat = mat(atlas_params.sorti, atlas_params.sorti);
end
