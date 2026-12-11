function test_gstar_within_network_sorting(out_dir, atlas_params)
% Test within-network G* means before/after sorting.

files = dir(fullfile(out_dir, '*_gstar_*.txt'));
files = files(~contains({files.name}, 'sleepy_minus', 'IgnoreCase', true));
if isempty(files)
    warning('No G* files found in %s', out_dir);
    return
end

network_order = ["Visual", "Auditory", "FPN", "SMd", "SMl", "DMN"];
network_names = string(atlas_params.networks(:));
n = atlas_params.num_rois;
mask = triu(true(n), 1);
rows = table();

for f = 1:numel(files)
    in_file = fullfile(files(f).folder, files(f).name);
    vals = readmatrix(in_file);
    vals = vals(:);
    if numel(vals) ~= nnz(mask)
        warning('Skipping %s: expected %d edges, found %d.', in_file, nnz(mask), numel(vals));
        continue
    end

    mat_original = zeros(n);
    mat_original(mask) = vals;
    mat_original = mat_original + mat_original';
    mat_sorted = mat_original(atlas_params.sorti, atlas_params.sorti);

    for i = 1:numel(network_order)
        net = network_order(i);
        idx = find(network_names == net, 1);
        if isempty(idx), continue, end

        rois_original = atlas_params.mods{idx}(:);
        rois_sorted = find(ismember(atlas_params.sorti(:), rois_original));

        mean_original = within_mean(mat_original, rois_original);
        mean_sorted_equivalent = within_mean(mat_sorted, rois_sorted);
        mean_sorted_wrong = within_mean(mat_sorted, rois_original);

        rows = [rows; table( ...
            string(files(f).name), net, numel(rois_original), ...
            mean_original, mean_sorted_equivalent, mean_sorted_wrong, ...
            mean_sorted_equivalent - mean_original, ...
            mean_sorted_wrong - mean_original, ...
            'VariableNames', {'gstar_file','network','n_rois', ...
                              'original_matrix_original_rois', ...
                              'sorted_matrix_sorted_position_rois', ...
                              'sorted_matrix_original_rois_wrong', ...
                              'equivalent_minus_original', ...
                              'wrong_minus_original'})]; %#ok<AGROW>
    end
end

writetable(rows, fullfile(out_dir, 'gstar_within_network_sorting_test.csv'));
disp(rows);
end

function m = within_mean(mat, rois)
edge_mask = false(size(mat));
edge_mask(rois, rois) = triu(true(numel(rois)), 1);
m = mean(mat(edge_mask), 'omitnan');
end
