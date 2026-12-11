function write_network_order_diagnostic(all_data, atlas_params, out_dir)
% Compare network means assuming matrices are original-order vs sorted-order.

network_order = ["Visual", "Auditory", "FPN", "SMd", "SMl", "DMN"];
network_names = string(atlas_params.networks(:));
rows = table();

for n = 1:numel(network_order)
    net = network_order(n);
    idx = find(network_names == net, 1);
    if isempty(idx), continue, end

    rois_original = atlas_params.mods{idx}(:);
    rois_sorted_position = find(ismember(atlas_params.sorti(:), rois_original));

    vals_original = mean_network_values(all_data, rois_original);
    vals_sorted_position = mean_network_values(all_data, rois_sorted_position);

    rows = [rows; table( ...
        net, numel(rois_original), ...
        mean(vals_original, 'omitnan'), mean(vals_sorted_position, 'omitnan'), ...
        mean(abs(vals_original - vals_sorted_position), 'omitnan'), ...
        string(strjoin(string(rois_original'), ' ')), ...
        string(strjoin(string(rois_sorted_position'), ' ')), ...
        'VariableNames', {'network','n_rois','mean_using_original_roi_indices', ...
                          'mean_using_sorted_positions','mean_abs_subject_difference', ...
                          'original_roi_indices','sorted_position_indices'})]; %#ok<AGROW>
end

writetable(rows, fullfile(out_dir, 'network_order_diagnostic.csv'));
end

function vals = mean_network_values(mats, rois)
nsub = size(mats, 3);
edge_mask = false(size(mats, 1), size(mats, 2));
edge_mask(rois, rois) = triu(true(numel(rois)), 1);
vals = nan(nsub, 1);
for s = 1:nsub
    mat = mats(:, :, s);
    z = atanh(max(min(mat(edge_mask), 0.999999), -0.999999));
    vals(s) = tanh(mean(z, 'omitnan'));
end
end
