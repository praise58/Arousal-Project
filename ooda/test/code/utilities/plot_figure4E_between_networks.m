function plot_figure4E_between_networks(all_data, atlas_params, out_dir, alert_idx, sleepy_idx, alert_subs, sleepy_subs)
% Plot Figure 4E-style across-participant within-network connectivity.

if nargin < 6 || isempty(alert_subs)
    alert_subs = "awake_" + string(1:numel(alert_idx))';
else
    alert_subs = string(alert_subs(:));
end
if nargin < 7 || isempty(sleepy_subs)
    sleepy_subs = "sleepy_" + string(1:numel(sleepy_idx))';
else
    sleepy_subs = string(sleepy_subs(:));
end

alert  = all_data(:, :, alert_idx);
sleepy = all_data(:, :, sleepy_idx);
n_alert  = numel(alert_idx);
n_sleepy = numel(sleepy_idx);

network_order = ["Visual", "Auditory", "FPN", "SMd", "SMl", "DMN"];
network_names = string(atlas_params.networks(:));

values = table();
summary_rows = table();
plot_vals_sleepy = nan(n_sleepy, numel(network_order));
plot_vals_alert  = nan(n_alert,  numel(network_order));

for n = 1:numel(network_order)
    net = network_order(n);
    idx = find(network_names == net, 1);
    if isempty(idx)
        warning('Network %s not found in atlas_params.networks.', net);
        continue
    end

    rois = atlas_params.mods{idx};
    edge_mask = false(size(all_data, 1), size(all_data, 2));
    edge_mask(rois, rois) = triu(true(numel(rois)), 1);

    sleepy_vals = mean_network_values(sleepy, edge_mask);
    alert_vals  = mean_network_values(alert, edge_mask);
    plot_vals_sleepy(:, n) = sleepy_vals;
    plot_vals_alert(:, n)  = alert_vals;

    [~, p, ~, stats] = ttest2(sleepy_vals, alert_vals);
    sleepy_mean = mean(sleepy_vals, 'omitnan');
    alert_mean  = mean(alert_vals, 'omitnan');

    summary_rows = [summary_rows; table( ...
        net, n_sleepy, n_alert, sleepy_mean, alert_mean, sleepy_mean - alert_mean, ...
        stats.tstat, stats.df, p, ...
        'VariableNames', {'network','n_sleepy','n_awake','sleepy_mean_r','awake_mean_r', ...
                          'sleepy_minus_awake_r','t','df','p'})]; %#ok<AGROW>

    values = [values; table( ...
        sleepy_subs, repmat(net, n_sleepy, 1), repmat("sleepy", n_sleepy, 1), sleepy_vals(:), ...
        'VariableNames', {'subject','network','group','mean_within_network_r'})]; %#ok<AGROW>
    values = [values; table( ...
        alert_subs, repmat(net, n_alert, 1), repmat("awake", n_alert, 1), alert_vals(:), ...
        'VariableNames', {'subject','network','group','mean_within_network_r'})]; %#ok<AGROW>
end

writetable(values, fullfile(out_dir, 'figure4E_between_subject_within_network_values.csv'));
writetable(summary_rows, fullfile(out_dir, 'figure4E_between_within_network_ttests.csv'));

fig = figure('Color', 'w', 'Units', 'pixels', 'Position', [100 100 1500 900], ...
    'PaperUnits', 'inches', 'PaperPosition', [0 0 13 8], 'PaperSize', [13 8], ...
    'PaperPositionMode', 'auto', 'InvertHardcopy', 'off');
tl = tiledlayout(2, 3, 'TileSpacing', 'compact', 'Padding', 'compact');

sleepy_color = [0.93 0.30 0.25];
alert_color  = [0.20 0.62 0.88];
rng(1);

for n = 1:numel(network_order)
    nexttile;
    hold on;
    sleepy_vals = plot_vals_sleepy(:, n);
    alert_vals  = plot_vals_alert(:, n);

    scatter(1 + 0.08 * randn(n_sleepy, 1), sleepy_vals, 42, ...
        'o', 'MarkerFaceColor', sleepy_color, 'MarkerEdgeColor', [0.15 0.15 0.15], ...
        'LineWidth', 0.6);
    scatter(2 + 0.08 * randn(n_alert, 1), alert_vals, 55, ...
        'x', 'MarkerEdgeColor', alert_color, 'LineWidth', 1.6);

    mean_sleepy = mean(sleepy_vals, 'omitnan');
    mean_alert  = mean(alert_vals, 'omitnan');
    plot([0.82 1.18], [mean_sleepy mean_sleepy], '-', 'Color', sleepy_color, 'LineWidth', 2);
    plot([1.82 2.18], [mean_alert mean_alert], '-', 'Color', alert_color, 'LineWidth', 2);

    text(0.78, mean_sleepy, sprintf('%.3f', mean_sleepy), ...
        'HorizontalAlignment', 'right', 'VerticalAlignment', 'middle', ...
        'Color', sleepy_color, 'FontWeight', 'bold', 'FontSize', 11);
    text(2.22, mean_alert, sprintf('%.3f', mean_alert), ...
        'HorizontalAlignment', 'left', 'VerticalAlignment', 'middle', ...
        'Color', alert_color, 'FontWeight', 'bold', 'FontSize', 11);

    title(sprintf('%s Network', network_order(n)), 'FontWeight', 'bold');
    ylabel('Mean Within-Network Connectivity');
    xlim([0.55 2.45]);
    xticks([1 2]);
    xticklabels({sprintf('Sleepy (n=%d)', n_sleepy), sprintf('Awake (n=%d)', n_alert)});
    grid on;
    box on;
    set(gca, 'FontSize', 11, 'LineWidth', 0.8);
end

title(tl, sprintf('(E)  Within-Network Connectivity: Sleepy vs. Awake Individuals (Sleepy n=%d, Awake n=%d)', ...
    n_sleepy, n_alert), 'FontSize', 18, 'FontWeight', 'bold');

save_figure_pdf(fig, fullfile(out_dir, 'figure4E_between_within_network_connectivity.pdf'));
print(fig, fullfile(out_dir, 'figure4E_between_within_network_connectivity.png'), '-dpng', '-r300');
close(fig);
end

function vals = mean_network_values(mats, edge_mask)
nsub = size(mats, 3);
vals = nan(nsub, 1);
for s = 1:nsub
    mat = mats(:, :, s);
    z = atanh(max(min(mat(edge_mask), 0.999999), -0.999999));
    vals(s) = tanh(mean(z, 'omitnan'));
end
end
