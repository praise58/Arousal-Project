function plot_figure4E_within_networks(all_data, atlas_params, out_dir, subjects, diagnosis_group)
% Plot paper-style Figure 4E within-network paired sleepy/alert values.
% all_data must be ordered as alert subjects followed by sleepy subjects.

if nargin < 5 || isempty(diagnosis_group)
    diagnosis_group = "";
end

nsub = size(all_data, 3) / 2;
if nargin < 4 || isempty(subjects)
    subjects = "sub-" + string(1:nsub)';
else
    subjects = string(subjects(:));
end

alert  = all_data(:, :, 1:nsub);
sleepy = all_data(:, :, nsub + 1:end);
network_order = ["Visual", "Auditory", "FPN", "SMd", "SMl", "DMN"];
network_names = string(atlas_params.networks(:));

values = table();
summary_rows = table();
plot_vals_sleepy = nan(nsub, numel(network_order));
plot_vals_alert  = nan(nsub, numel(network_order));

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

    [~, p, ~, stats] = ttest(sleepy_vals, alert_vals);
    sleepy_mean = mean(sleepy_vals, 'omitnan');
    alert_mean  = mean(alert_vals, 'omitnan');

    summary_rows = [summary_rows; table( ...
        net, nsub, sleepy_mean, alert_mean, sleepy_mean - alert_mean, ...
        stats.tstat, stats.df, p, ...
        'VariableNames', {'network','n','sleepy_mean_r','alert_mean_r', ...
                          'sleepy_minus_alert_r','t','df','p'})]; %#ok<AGROW>

    values = [values; table( ...
        subjects, repmat(net, nsub, 1), repmat("sleepy", nsub, 1), sleepy_vals(:), ...
        'VariableNames', {'subject','network','condition','mean_within_network_r'})]; %#ok<AGROW>
    values = [values; table( ...
        subjects, repmat(net, nsub, 1), repmat("alert", nsub, 1), alert_vals(:), ...
        'VariableNames', {'subject','network','condition','mean_within_network_r'})]; %#ok<AGROW>
end

writetable(values, fullfile(out_dir, 'figure4E_subject_within_network_values.csv'));
writetable(summary_rows, fullfile(out_dir, 'figure4E_within_network_paired_ttests.csv'));

fig = figure('Color', 'w', 'Units', 'pixels', 'Position', [100 100 1500 950], ...
    'PaperUnits', 'inches', 'PaperPosition', [0 0 13 8], 'PaperSize', [13 8]);
tl = tiledlayout(2, 3, 'TileSpacing', 'compact', 'Padding', 'compact');
colors = distinguishable_subject_colors(nsub);

for n = 1:numel(network_order)
    nexttile;
    hold on;
    sleepy_vals = plot_vals_sleepy(:, n);
    alert_vals  = plot_vals_alert(:, n);
    all_vals = [sleepy_vals; alert_vals];
    ymin = min(all_vals, [], 'omitnan');
    ymax = max(all_vals, [], 'omitnan');
    yrange = ymax - ymin;
    if yrange == 0 || isnan(yrange), yrange = 0.01; end

    for s = 1:nsub
        plot([1 2], [sleepy_vals(s), alert_vals(s)], '-o', ...
            'Color', colors(s, :), 'MarkerFaceColor', colors(s, :), ...
            'MarkerEdgeColor', colors(s, :), 'LineWidth', 1.3, 'MarkerSize', 5);
    end

    mean_sleepy = mean(sleepy_vals, 'omitnan');
    mean_alert  = mean(alert_vals, 'omitnan');
    plot([1 2], [mean_sleepy mean_alert], 'k--d', ...
        'MarkerFaceColor', 'k', 'MarkerEdgeColor', 'k', ...
        'LineWidth', 2.5, 'MarkerSize', 8);

    p = summary_rows.p(summary_rows.network == network_order(n));
    if ~isempty(p) && p < 0.05
        ystar = ymax + 0.10 * yrange;
        text(1.5, ystar, '*', ...
            'HorizontalAlignment', 'center', 'FontSize', 30, ...
            'FontWeight', 'bold', 'Color', [0 0.25 0.55]);
    end

    title(sprintf('%s Network', network_order(n)), 'FontWeight', 'bold');
    ylabel('Mean Within-Network Connectivity');
    xlim([0.8 2.2]);
    ylim([ymin - 0.08 * yrange, ymax + 0.24 * yrange]);
    xticks([1 2]);
    xticklabels({'Sleepy', 'Alert'});
    grid on;
    box off;
    set(gca, 'FontSize', 12, 'FontWeight', 'bold');
end

title(tl, sprintf('%s Within-Person Changes in Network Connectivity: Sleepy vs Alert States (N=%d)', ...
    char(string(diagnosis_group)), nsub), 'FontSize', 16, 'FontWeight', 'bold');

print(fig, fullfile(out_dir, 'figure4E_within_network_connectivity.pdf'), '-dpdf', '-painters');
print(fig, fullfile(out_dir, 'figure4E_within_network_connectivity.png'), '-dpng', '-r300');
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

function colors = distinguishable_subject_colors(n)
h = mod((0:n-1)' * 0.618033988749895, 1);
s = 0.65 * ones(n, 1);
v = 0.80 * ones(n, 1);
colors = hsv2rgb([h s v]);
end
