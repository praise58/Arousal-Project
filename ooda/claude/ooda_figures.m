function ooda_figures(z_ns, z_sl, net_idx, net_names, use_nets, T, out_dir)
% ooda_figures  Within-subject figures (no group-averaged connectivity matrices).
%
%   ooda_figures(z_ns, z_sl, net_idx, net_names, use_nets, T, out_dir)
%
%   z_ns, z_sl  n x n x nSubjects Fisher-z matrices (nsleepy, sleepy)
%   net_idx     n x 1 network number for each node
%   net_names   all network names
%   use_nets    network numbers to plot (e.g. all except Unassigned)
%   T           table returned by ooda_network_ttests (used for * markers)
%   out_dir     results folder
%
% Figure 1: one panel per network. Each grey line joins one subject's mean
%           within-network r in nsleepy and sleepy; the thick black line is
%           the mean. * = FDR q <= 0.05.
% Figure 2: network x network paired t-statistics (sleepy - nsleepy);
%           * marks FDR q <= 0.05.

net_names = string(net_names(:));
use_nets = use_nets(:)';
nU = numel(use_nets);
n_nodes = size(z_ns, 1);
nsub = size(z_ns, 3);
upper = triu(true(n_nodes), 1);
zs_ns = reshape(z_ns, n_nodes * n_nodes, nsub);
zs_sl = reshape(z_sl, n_nodes * n_nodes, nsub);

if ~exist(out_dir, 'dir')
    mkdir(out_dir);
end

%% Figure 1: paired within-network connectivity
ncol = min(nU, 5);
nrow = ceil(nU / ncol);
fig1 = figure('Color', 'w', 'Position', [100 100 220 * ncol, 260 * nrow + 60]);
tl = tiledlayout(fig1, nrow, ncol, 'TileSpacing', 'compact');
for k = 1:nU
    i = use_nets(k);
    in_i = net_idx(:) == i;
    idx = find((in_i & in_i') & upper);
    v_ns = tanh(mean(zs_ns(idx, :), 1))';
    v_sl = tanh(mean(zs_sl(idx, :), 1))';

    ax = nexttile(tl);
    hold(ax, 'on');
    for s = 1:nsub
        plot(ax, [1 2], [v_ns(s) v_sl(s)], '-', 'Color', [0.75 0.75 0.75]);
    end
    plot(ax, ones(nsub, 1), v_ns, 'o', 'MarkerFaceColor', [0.2 0.5 0.8], 'MarkerEdgeColor', 'none');
    plot(ax, 2 * ones(nsub, 1), v_sl, 'o', 'MarkerFaceColor', [0.85 0.3 0.2], 'MarkerEdgeColor', 'none');
    plot(ax, [1 2], [tanh(mean(atanh(v_ns))) tanh(mean(atanh(v_sl)))], 'k-', 'LineWidth', 2.5);
    xlim(ax, [0.5 2.5]);
    xticks(ax, [1 2]);
    xticklabels(ax, {'nsleepy', 'sleepy'});
    title(ax, char(net_names(i)));

    row = find(T.network1 == net_names(i) & T.network2 == net_names(i), 1);
    if ~isempty(row) && T.q_bh(row) <= 0.05
        yl = ylim(ax);
        text(ax, 1.5, yl(2), '*', 'HorizontalAlignment', 'center', ...
            'VerticalAlignment', 'top', 'FontSize', 20);
    end
    box(ax, 'off');
end
ylabel(tl, 'Mean within-network r (per subject)');
print(fig1, fullfile(out_dir, 'fig_within_network_paired.png'), '-dpng', '-r300');

%% Figure 2: network-pair paired t-statistics
pos = zeros(numel(net_names), 1);
pos(use_nets) = 1:nU;
tmat = nan(nU);
sig = false(nU);
for r = 1:height(T)
    i = pos(find(net_names == T.network1(r), 1));
    j = pos(find(net_names == T.network2(r), 1));
    if i == 0 || j == 0
        continue
    end
    tmat(i, j) = T.t(r);
    tmat(j, i) = T.t(r);
    sig(i, j) = T.q_bh(r) <= 0.05;
    sig(j, i) = sig(i, j);
end

fig2 = figure('Color', 'w', 'Position', [150 150 680 600]);
ax = axes(fig2);
lim = max(abs(tmat(:)), [], 'omitnan');
if isempty(lim) || isnan(lim) || lim == 0
    lim = 1;
end
imagesc(ax, tmat, 'AlphaData', ~isnan(tmat), [-lim lim]);
cmap = [linspace(0, 1, 32)' linspace(0, 1, 32)' ones(32, 1); ...
        ones(32, 1) linspace(1, 0, 32)' linspace(1, 0, 32)'];
colormap(ax, cmap);
cb = colorbar(ax);
ylabel(cb, 't (sleepy - nsleepy)');
axis(ax, 'square');
labels = cellstr(net_names(use_nets));
xticks(ax, 1:nU); xticklabels(ax, labels); xtickangle(ax, 45);
yticks(ax, 1:nU); yticklabels(ax, labels);
title(ax, 'Paired t by network pair (* = FDR q <= 0.05)');
hold(ax, 'on');
[si, sj] = find(sig);
for m = 1:numel(si)
    text(ax, sj(m), si(m), '*', 'HorizontalAlignment', 'center', ...
        'VerticalAlignment', 'middle', 'FontSize', 16);
end
print(fig2, fullfile(out_dir, 'fig_network_pair_tstats.png'), '-dpng', '-r300');

fprintf('Figures saved in %s\n', out_dir);
end
