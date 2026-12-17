function T = ooda_within_person_ttests(varargin)
% ooda_within_person_ttests  Single-participant (n = 1) network-level t-tests.
%
% For each participant, and each network pair (13 networks, Unassigned left out):
%   1. build one matrix per run and Fisher-z transform it,
%   2. take the mean FC of the network pair in each run,
%   3. compare that participant's sleepy runs with their nsleepy runs using a
%      Welch two-sample t-test (runs are the observations; run counts may differ),
%   4. correct across network pairs within the participant (Benjamini-Hochberg).
%
% Output (in outDir):
%   within_person_network_ttests_all.csv   one row per participant x network pair
%   within_person_summary.csv              one row per participant
%   fig_<subject>_network_pair_tstats.png  t-statistic matrix per participant
%
% Needs base MATLAB only. R is NOT needed for this.
%
% Examples:
%   ooda_within_person_ttests('loc', 'home')
%   ooda_within_person_ttests('loc', 'lab', 'subjects', ["INET016"; "INET026"])

p = inputParser;
addParameter(p, 'loc', 'lab', @(x) any(strcmpi(string(x), ["home", "lab"])));
addParameter(p, 'minFramesPerRun', 100, @isnumeric);
addParameter(p, 'minRunsPerCondition', 2, @isnumeric);
addParameter(p, 'subjects', strings(0, 1), @(x) isstring(x) || iscellstr(x));
addParameter(p, 'makeFigures', true, @islogical);
addParameter(p, 'outDir', '', @(x) ischar(x) || isstring(x));
parse(p, varargin{:});
o = p.Results;

P = ooda_paths(o.loc);
fprintf('Location: %s   Root: %s\n', o.loc, P.root);

subjects = string(o.subjects(:));
if isempty(subjects)
    subjects = ooda_subjects();
end
if isempty(char(o.outDir))
    out_dir = fullfile(P.root, 'ooda', 'results_within_person_ttests');
else
    out_dir = char(o.outDir);
end
if ~exist(out_dir, 'dir')
    mkdir(out_dir);
end

n_nodes = 286;

%% ----- Atlas and networks -----
a = load(P.atlasFile);
atlas_params = a.atlas_params;
if atlas_params.num_rois ~= n_nodes
    error('atlas_params has %d ROIs, expected %d.', atlas_params.num_rois, n_nodes);
end
net_names = string(atlas_params.networks(:));
use_nets = setdiff(1:numel(net_names), find(strcmpi(net_names, "unassigned")));
nU = numel(use_nets);

% Node -> network labels, checked against the existing group-level matrices.
[r_ns, ~] = ooda_load_matrices(P.nsleepyRunDir, subjects, 'nsleepy', n_nodes);
[r_sl, ~] = ooda_load_matrices(P.sleepyRunDir, subjects, 'sleepy', n_nodes);
net_idx = ooda_node_networks(atlas_params, mean(cat(3, r_ns, r_sl), 3));
clear r_ns r_sl

%% ----- Network-pair blocks (upper triangle edges) -----
mask = triu(true(n_nodes), 1);
[ia, ib] = find(mask);
pos = zeros(numel(net_names), 1);
pos(use_nets) = 1:nU;
pa = zeros(n_nodes, 1);
valid = net_idx(:) > 0;
pa(valid) = pos(net_idx(valid));
ea = pa(ia);
eb = pa(ib);
keep = ea > 0 & eb > 0;
code = (min(ea, eb) - 1) * nU + max(ea, eb);
[ucode, ~, col] = unique(code(keep));
nb = numel(ucode);
cnt = accumarray(col, 1);
Bm = sparse(find(keep), col, 1 ./ cnt(col), numel(ia), nb);   % edge -> block mean
blk_lo = floor((ucode - 1) / nU) + 1;
blk_hi = mod(ucode - 1, nU) + 1;
name1 = net_names(use_nets(blk_lo));
name2 = net_names(use_nets(blk_hi));
pair_name = name1 + "-" + name2;

%% ----- Loop over participants -----
all_rows = table();
summary = table();
for s = 1:numel(subjects)
    sub = subjects(s);
    [M_ns, i_ns] = ooda_load_runs(find_corrmat_file(P.nsleepyRunDir, sub), n_nodes, o.minFramesPerRun);
    [M_sl, i_sl] = ooda_load_runs(find_corrmat_file(P.sleepyRunDir, sub), n_nodes, o.minFramesPerRun);
    n1 = size(M_ns, 3);
    n2 = size(M_sl, 3);
    fprintf('%s: nsleepy %d/%d runs kept, sleepy %d/%d runs kept\n', ...
        sub, n1, i_ns.nRuns, n2, i_sl.nRuns);
    if n1 < o.minRunsPerCondition || n2 < o.minRunsPerCondition
        warning('%s skipped: needs at least %d kept runs in each condition.', sub, o.minRunsPerCondition);
        summary = [summary; table(sub, n1, n2, 0, NaN, NaN, ...
            'VariableNames', {'subject', 'n_nsleepy_runs', 'n_sleepy_runs', 'n_blocks', 'n_sig_fdr05', 'n_sig_p05'})]; %#ok<AGROW>
        continue
    end

    X = block_means(ooda_fisher_z(M_ns), mask, Bm);   % nsleepy runs x blocks
    Y = block_means(ooda_fisher_z(M_sl), mask, Bm);   % sleepy runs x blocks
    [t, df, pv] = welch_t(X, Y);
    q = bh_fdr(pv(:));

    m_ns = tanh(mean(X, 1))';
    m_sl = tanh(mean(Y, 1))';
    rows = table(repmat(sub, nb, 1), name1, name2, pair_name, ...
        repmat(n1, nb, 1), repmat(n2, nb, 1), cnt, m_sl, m_ns, m_sl - m_ns, ...
        t(:), df(:), pv(:), q, q <= 0.05, ...
        'VariableNames', {'subject', 'network1', 'network2', 'network_pair', ...
        'n_nsleepy_runs', 'n_sleepy_runs', 'n_edges', 'sleepy_mean_r', 'nsleepy_mean_r', ...
        'sleepy_minus_nsleepy_r', 't', 'df', 'p', 'q_bh', 'significant_fdr05'});
    all_rows = [all_rows; rows]; %#ok<AGROW>
    summary = [summary; table(sub, n1, n2, nb, nnz(q <= 0.05), nnz(pv <= 0.05), ...
        'VariableNames', {'subject', 'n_nsleepy_runs', 'n_sleepy_runs', 'n_blocks', 'n_sig_fdr05', 'n_sig_p05'})]; %#ok<AGROW>

    if o.makeFigures
        plot_tmatrix(t, q, blk_lo, blk_hi, net_names(use_nets), ...
            fullfile(out_dir, sprintf('fig_%s_network_pair_tstats.png', sub)), ...
            sprintf('%s: sleepy vs nsleepy runs (%d vs %d)', sub, n2, n1));
    end
end

T = all_rows;
writetable(all_rows, fullfile(out_dir, 'within_person_network_ttests_all.csv'));
writetable(summary, fullfile(out_dir, 'within_person_summary.csv'));
fprintf('\nPer-participant network t-tests (Welch, runs as observations):\n');
disp(summary);
fprintf('Results in %s\n', out_dir);
end

%% ----- helpers -----
function f = find_corrmat_file(cond_dir, sub)
hits = dir(fullfile(cond_dir, ['sub-' char(sub)], '*_corrmat_Seitzman300.mat'));
if numel(hits) ~= 1
    error('%s: expected exactly 1 corrmat .mat file in %s, found %d.', sub, cond_dir, numel(hits));
end
f = fullfile(hits(1).folder, hits(1).name);
end

function BM = block_means(Z, mask, Bm)
% Mean edge value of every network-pair block, for each run.
k = size(Z, 3);
BM = zeros(k, size(Bm, 2));
for r = 1:k
    tmp = Z(:, :, r);
    BM(r, :) = full(tmp(mask)' * Bm);
end
end

function [t, df, p] = welch_t(X, Y)
% Welch t-test, sleepy (Y) minus nsleepy (X), one test per column.
n1 = size(X, 1);
n2 = size(Y, 1);
v1 = var(X, 0, 1) ./ n1;
v2 = var(Y, 0, 1) ./ n2;
se2 = v1 + v2;
t = (mean(Y, 1) - mean(X, 1)) ./ sqrt(se2);
df = se2 .^ 2 ./ (v1 .^ 2 ./ (n1 - 1) + v2 .^ 2 ./ (n2 - 1));
p = betainc(df ./ (df + t .^ 2), df ./ 2, 0.5);   % two-sided, base MATLAB
bad = se2 == 0 | ~isfinite(t);
t(bad) = NaN; df(bad) = NaN; p(bad) = NaN;
end

function q = bh_fdr(p)
p = p(:);
q = nan(size(p));
ok = ~isnan(p);
pv = p(ok);
m = numel(pv);
[ps, ord] = sort(pv);
qs = ps .* m ./ (1:m)';
qs = min(1, flipud(cummin(flipud(qs))));
tmp = zeros(m, 1);
tmp(ord) = qs;
q(ok) = tmp;
end

function plot_tmatrix(t, q, blk_lo, blk_hi, labels, file, ttl)
nU = numel(labels);
tmat = nan(nU);
sig = false(nU);
for b = 1:numel(t)
    tmat(blk_lo(b), blk_hi(b)) = t(b);
    tmat(blk_hi(b), blk_lo(b)) = t(b);
    sig(blk_lo(b), blk_hi(b)) = q(b) <= 0.05;
    sig(blk_hi(b), blk_lo(b)) = sig(blk_lo(b), blk_hi(b));
end
fig = figure('Color', 'w', 'Visible', 'off', 'Position', [150 150 680 600]);
ax = axes(fig);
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
lab = cellstr(labels);
xticks(ax, 1:nU); xticklabels(ax, lab); xtickangle(ax, 45);
yticks(ax, 1:nU); yticklabels(ax, lab);
title(ax, [ttl ' (* = FDR q <= 0.05)']);
hold(ax, 'on');
[si, sj] = find(sig);
for m = 1:numel(si)
    text(ax, sj(m), si(m), '*', 'HorizontalAlignment', 'center', ...
        'VerticalAlignment', 'middle', 'FontSize', 16);
end
print(fig, file, '-dpng', '-r200');
close(fig);
end
