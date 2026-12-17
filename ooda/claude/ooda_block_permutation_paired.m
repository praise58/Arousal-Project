function B = ooda_block_permutation_paired(data_ns, data_sl, net_idx, net_names, use_nets, num_perms, seed, out_dir)
% ooda_block_permutation_paired  Paired (sign-flip) block permutation test.
%
%   B = ooda_block_permutation_paired(data_ns, data_sl, net_idx, net_names, ...
%                                     use_nets, num_perms, seed, out_dir)
%
%   data_ns, data_sl  n x n x nSubjects matrices (nsleepy, sleepy), same subject order
%   net_idx           n x 1 network number for each node
%   net_names         all network names
%   use_nets          network numbers to include
%   num_perms         number of permutations (e.g. 1000)
%   seed              random seed
%   out_dir           results folder
%
% A "block" is one network pair (including within-network), using each edge once
% (upper triangle). Statistic per block = mean over its edges of |mean difference|,
% where difference = sleepy - nsleepy averaged over subjects.
% Null: each permutation randomly flips the sign of every subject's difference
% matrix (equivalent to swapping that subject's two conditions).
% p = (number of permutations >= observed + 1) / (num_perms + 1); BH-FDR across blocks.

net_names = string(net_names(:));
n = size(data_ns, 1);
nsub = size(data_ns, 3);
if any(net_idx(:) < 1)
    error('net_idx has nodes without a network.');
end

[ra, ca] = find(triu(true(n), 1));
pos = zeros(numel(net_names), 1);
pos(use_nets) = 1:numel(use_nets);
pa = pos(net_idx(ra));
pb = pos(net_idx(ca));
keep = pa > 0 & pb > 0;
ra = ra(keep);  ca = ca(keep);
lo = min(pa(keep), pb(keep));
hi = max(pa(keep), pb(keep));
[pairs, ~, g] = unique([lo hi], 'rows');
nblocks = size(pairs, 1);
E = numel(g);

lin = sub2ind([n n], ra, ca);
D = zeros(nsub, E);
for s = 1:nsub
    d = data_sl(:, :, s) - data_ns(:, :, s);
    D(s, :) = d(lin)';
end

cnt = accumarray(g, 1);
W = sparse((1:E)', g, 1 ./ cnt(g), E, nblocks);   % averages edges within a block

obs_edge = mean(D, 1);
obs_abs = abs(obs_edge) * W;
obs_signed = obs_edge * W;

rng(seed);
perm_abs = zeros(num_perms, nblocks);
for k = 1:num_perms
    sgn = 2 * (rand(nsub, 1) > 0.5) - 1;
    md = (sgn' * D) / nsub;
    perm_abs(k, :) = abs(md) * W;
end

p = ((sum(perm_abs >= obs_abs, 1) + 1) / (num_perms + 1))';
z = ((obs_abs - mean(perm_abs, 1)) ./ std(perm_abs, 0, 1))';
q = bh_fdr(p);

nm1 = net_names(use_nets(pairs(:, 1)));
nm2 = net_names(use_nets(pairs(:, 2)));
B = table(nm1(:), nm2(:), nm1(:) + "-" + nm2(:), cnt, obs_abs', obs_signed', z, p, q, q <= 0.05, ...
    'VariableNames', {'network1', 'network2', 'network_pair', 'n_edges', ...
                      'mean_abs_diff', 'mean_signed_diff_sleepy_minus_nsleepy', ...
                      'perm_z', 'p', 'q_bh', 'significant_fdr05'});
B = sortrows(B, 'p', 'ascend');

if ~exist(out_dir, 'dir')
    mkdir(out_dir);
end
writetable(B, fullfile(out_dir, 'block_permutation_paired_results.csv'));
fprintf('Block permutation (%d perms, %d subjects): %d of %d blocks significant at FDR q <= 0.05.\n', ...
    num_perms, nsub, nnz(B.significant_fdr05), height(B));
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
