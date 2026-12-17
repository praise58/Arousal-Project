function net_idx = ooda_node_networks(atlas_params, ref)
% ooda_node_networks  Network number (1..14) for every node, in the matrices' node order.
%
%   net_idx = ooda_node_networks(atlas_params, ref)
%
%   atlas_params  from atlas_params_v3.mat
%   ref           n x n reference correlation matrix (e.g. mean of all subjects, raw r)
%
% atlas_params.mods lists node numbers for each network, but it is not obvious
% whether those numbers refer to the matrices' own node order or to the
% network-sorted order (atlas_params.sorti). This tries both and keeps the one
% where nodes in the same network are more strongly correlated than nodes in
% different networks, and prints which one it picked.

n = atlas_params.num_rois;
nnet = numel(atlas_params.mods);
A = zeros(n, 1);   % mods used directly
B = zeros(n, 1);   % mods mapped through sorti
for i = 1:nnet
    A(atlas_params.mods{i}) = i;
    B(atlas_params.sorti(atlas_params.mods{i})) = i;
end

sA = contrast(ref, A);
sB = contrast(ref, B);
fprintf('Network labels check (within minus between r): direct = %.4f, via sorti = %.4f\n', sA, sB);
if sA >= sB
    net_idx = A;
    fprintf('Using mods directly as node order.\n');
else
    net_idx = B;
    fprintf('Using mods mapped through sorti.\n');
end
if abs(sA - sB) < 0.005
    warning('The two node-order interpretations score almost the same; double-check the network labels.');
end
end

function s = contrast(M, lab)
if any(lab == 0)
    s = -Inf;
    return
end
n = size(M, 1);
same = (lab == lab') & ~eye(n);
other = ~same & ~eye(n);
s = mean(M(same)) - mean(M(other));
end
