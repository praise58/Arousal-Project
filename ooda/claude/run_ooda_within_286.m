function run_ooda_within_286(varargin)
% run_ooda_within_286  Within-subject OODA, nsleepy vs sleepy, 286-node matrices.
%
% Uses precomputed per-subject correlation matrices (each built from the
% first 5 minutes of good data).
% Steps: load -> Fisher z -> network t-tests -> figures -> paired block
% permutation test -> OODA p-value (R).
%
% Examples:
%   run_ooda_within_286('loc', 'lab', 'numPerms', 10)   % quick test at the lab
%   run_ooda_within_286('loc', 'home')                  % full run at home
%   run_ooda_within_286('runR', false)                  % everything except R
%   run_ooda_within_286('useFisherZForOODA', true)      % OODA + block test on Fisher z
%   run_ooda_within_286('dropUnassignedNodes', true)    % also drop Unassigned nodes from OODA

p = inputParser;
addParameter(p, 'loc', 'lab', @(x) any(strcmpi(string(x), ["home", "lab"])));
addParameter(p, 'numPerms', 1000, @isnumeric);
addParameter(p, 'runR', true, @islogical);
addParameter(p, 'useFisherZForOODA', false, @islogical);
addParameter(p, 'dropUnassignedNodes', false, @islogical);
addParameter(p, 'outDir', '', @(x) ischar(x) || isstring(x));
parse(p, varargin{:});
o = p.Results;

%% ----- Paths: everything is built from the root chosen by 'loc' -----
P = ooda_paths(o.loc);
fprintf('Location: %s   Root: %s\n', o.loc, P.root);

if isempty(char(o.outDir))
    out_dir = P.outDir;
else
    out_dir = char(o.outDir);
end
if ~exist(out_dir, 'dir')
    mkdir(out_dir);
end

%% ----- Subjects: 17 INET + PM01 (18 subjects). HARD-CODED, CHANGE WHEN NEEDED. -----
subjects = ["INET016"; "INET026"; "INET032"; "INET036"; "INET046"; "INET058"; ...
            "INET061"; "INET065"; "INET071"; "INET072"; "INET077"; "INET080"; ...
            "INET083"; "INET087"; "INET140"; "INET158"; "INET160"];

n_nodes = 286;

%% ----- Atlas -----
a = load(P.atlasFile);
atlas_params = a.atlas_params;
if atlas_params.num_rois ~= n_nodes
    error('atlas_params has %d ROIs, expected %d.', atlas_params.num_rois, n_nodes);
end
net_names = string(atlas_params.networks(:));

% Networks to analyze: all except Unassigned (13 networks).
unassigned = find(strcmpi(net_names, "unassigned"));
use_nets = setdiff(1:numel(net_names), unassigned);
fprintf('Analysing %d networks: %s\n', numel(use_nets), strjoin(net_names(use_nets), ', '));

%% ----- Load matrices (raw r) -----
[r_ns, man_ns] = ooda_load_matrices(P.nsleepyDir, subjects, 'nsleepy', n_nodes);
[r_sl, man_sl] = ooda_load_matrices(P.sleepyDir, subjects, 'sleepy', n_nodes);
writetable([man_ns; man_sl], fullfile(out_dir, 'run_manifest.csv'));

%% ----- Node -> network labels (original matrix order) -----
ref = mean(cat(3, r_ns, r_sl), 3);
net_idx = ooda_node_networks(atlas_params, ref);

%% ----- Fisher z -----
z_ns = ooda_fisher_z(r_ns);
z_sl = ooda_fisher_z(r_sl);

%% ----- 1. Network-level t-tests (Fisher z) -----
T = ooda_network_ttests(z_ns, z_sl, net_idx, net_names, use_nets, out_dir);

%% ----- 2. Figures -----
ooda_figures(z_ns, z_sl, net_idx, net_names, use_nets, T, out_dir);

%% ----- Data scale for the block test and OODA -----
if o.useFisherZForOODA
    data_ns = z_ns;  data_sl = z_sl;  scale = 'fisher_z';
else
    data_ns = r_ns;  data_sl = r_sl;  scale = 'raw_r';
end
writelines(string(scale), fullfile(out_dir, 'ooda_analysis_scale.txt'));

%% ----- 3. Paired block permutation test -----
B = ooda_block_permutation_paired(data_ns, data_sl, net_idx, net_names, ...
    use_nets, o.numPerms, 1, out_dir);

%% ----- 4. OODA permutation p-value (R) -----
if o.dropUnassignedNodes
    keep_nodes = ismember(net_idx, use_nets);
    data_ns = data_ns(keep_nodes, keep_nodes, :);
    data_sl = data_sl(keep_nodes, keep_nodes, :);
    fprintf('OODA uses %d of %d nodes (Unassigned dropped).\n', nnz(keep_nodes), n_nodes);
end

ro = struct('numPerms', o.numPerms, 'seed', 1, 'rscript', P.rscript, ...
    'treeFunctionsFile', P.treeFile, 'oodaRFile', P.oodaRFile, 'runR', o.runR);
result = ooda_pvalue(data_ns, data_sl, out_dir, ro);

save(fullfile(out_dir, 'ooda_inputs.mat'), 'r_ns', 'r_sl', 'subjects', 'net_idx', ...
    'use_nets', 'scale', 'T', 'B', 'result');
fprintf('Done. Results in %s\n', out_dir);
end
