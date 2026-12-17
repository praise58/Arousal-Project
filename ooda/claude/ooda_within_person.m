function T = ooda_within_person(varargin)
% ooda_within_person  One OODA test PER PARTICIPANT, using their individual runs.
%
% For each participant: build one 286 x 286 matrix per run (nsleepy runs and
% sleepy runs), treat each matrix as one object, and ask whether the set of
% sleepy-run matrices differs from the set of nsleepy-run matrices. The
% participants have different numbers of runs, so this is an UNPAIRED
% permutation test: run labels (sleepy / nsleepy) are shuffled across that
% person's pooled runs, keeping the group sizes, and the distance between the
% two mean trees is compared with its shuffled distribution.
% If a person has so few runs that all possible shuffles are fewer than
% numPerms, every shuffle is used (exact test).
%
% Output: one row per participant (CSV) with p and FDR q across participants
% (Benjamini-Hochberg), plus an MDS plot per participant from R.
%
% Examples:
%   ooda_within_person('loc', 'lab', 'numPerms', 20)    % quick test
%   ooda_within_person('loc', 'home')                   % full run, 1000 permutations
%   ooda_within_person('runR', false)                   % build the inputs only
%   ooda_within_person('subjects', ["INET016"; "INET026"])

p = inputParser;
addParameter(p, 'loc', 'lab', @(x) any(strcmpi(string(x), ["home", "lab"])));
addParameter(p, 'numPerms', 1000, @isnumeric);
addParameter(p, 'runR', true, @islogical);
addParameter(p, 'useFisherZ', false, @islogical);
addParameter(p, 'minFramesPerRun', 100, @isnumeric);
addParameter(p, 'minRunsPerCondition', 2, @isnumeric);
addParameter(p, 'subjects', strings(0, 1), @(x) isstring(x) || iscellstr(x));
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
    out_dir = fullfile(P.root, 'ooda', 'results_within_person');
else
    out_dir = char(o.outDir);
end
data_dir = fullfile(out_dir, 'run_data');
if ~exist(data_dir, 'dir')
    mkdir(data_dir);
end

n_nodes = 286;
mask = triu(true(n_nodes), 1);
nsub = numel(subjects);

run_rows = table();
man = table();
skipped = strings(0, 1);

%% ----- Build per-run matrices and one R input file per participant -----
for s = 1:nsub
    sub = subjects(s);
    f_ns = find_corrmat_file(P.nsleepyRunDir, sub);
    f_sl = find_corrmat_file(P.sleepyRunDir, sub);
    [M_ns, i_ns] = ooda_load_runs(f_ns, n_nodes, o.minFramesPerRun);
    [M_sl, i_sl] = ooda_load_runs(f_sl, n_nodes, o.minFramesPerRun);

    run_rows = [run_rows; ...
        run_table(sub, "nsleepy", i_ns); run_table(sub, "sleepy", i_sl)]; %#ok<AGROW>

    n1 = size(M_ns, 3);
    n2 = size(M_sl, 3);
    fprintf('%s: nsleepy %d/%d runs kept, sleepy %d/%d runs kept\n', ...
        sub, n1, i_ns.nRuns, n2, i_sl.nRuns);
    if n1 < o.minRunsPerCondition || n2 < o.minRunsPerCondition
        warning('%s skipped: needs at least %d kept runs in each condition.', sub, o.minRunsPerCondition);
        skipped(end + 1, 1) = sub; %#ok<AGROW>
        continue
    end

    if o.useFisherZ
        M_ns = ooda_fisher_z(M_ns);
        M_sl = ooda_fisher_z(M_sl);
    end

    % columns: nsleepy runs first, then sleepy runs
    graph_col = zeros(nnz(mask), n1 + n2);
    for k = 1:n1
        tmp = M_ns(:, :, k);
        graph_col(:, k) = tmp(mask);
    end
    for k = 1:n2
        tmp = M_sl(:, :, k);
        graph_col(:, n1 + k) = tmp(mask);
    end
    data_file = fullfile(data_dir, sprintf('%s_runs.txt', sub));
    writematrix(graph_col, data_file, 'Delimiter', 'tab');

    man = [man; table(sub, string(data_file), n1, n2, ...
        'VariableNames', {'subject', 'datafile', 'n_nsleepy', 'n_sleepy'})]; %#ok<AGROW>
end

writetable(run_rows, fullfile(out_dir, 'run_manifest_by_run.csv'));
if isempty(man)
    error('No participant had enough runs in both conditions.');
end
man_file = fullfile(out_dir, 'subjects_to_test.csv');
writetable(man, man_file, 'QuoteStrings', true);

%% ----- Write the R script -----
fwd = @(q) strrep(char(q), '\', '/');
res_file = fullfile(out_dir, 'ooda_within_person_R_results.csv');
rfile = fullfile(out_dir, 'ooda_within_person.r');

L = {};
L{end + 1} = 'if (!requireNamespace("HMPTrees", quietly = TRUE)) stop("HMPTrees is not installed in this R.")';
L{end + 1} = 'set.seed(1)';
if ~isempty(P.treeFile) && isfile(P.treeFile)
    L{end + 1} = sprintf('source("%s")', fwd(P.treeFile));
else
    warning('Tree Functions file not found, skipping: %s', P.treeFile);
end
L{end + 1} = 'library(HMPTrees)';
L = [L, r_function_lines()];
L{end + 1} = sprintf('numperms <- %d', o.numPerms);
L{end + 1} = sprintf('man <- read.csv("%s", stringsAsFactors = FALSE)', fwd(man_file));
L{end + 1} = sprintf('plot_dir <- "%s"', fwd(out_dir));
L{end + 1} = 'out <- data.frame()';
L{end + 1} = 'for (i in seq_len(nrow(man))) {';
L{end + 1} = '  sub <- man$subject[i]';
L{end + 1} = '  cat("Subject", sub, "\n"); flush.console()';
L{end + 1} = '  res <- tryCatch({';
L{end + 1} = '    data <- read.table(man$datafile[i])';
L{end + 1} = '    n1 <- man$n_nsleepy[i]';
L{end + 1} = '    r <- permP_unpaired(data, n1, numperms)';
L{end + 1} = '    plot_mds(data, n1, r, file.path(plot_dir, paste0(sub, "_mds.png")), sub)';
L{end + 1} = '    data.frame(subject = sub, obs_distance = r$obs, p = r$p, n_perms = r$nperm, exact = r$exact, error = "")';
L{end + 1} = '  }, error = function(e) {';
L{end + 1} = '    data.frame(subject = sub, obs_distance = NA, p = NA, n_perms = NA, exact = NA, error = conditionMessage(e))';
L{end + 1} = '  })';
L{end + 1} = '  out <- rbind(out, res)';
L{end + 1} = sprintf('  write.csv(out, "%s", row.names = FALSE)', fwd(res_file));
L{end + 1} = '}';

fid = fopen(rfile, 'wt');
for k = 1:numel(L)
    fprintf(fid, '%s\n', L{k});
end
fclose(fid);

T = man;
if ~o.runR
    fprintf('Wrote inputs and %s (R not run).\n', rfile);
    return
end

%% ----- Run R -----
logfile = fullfile(out_dir, 'ooda_within_person_R.log');
fprintf('Running R for %d participants (%d permutations each) - this can take a long time...\n', ...
    height(man), o.numPerms);
status = ooda_run_r(P.rscript, rfile, logfile);
if status ~= 0
    error('R failed (status %d). See the log: %s', status, logfile);
end

%% ----- Combine, correct across participants, save -----
R = readtable(res_file, 'TextType', 'string');
R.subject = string(R.subject);
T = outerjoin(man(:, {'subject', 'n_nsleepy', 'n_sleepy'}), R, 'Keys', 'subject', 'MergeKeys', true);
T = sortrows(T, 'subject');

T.q_bh = bh_fdr(T.p);
T.significant_fdr05 = T.q_bh <= 0.05;

% Smallest p-value that is even possible for this participant's run counts.
n_tot = T.n_nsleepy + T.n_sleepy;
total = round(exp(gammaln(n_tot + 1) - gammaln(T.n_nsleepy + 1) - gammaln(T.n_sleepy + 1)));
exact_use = total <= o.numPerms;
distinct = total ./ (1 + (T.n_nsleepy == T.n_sleepy));   % swapping the two groups gives the same distance
T.min_possible_p = 1 ./ (o.numPerms + 1) * ones(height(T), 1);
T.min_possible_p(exact_use) = 1 ./ distinct(exact_use);

writetable(T, fullfile(out_dir, 'ooda_within_person_results.csv'));
fprintf('\nPer-participant OODA (sleepy vs nsleepy runs):\n');
disp(T(:, {'subject', 'n_nsleepy', 'n_sleepy', 'p', 'q_bh', 'min_possible_p'}));
fprintf('%d of %d participants significant at FDR q <= 0.05. Results in %s\n', ...
    nnz(T.significant_fdr05), height(T), out_dir);
if ~isempty(skipped)
    fprintf('Skipped (too few runs): %s\n', strjoin(skipped, ', '));
end
end

%% ----- helpers -----
function f = find_corrmat_file(cond_dir, sub)
hits = dir(fullfile(cond_dir, ['sub-' char(sub)], '*_corrmat_Seitzman300.mat'));
if numel(hits) ~= 1
    error('%s: expected exactly 1 corrmat .mat file in %s, found %d.', sub, cond_dir, numel(hits));
end
f = fullfile(hits(1).folder, hits(1).name);
end

function t = run_table(sub, cond, info)
K = info.nRuns;
t = table(repmat(sub, K, 1), repmat(cond, K, 1), (1:K)', info.nGood, info.kept, ...
    'VariableNames', {'subject', 'condition', 'run_index', 'n_good_frames', 'kept'});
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

function L = r_function_lines()
% R code for the unpaired permutation test and the MDS plot.
L = { ...
'permP_unpaired <- function(data, n1, numPerms) {', ...
'  data <- as.data.frame(data)', ...
'  n <- ncol(data)', ...
'  g1 <- getMLEandLoglike(data[, 1:n1, drop = FALSE])$mleTree', ...
'  g2 <- getMLEandLoglike(data[, (n1 + 1):n, drop = FALSE])$mleTree', ...
'  obs <- sqrt(sum((g1 - g2)^2))', ...
'  dist_of <- function(idx) {', ...
'    a <- getMLEandLoglike(data[, idx, drop = FALSE])$mleTree', ...
'    b <- getMLEandLoglike(data[, -idx, drop = FALSE])$mleTree', ...
'    sqrt(sum((a - b)^2))', ...
'  }', ...
'  total <- choose(n, n1)', ...
'  tol <- obs * 1e-9', ...
'  if (total <= numPerms) {', ...
'    combos <- combn(n, n1)', ...
'    perm <- apply(combos, 2, dist_of)', ...
'    p <- sum(perm >= obs - tol) / total', ...
'    exact <- TRUE', ...
'  } else {', ...
'    perm <- replicate(numPerms, dist_of(sample.int(n, n1)))', ...
'    p <- (1 + sum(perm >= obs - tol)) / (numPerms + 1)', ...
'    exact <- FALSE', ...
'  }', ...
'  list(p = p, obs = obs, nperm = length(perm), exact = exact, gstar1 = g1, gstar2 = g2)', ...
'}', ...
'plot_mds <- function(data, n1, r, file, title) {', ...
'  n <- ncol(data)', ...
'  M <- cbind(as.matrix(data), r$gstar1, r$gstar2)', ...
'  loc <- cmdscale(dist(t(M)), k = 2)', ...
'  png(file, width = 800, height = 700)', ...
'  plot(loc, xlab = "MDS 1", ylab = "MDS 2", main = title, col = c(rep("blue", n1), rep("red", n - n1), "blue", "red"), pch = c(rep(16, n), 17, 17), cex = c(rep(1, n), 2, 2))', ...
'  legend("bottomright", c("nsleepy", "sleepy"), pch = 16, col = c("blue", "red"))', ...
'  dev.off()', ...
'}' };
end
