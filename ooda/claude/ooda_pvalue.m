function result = ooda_pvalue(data_ns, data_sl, out_dir, opts)
% ooda_pvalue  Paired OODA permutation p-value (nsleepy vs sleepy), run through R.
%
%   result = ooda_pvalue(data_ns, data_sl, out_dir, opts)
%
%   data_ns, data_sl  n x n x nSubjects matrices (nsleepy, sleepy), SAME subject order
%   out_dir           results folder
%   opts (struct, all fields required):
%       numPerms           number of permutations (e.g. 1000)
%       seed               R random seed (e.g. 1)
%       rscript            path to Rscript ('/usr/local/bin/Rscript' on the lab Mac)
%       treeFunctionsFile  path to 'Tree Functions.R' ('' to skip)
%       oodaRFile          path to ooda_weighted_paired_permutation.R
%       runR               true = run R now; false = only write the files
%
% Columns 1..N of the R input are nsleepy (group 1), columns N+1..2N are sleepy
% (group 2). R randomly swaps the two conditions within each subject.

if ~exist(out_dir, 'dir')
    mkdir(out_dir);
end
n = size(data_ns, 1);
nsub = size(data_ns, 3);
if size(data_sl, 3) ~= nsub
    error('nsleepy and sleepy must have the same number of subjects.');
end

mask = triu(true(n), 1);
graph_col = zeros(nnz(mask), 2 * nsub);
for s = 1:nsub
    tmp = data_ns(:, :, s);
    graph_col(:, s) = tmp(mask);
    tmp = data_sl(:, :, s);
    graph_col(:, nsub + s) = tmp(mask);
end

stem = fullfile(out_dir, 'ooda_paired_nsleepy_vs_sleepy');
writematrix(graph_col, [stem '.txt'], 'Delimiter', 'tab');

% R wants forward slashes, also on Windows.
fwd = @(p) strrep(char(p), '\', '/');

rfile = [stem '.r'];
fid = fopen(rfile, 'wt');
fprintf(fid, 'if (!requireNamespace("HMPTrees", quietly = TRUE)) stop("HMPTrees is not installed in this R.")\n');
fprintf(fid, 'set.seed(%d)\n', opts.seed);
if ~isempty(opts.treeFunctionsFile)
    if isfile(opts.treeFunctionsFile)
        fprintf(fid, 'source("%s")\n', fwd(opts.treeFunctionsFile));
    else
        warning('Tree Functions file not found, skipping: %s', opts.treeFunctionsFile);
    end
end
fprintf(fid, 'library(HMPTrees)\n');
fprintf(fid, 'source("%s")\n', fwd(opts.oodaRFile));
fprintf(fid, 'data <- read.table("%s.txt")\n', fwd(stem));
fprintf(fid, 'numperms <- %d\n', opts.numPerms);
fprintf(fid, 'groupsize <- %d\n', nsub);
fprintf(fid, 'png("%s_mdsplot.png", width = 900, height = 800)\n', fwd(stem));
fprintf(fid, 'values <- permutationPvalue(data, numperms, groupsize, plot = TRUE, title = "OODA: nsleepy vs sleepy", labels = c("nsleepy", "sleepy"), enableMC = FALSE)\n');
fprintf(fid, 'dev.off()\n');
fprintf(fid, 'write.table(values$gstarG1, "%s_gstar_nsleepy.txt", sep = "\\t", col.names = FALSE, row.names = FALSE)\n', fwd(stem));
fprintf(fid, 'write.table(values$gstarG2, "%s_gstar_sleepy.txt", sep = "\\t", col.names = FALSE, row.names = FALSE)\n', fwd(stem));
fprintf(fid, 'write.table(values$pvalue, "%s_pvalue.txt", sep = "\\t", col.names = FALSE, row.names = FALSE)\n', fwd(stem));
fclose(fid);

result = struct('pvalue', NaN, 'rScript', rfile, 'ran', false);

if ~opts.runR
    fprintf('Wrote %s (R not run).\n', rfile);
    return
end
if nsub < 2
    warning('Only %d subject; skipping R.', nsub);
    return
end
if ~isfile(opts.oodaRFile)
    error('Cannot find the R file defining permutationPvalue: %s', opts.oodaRFile);
end

logfile = [stem '_R.log'];
fprintf('Running R (%d permutations) - this can take a while...\n', opts.numPerms);
status = ooda_run_r(opts.rscript, rfile, logfile);
if status ~= 0
    error('R failed (status %d). See the log: %s', status, logfile);
end

result.pvalue = readmatrix([stem '_pvalue.txt']);
result.ran = true;
fprintf('OODA permutation p-value = %.4f (%d permutations, %d subjects)\n', ...
    result.pvalue, opts.numPerms, nsub);
end
