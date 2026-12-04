function P = ooda_paths(location)
% ooda_paths  All file locations for the OODA analysis, chosen by where you are.
%
%   P = ooda_paths('lab')    % lab / Mac with the /Volumes mount (default)
%   P = ooda_paths('home')   % home computer, root C:\Users\tempu\Arousal-Project
%
% Everything is built from P.root, so changing location changes every path.
% The other ooda_* functions get their paths from this one (via the runner).

if nargin < 1 || isempty(location)
    location = 'lab';
end

switch lower(char(location))
    case 'lab'
        P.root     = '/Volumes/illinois-las-psych-gratton/member_directories/praisek2/Arousal-Project';
        P.rscript  = '/usr/local/bin/Rscript';
        P.treeFile = '/Volumes/illinois-las-psych-gratton/Scripts/Scripts_general/OODA/Tree Functions.R';
    case 'home'
        P.root     = 'C:\Users\tempu\Arousal-Project';
        P.rscript  = 'C:\Program Files (x86)\R\R-4.6.2\bin\Rscript.exe';   % must be on the Windows PATH; otherwise give the full path
        P.treeFile = fullfile(P.root, 'toolbox', 'ooda_scripts', 'Tree Functions.R');
    otherwise
        error('location must be ''lab'' or ''home''.');
end

P.adjRoot     = fullfile(P.root, 'adj_mat', 'larger_sample_adj-mat');
P.nsleepyDir = fullfile(P.adjRoot, 'within_nsleepy_corrmats_Seitzman300_allruns');
P.sleepyDir  = fullfile(P.adjRoot, 'within_sleepy_corrmats_Seitzman300_allruns');
P.atlasFile   = fullfile(P.root, 'brain_masks', 'atlas_params_v3.mat');
P.oodaRFile   = fullfile(P.root, 'ooda', 'ooda_weighted_paired_permutation.R');
P.outDir      = fullfile(P.root, 'ooda', 'results_within_sleepy_vs_nsleepy');
end
