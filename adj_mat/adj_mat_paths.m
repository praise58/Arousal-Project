function P = adj_mat_paths(location)
% ooda_paths  All file locations for the OODA analysis, chosen by where you are.
%
%   P = adj_mat_paths('lab')    % lab / Mac with the /Volumes mount (default)
%   P = adj_mat_paths('home')   % home computer, root C:\Users\tempu\Arousal-Project
%
% Everything is built from P.root, so changing location changes every path.


if nargin < 1 || isempty(location)
    location = 'lab';
end

switch lower(char(location))
    case 'lab'
        P.root     = '/Volumes/illinois-las-psych-gratton/member_directories/praisek2/Arousal-Project';
        P.rscript  = '/usr/local/bin/Rscript';
        P.treeFile = '/Volumes/illinois-las-psych-gratton/Scripts/Scripts_general/OODA/Tree Functions.R';
        atlas_params = load("/Volumes/illinois-las-psych-gratton/member_directories/praisek2/Arousal-Project/brain_masks/atlas_params_v3.mat");
        P.atlas_params = atlas_params.atlas_params;
        roi_data = load("/Volumes/illinois-las-psych-gratton/member_directories/praisek2/Arousal-Project/brain_masks/group_mask_v3.mat"); %vox by 1
        P.roi_data = roi_data.group_mask;

    case 'home'
        P.root     = 'C:\Users\tempu\Arousal-Project';
        P.rscript  = 'C:\Program Files (x86)\R\R-4.6.2\bin\Rscript.exe';
        P.treeFile = fullfile(P.root, 'toolbox', 'ooda_scripts', 'Tree Functions.R');
        atlas_params = load("C:\Users\tempu\Arousal-Project\brain_masks\atlas_params_v3.mat");
        P.atlas_params = atlas_params.atlas_params;
        roi_data = load("C:\Users\tempu\Arousal-Project\brain_masks\group_mask_v3.mat"); %vox by 1
        P.roi_data = roi_data.group_mask;
    otherwise
        error('location must be ''lab'' or ''home''.');
end

P.adjRoot     = fullfile(P.root, 'adj_mat', 'larger_sample_adj-mat');


end
