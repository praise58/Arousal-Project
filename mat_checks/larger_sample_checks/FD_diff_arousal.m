%% T-test for FD difference across arousal conditions

addpath(genpath("C:\Users\tempu\Arousal-Project\ooda\claude"))

root = fullfile("\\smb.researchdata.illinois.edu", "illinois-las-psych-gratton");
pc_root = fullfile("C:\Users", "tempu", "Arousal-Project");

top_folder = fullfile(root, "iNetworks", "Nifti", "derivatives", "preproc_fmriprep-24.1.1");
pm_folder = fullfile('\\smb.researchdata.illinois.edu', 'illinois-las-psych-gratton', 'networks-pm', 'replica', 'pm', 'derivatives', 'fmriprep-24.1.1');

nsleepy_run_T = readtable(fullfile(pc_root, "adj_mat", "larger_sample_adj-mat", "full_nsleepy_FCPreProc.csv"));
sleepy_run_T = readtable(fullfile(pc_root, "adj_mat", "larger_sample_adj-mat", "full_sleepy_FCPreProc.csv"));

conds = {nsleepy_run_T, sleepy_run_T};
cond_names = {'nsleepy', 'sleepy'}; 

% For nsleepy and then sleepy conditions:
for i = 1:2
    cond = conds{i};
    fprintf('Loop %d: height(cond) = %d\n', i, height(cond));
    run_n = size(cond, 1);
    
    subjects = cond.subject;
    tasks = 'rest';
    sessions = cond.session;
    sessions = cellstr(string(sessions));
    runs = cond.run;
    runs = compose("%02d", runs);
    runs = cellstr(string(runs));

    fFDs = [];

    % For each table
    for j = 1:run_n

            sub = subjects{j};
            sess = sessions{j};
            run = runs{j};
    
            % FOLDER NAMES
            subj_F = ['sub-' sub];
            sess_F = ['ses-' sess];
            fname = [subj_F '_' sess_F '_task-rest_run-' run '_desc-fFD.txt'];
    
            % This is the motion data... now I will put it in a table.
            if ~strcmp(sub, 'PM01') && ~strcmp(sub, 'sub-1')
                run_fFD = readmatrix(fullfile(top_folder, subj_F, sess_F, "func", "FD_outputs", fname));
                run_fFD(1,:) = [];
            else
                fname = ['sub-1_' sess_F '_task-resting_desc-fFD.txt'];
                run_fFD = readmatrix(fullfile(pm_folder, 'sub-1', sess_F, 'func', 'FD_outputs', fname));
                run_fFD(1,:) = [];
            end

            mean_fFD = mean(run_fFD);
            fFDs = [fFDs; mean_fFD];

    end
    cond.avg_fFD = fFDs;
    sF = fullfile(pc_root, 'mat_checks', 'larger_sample_checks');
    sFname = [cond_names{i} '_runs_fFD.csv'];
    sfull = fullfile(sF, sFname);

    writetable(cond, sfull)
end

% go to the FD_diff_between_arousal.ipynb for the t-test for nsleepy vs. sleepy
