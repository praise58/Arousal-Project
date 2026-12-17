function run_ooda_between_pd_conditions(varargin)
% run_ooda_between_pd_conditions
%
% Between-subject arousal OODA in PD: "Sleepy PD" vs "Alert PD".
%
% Replicates the trait-like arousal grouping from the methods:
%   SSS > 4 = sleepy data
%   SSS < 4 = alert data
%   participants with >sleepyGroupMinutes of sleepy data are Sleepy
%   all remaining participants with >minFrames of alert data are Alert
%
% Uses sleep_rating sleep scoring with bold_sleep notes as fallback for missing SSS.
%
% Example:
%   run_ooda_between_pd_conditions( ...
%       'getConfigPath', '/path/to/get_config.m')

%{ 
run_ooda_between_pd_conditions('sleepTable','${INPUT}/sleep_table_adjudicated.csv',
'groupTable','${INPUT}/PM_DemogClinInfo_Deidentified_06022026.csv',
'outRoot','${OUTPUT}',
'getConfigPath','${REPO}/get_config.m',
'treeFunctionsFile','${CODE}/utilities/Tree Functions.R',
'runR',false,
'numPerms',1000,
'minFrames',375,
'sleepyGroupMinutes',10,
'capFrames',0,
'useFisherZ',true,
'excludeSubjects',{'PM25040','PM24031','PM25050','PM25060'});"
%} 

opts = parse_inputs(varargin{:});

script_dir  = fileparts(mfilename('fullpath')); % full path of the curr script
utilities_dir = fullfile(script_dir, 'utilities'); % toolbox
arousal_dir = fileparts(fileparts(script_dir)); 
default_sleep_table = fullfile(arousal_dir, 'QC', 'sleep_table_adjudicated.csv');
default_group_table = fullfile('/projects/illinois/las/psych/cgratton/PD/Nifti/derivatives/QC', ...
    'PM_DemogClinInfo_Deidentified_06022026.csv');

if isempty(opts.sleepTable),   opts.sleepTable  = cluster_path(default_sleep_table); end
if isempty(opts.groupTable),   opts.groupTable  = cluster_path(default_group_table); end
if isempty(opts.outRoot),      opts.outRoot     = cluster_path(script_dir);          end
if isempty(opts.treeFunctionsFile)
    %Switch to my path
    opts.treeFunctionsFile = '/projects/illinois/las/psych/cgratton/Scripts/Scripts_general/OODA/Tree Functions.R';
end
opts.sleepTable        = cluster_path(opts.sleepTable);
opts.groupTable        = cluster_path(opts.groupTable);
opts.outRoot           = cluster_path(opts.outRoot);
opts.treeFunctionsFile = cluster_path(opts.treeFunctionsFile);

setup_config_path(opts.getConfigPath);
addpath(fileparts(script_dir));
addpath(script_dir);
addpath(utilities_dir);

if ~isfile(opts.sleepTable)
    error('Missing sleep table: %s', opts.sleepTable);
end
if ~isfile(opts.groupTable)
    error('Missing group table: %s', opts.groupTable);
end

atlas_params = atlas_parameters_GrattonLab('Seitzman300', opts.atlasDir);

% -------------------------------------------------------------------------
% Load sleep table, filter to TP1 PD subjects
% -------------------------------------------------------------------------
sleep_table = readtable(opts.sleepTable, 'TextType', 'string');
sleep_table = normalize_sleep_table(sleep_table);
sleep_table = filter_tp1_rows(sleep_table);
sleep_table = filter_pd_subjects(sleep_table, opts.groupTable);
if ~isempty(opts.excludeSubjects)
    exclude_subjects = normalize_pm_id(opts.excludeSubjects);
    before_n = height(sleep_table);
    before_sub = numel(unique(sleep_table.subject));
    sleep_table = sleep_table(~ismember(sleep_table.subject, exclude_subjects), :);
    fprintf('Manual exclusion: removed %d rows; kept %d/%d subjects. Excluded: %s\n', ...
        before_n - height(sleep_table), numel(unique(sleep_table.subject)), before_sub, ...
        strjoin(cellstr(exclude_subjects), ', '));
end
fprintf('Sleep table: %d rows across %d PD subjects\n', ...
    height(sleep_table), numel(unique(sleep_table.subject)));

% -------------------------------------------------------------------------
% Assign condition per run using sleep_rating + bold_sleep fallback
% -------------------------------------------------------------------------
rule = struct('scoreColumn', "sleep_rating", 'alertScores', 1:3, 'sleepyScores', 5:7);
sleep_table.condition = assign_methods_condition(sleep_table, rule);

% -------------------------------------------------------------------------
% For each subject, count available frames per condition
% -------------------------------------------------------------------------
out_dir = fullfile(opts.outRoot, 'between_PD_sleepy_vs_alert_methods');
if ~exist(out_dir, 'dir'), mkdir(out_dir); end

subjects = unique(sleep_table.subject, 'stable');

alert_data    = {};
sleepy_data   = {};
alert_subs    = strings(0,1);
sleepy_subs   = strings(0,1);
manifest      = table();
assignment_table = table('Size', [0 7], ...
    'VariableTypes', {'string','string','double','double','double','double','double'}, ...
    'VariableNames', {'subject','assigned_group','alert_minutes','sleepy_minutes', ...
    'assigned_minutes','min_required_minutes','sleepy_group_threshold_minutes'});

for s = 1:numel(subjects)
    sub = subjects(s);
    cfg = get_config(char(sub));

    sub_rows     = sleep_table(sleep_table.subject == sub, :);
    alert_rows   = sub_rows(sub_rows.condition == "alert",  :);
    sleepy_rows  = sub_rows(sub_rows.condition == "sleepy", :);

    % Count frames for each condition (no cap yet)
    alert_frames  = count_condition_frames(cfg, sub, alert_rows);
    sleepy_frames = count_condition_frames(cfg, sub, sleepy_rows);
    alert_minutes  = frames_to_minutes(alert_frames);
    sleepy_minutes = frames_to_minutes(sleepy_frames);

    has_alert = alert_frames > opts.minFrames;
    % The Sleepy-vs-Alert participant grouping threshold is separate from
    % the minimum amount of usable data required to form an Alert matrix.
    % This permits the requested rule: >10 Sleepy minutes = Sleepy;
    % otherwise use the participant's Alert data when sufficient.
    has_sleepy = sleepy_minutes > opts.sleepyGroupMinutes;

    if has_sleepy
        [mat, used] = load_corrmat_capped(cfg, sub, sleepy_rows, char(rule.scoreColumn), opts.capFrames);
        if isempty(mat), continue, end
        sleepy_data{end+1}  = mat; %#ok<AGROW>
        sleepy_subs(end+1,1) = sub; %#ok<AGROW>
        manifest = [manifest; make_manifest_rows(sub, "sleepy", used)]; %#ok<AGROW>
        assignment_table = [assignment_table; make_assignment_row(sub, "Sleepy", ...
            alert_minutes, sleepy_minutes, sleepy_minutes, ...
            opts.sleepyGroupMinutes, opts.sleepyGroupMinutes)]; %#ok<AGROW>
        fprintf('  Sleepy group: %s (%d sleepy frames)\n', char(sub), sleepy_frames);

    elseif has_alert
        [mat, used] = load_corrmat_capped(cfg, sub, alert_rows, char(rule.scoreColumn), opts.capFrames);
        if isempty(mat), continue, end
        alert_data{end+1}  = mat; %#ok<AGROW>
        alert_subs(end+1,1) = sub; %#ok<AGROW>
        manifest = [manifest; make_manifest_rows(sub, "alert", used)]; %#ok<AGROW>
        assignment_table = [assignment_table; make_assignment_row(sub, "Alert/Awake", ...
            alert_minutes, sleepy_minutes, alert_minutes, ...
            frames_to_minutes(opts.minFrames), opts.sleepyGroupMinutes)]; %#ok<AGROW>
        fprintf('  Alert  group: %s (%d alert frames)\n', char(sub), alert_frames);

    else
        assignment_table = [assignment_table; make_assignment_row(sub, "Excluded", ...
            alert_minutes, sleepy_minutes, max(alert_minutes, sleepy_minutes), ...
            frames_to_minutes(opts.minFrames), opts.sleepyGroupMinutes)]; %#ok<AGROW>
        fprintf('  EXCLUDED %s: insufficient data (alert=%d, sleepy=%d frames, need >%d)\n', ...
            char(sub), alert_frames, sleepy_frames, opts.minFrames);
    end
end

n_alert  = numel(alert_subs);
n_sleepy = numel(sleepy_subs);
fprintf('\nBetween arousal groups: %d alert, %d sleepy subjects.\n', n_alert, n_sleepy);

writetable(assignment_table, fullfile(out_dir, 'subject_arousal_minutes.csv'));
plot_group_assignment_minutes(assignment_table, out_dir, n_sleepy, n_alert, ...
    opts.sleepyGroupMinutes, frames_to_minutes(opts.minFrames));
plot_arousal_minutes_histograms(assignment_table, out_dir, ...
    opts.sleepyGroupMinutes, frames_to_minutes(opts.minFrames));

if n_alert == 0 || n_sleepy == 0
    warning('run_ooda_between_pd_conditions: one group is empty - aborting.');
    return
end

% Stack raw correlation matrices: alert first, then sleepy.
all_data = zeros(size(alert_data{1},1), size(alert_data{1},2), n_alert + n_sleepy);
for i = 1:n_alert
    all_data(:,:,i) = alert_data{i};
end
for i = 1:n_sleepy
    all_data(:,:,n_alert+i) = sleepy_data{i};
end

% Preserve raw r matrices for descriptive plots. When requested, all
% inferential whole-connectome analyses use Fisher-z values.
all_data_r = all_data;
if opts.useFisherZ
    all_data = fisher_z_transform(all_data_r);
    analysis_scale = "fisher_z";
else
    analysis_scale = "raw_r";
end

groups      = [ones(1,n_alert), 2*ones(1,n_sleepy)];
group_names = {'Alert_PD', 'Sleepy_PD'};
alert_idx   = 1:n_alert;
sleepy_idx  = n_alert+1:n_alert+n_sleepy;

mean_data.Alert_PD  = mean(all_data(:,:,alert_idx),  3, 'omitnan');
mean_data.Sleepy_PD = mean(all_data(:,:,sleepy_idx), 3, 'omitnan');
mean_data.diff      = mean_data.Sleepy_PD - mean_data.Alert_PD;
mean_data.abs_diff  = abs(mean_data.diff);

writetable(manifest, fullfile(out_dir, 'run_manifest.csv'));
save(fullfile(out_dir, 'ooda_inputs.mat'), ...
    'all_data', 'all_data_r', 'analysis_scale', 'groups', 'group_names', ...
    'alert_subs', 'sleepy_subs', 'mean_data');
writelines(analysis_scale, fullfile(out_dir, 'analysis_scale.txt'));

plot_figure4E_between_networks(all_data_r, atlas_params, out_dir, ...
    alert_idx, sleepy_idx, alert_subs, sleepy_subs);

% ----- Block permutation test (unpaired, group-swap) -----
fprintf('Between arousal groups: running block permutation test (%d perms)...\n', opts.numPerms);
block_permutation_test_unpaired(atlas_params, all_data, mean_data, 'abs', ...
    out_dir, alert_idx, sleepy_idx, opts.numPerms, 1);

% ----- Write OODA R inputs -----
write_ooda_unpaired_inputs(all_data, groups, group_names, out_dir, opts);
plot_ooda_gstar_matrices(out_dir, atlas_params, analysis_scale);

fprintf('Between arousal groups OODA written to: %s\n', out_dir);
end


% =========================================================================
% Count total good frames for a condition without capping
% =========================================================================
function total = count_condition_frames(cfg, sub, rows)
total = 0;
if isempty(rows), return, end
for i = 1:height(rows)
    [ts_masked, ~, ~] = load_run_timeseries(cfg, sub, rows.ses(i), rows.run(i));
    total = total + size(ts_masked, 2);
end
end


% =========================================================================
% Load timeseries for condition rows, cap at cap_frames, return corrmat
% =========================================================================
function [corrmat, used] = load_corrmat_capped(cfg, sub, rows, score_column, cap_frames)
corrmat = [];
used    = table();
ts_all  = [];

for i = 1:height(rows)
    ses            = rows.ses(i);
    run_num        = rows.run(i);
    sss            = rows.(score_column)(i);
    cond           = rows.condition(i);
    bold_sleep_val = rows.bold_sleep(i);

    [ts_masked, src, n_frames] = load_run_timeseries(cfg, sub, ses, run_num);
    if isempty(ts_masked), continue, end

    ts_all = [ts_all, ts_masked]; %#ok<AGROW>
    used = [used; table(sub, ses, run_num, string(score_column), sss, ...
        string(bold_sleep_val), string(cond), string(src), n_frames, ...
        'VariableNames', {'subject','ses','run','score_column','sss', ...
                          'bold_sleep','condition','source_file','n_frames'})]; %#ok<AGROW>
end

if isempty(ts_all), return, end

% Cap to cap_frames
if cap_frames > 0 && size(ts_all,2) > cap_frames
    ts_all = ts_all(:, 1:cap_frames);
end

corrmat = paircorr_mod(ts_all');
end


function condition = assign_methods_condition(rows, rule)
score_column = char(rule.scoreColumn);
sss          = rows.(score_column);
condition    = strings(height(rows), 1);
condition(ismember(sss, rule.alertScores))  = "alert";
condition(ismember(sss, rule.sleepyScores)) = "sleepy";
missing_sss  = isnan(sss);
notes        = lower(strtrim(string(rows.bold_sleep)));
condition(missing_sss & notes == "no") = "alert";
condition(missing_sss & ismember(notes, ["yes","questionable","definitive"])) = "sleepy";
end


function rows = make_manifest_rows(sub, condition, used)
if isempty(used)
    rows = table();
    return
end
rows = used;
rows.group_condition = repmat(string(condition), height(rows), 1);
rows = movevars(rows, 'group_condition', 'After', 'subject');
end

function minutes = frames_to_minutes(frames)
minutes = double(frames) * 0.8 / 60;
end

function row = make_assignment_row(sub, assigned_group, alert_minutes, ...
    sleepy_minutes, assigned_minutes, min_required_minutes, sleepy_group_minutes)
row = table(string(sub), string(assigned_group), alert_minutes, sleepy_minutes, ...
    assigned_minutes, min_required_minutes, sleepy_group_minutes, ...
    'VariableNames', {'subject','assigned_group','alert_minutes','sleepy_minutes', ...
    'assigned_minutes','min_required_minutes','sleepy_group_threshold_minutes'});
end

function plot_group_assignment_minutes(T, out_dir, n_sleepy, n_alert, ...
    sleepy_group_minutes, minimum_alert_minutes)
if isempty(T), return, end

order = [find(T.assigned_group == "Sleepy"); ...
         find(T.assigned_group == "Alert/Awake"); ...
         find(T.assigned_group == "Excluded")];
T = T(order, :);

fig = figure('Visible', 'off', 'Color', 'w', 'Position', [100 100 1500 520]);
hold on
b = bar(T.assigned_minutes, 'FaceColor', 'flat', 'EdgeColor', 'none');
colors = zeros(height(T), 3);
colors(T.assigned_group == "Sleepy", :) = repmat([0.90 0.22 0.18], sum(T.assigned_group == "Sleepy"), 1);
colors(T.assigned_group == "Alert/Awake", :) = repmat([0.20 0.58 0.84], sum(T.assigned_group == "Alert/Awake"), 1);
colors(T.assigned_group == "Excluded", :) = repmat([0.55 0.55 0.55], sum(T.assigned_group == "Excluded"), 1);
b.CData = colors;

yline(minimum_alert_minutes, '--k', sprintf('%.3g min minimum data', minimum_alert_minutes), ...
    'LabelHorizontalAlignment', 'right', 'LabelVerticalAlignment', 'bottom');
yline(sleepy_group_minutes, ':k', sprintf('Sleepy if >%.3g min', sleepy_group_minutes), ...
    'LabelHorizontalAlignment', 'right', 'LabelVerticalAlignment', 'top');
xlim([0.5 height(T) + 0.5]);
ylabel('Usable data in assigned condition (minutes)', 'FontWeight', 'bold');
title(sprintf(['Between-subject PD grouping: >%.3g min Sleepy = Sleepy, ' ...
    'otherwise Alert (Sleepy n=%d, Alert n=%d)'], ...
    sleepy_group_minutes, n_sleepy, n_alert), 'FontWeight', 'normal');
set(gca, 'XTick', 1:height(T), 'XTickLabel', cellstr(T.subject), ...
    'XTickLabelRotation', 70, 'TickLabelInterpreter', 'none');
grid on
box off

sleepy_patch = patch(nan, nan, [0.90 0.22 0.18], 'EdgeColor', 'none');
alert_patch = patch(nan, nan, [0.20 0.58 0.84], 'EdgeColor', 'none');
excl_patch = patch(nan, nan, [0.55 0.55 0.55], 'EdgeColor', 'none');
legend([sleepy_patch alert_patch excl_patch], {'Sleepy','Alert/Awake','Excluded'}, ...
    'Location', 'northwest', 'Box', 'off');

save_current_figure(fig, fullfile(out_dir, 'group_assignment_minutes'));
close(fig);
end

function plot_arousal_minutes_histograms(T, out_dir, sleepy_group_minutes, minimum_alert_minutes)
if isempty(T), return, end

fig = figure('Visible', 'off', 'Color', 'w', 'Position', [100 100 1100 460]);
max_min = max([T.sleepy_minutes; T.alert_minutes; T.min_required_minutes]);
edges = 0:10:(ceil(max_min / 10) * 10 + 10);

subplot(1, 2, 1);
counts = histcounts(T.sleepy_minutes, edges);
bar(edges(1:end-1) + diff(edges) / 2, counts, 1, ...
    'FaceColor', [0.90 0.22 0.18], 'EdgeColor', 'w');
xline(sleepy_group_minutes, '--k', sprintf('Sleepy if >%.3g min', sleepy_group_minutes));
xlim([edges(1) edges(end)]);
xlabel('Sleepy data available (minutes)');
ylabel('Subjects');
title('Sleepy data');
grid on
box off

subplot(1, 2, 2);
counts = histcounts(T.alert_minutes, edges);
bar(edges(1:end-1) + diff(edges) / 2, counts, 1, ...
    'FaceColor', [0.20 0.58 0.84], 'EdgeColor', 'w');
xline(minimum_alert_minutes, '--k', sprintf('Minimum %.3g min', minimum_alert_minutes));
xlim([edges(1) edges(end)]);
xlabel('Alert/Awake data available (minutes)');
ylabel('Subjects');
title('Alert/Awake data');
grid on
box off

save_current_figure(fig, fullfile(out_dir, 'arousal_minutes_histograms'));
close(fig);
end

function save_current_figure(fig, out_base)
set(fig, 'PaperPositionMode', 'auto');
print(fig, [out_base '.png'], '-dpng', '-r300');
print(fig, [out_base '.pdf'], '-dpdf', '-painters', '-bestfit');
print(fig, [out_base '.svg'], '-dsvg', '-painters');
end


function write_ooda_unpaired_inputs(all_data, groups, group_names, out_dir, opts)
numnodes  = size(all_data, 1);
mask      = triu(true(numnodes), 1);
graph_col = zeros(nnz(mask), size(all_data, 3));
for s = 1:size(all_data, 3)
    tmp = all_data(:,:,s);
    graph_col(:,s) = tmp(mask);
end

n1   = sum(groups == 1);
n2   = sum(groups == 2);
stem = fullfile(out_dir, sprintf('ooda_between_%s_vs_%s', group_names{1}, group_names{2}));
writematrix(graph_col, char(string(stem) + ".txt"), 'Delimiter', 'tab');

fid     = fopen(char(string(stem) + ".r"), 'wt');
cleanup = onCleanup(@() fclose(fid));
fprintf(fid, 'set.seed(20260818)\n');
if ~isempty(opts.treeFunctionsFile)
    fprintf(fid, 'source("%s")\n', opts.treeFunctionsFile);
end
fprintf(fid, 'library(HMPTrees)\n');
fprintf(fid, 'source("%s")\n', fullfile(fileparts(mfilename('fullpath')), 'utilities', 'OODA_weighted_unpaired_permutation.R'));
fprintf(fid, 'data <- read.table("%s.txt")\n', stem);
fprintf(fid, 'numperms <- %d\n', opts.numPerms);
fprintf(fid, 'n1 <- %d\n', n1);
fprintf(fid, 'n2 <- %d\n', n2);
fprintf(fid, 'bmp("%s_mdsplot.bmp")\n', stem);
fprintf(fid, 'values <- permutationPvalueUnpaired(data,numperms,n1,n2,plot=TRUE,labels=c("%s","%s"),enableMC=FALSE)\n', ...
    group_names{1}, group_names{2});
fprintf(fid, 'dev.off()\n');
fprintf(fid, 'write.table(values$gstarG1,"%s_gstar_%s.txt",sep="\\t",col.names=FALSE,row.names=FALSE)\n', stem, group_names{1});
fprintf(fid, 'write.table(values$gstarG2,"%s_gstar_%s.txt",sep="\\t",col.names=FALSE,row.names=FALSE)\n', stem, group_names{2});
fprintf(fid, 'write.table(values$pvalue,"%s_pvalue.txt",sep="\\t",col.names=FALSE,row.names=FALSE)\n', stem);
fprintf(fid, 'write.table(values$observedDistance,"%s_observed_distance.txt",sep="\\t",col.names=FALSE,row.names=FALSE)\n', stem);
fprintf(fid, 'write.table(values$permDistances,"%s_perm_distances.txt",sep="\\t",col.names=FALSE,row.names=FALSE)\n', stem);
clear cleanup

if opts.runR
    if n1 < 2 || n2 < 2
        warning('Only %d/%d subjects available; wrote R script but skipped R CMD BATCH.', n1, n2);
        return
    end
    if isempty(opts.treeFunctionsFile)
        warning('treeFunctionsFile was not provided; generated R script may fail if tree helpers are not already available.');
    end
    cmd = sprintf('env -u LD_LIBRARY_PATH /usr/bin/R CMD BATCH "%s.r" "%s.Rout"', stem, stem);
    status = system(cmd);
    if status ~= 0
        warning('R CMD BATCH failed for %s.r', stem);
    end
end
end


function T = normalize_sleep_table(T)
required = ["subject","ses","run","bold_sleep","pt_sss","obs_sss"];
for i = 1:numel(required)
    if ~ismember(required(i), string(T.Properties.VariableNames))
        error('sleep table missing required column: %s', required(i));
    end
end
T.subject    = upper(strtrim(string(T.subject)));
T.bold_sleep = lower(strtrim(string(T.bold_sleep)));
T.ses        = parse_numeric_column(T.ses);
T.run        = parse_numeric_column(T.run);
T.pt_sss     = parse_numeric_column(T.pt_sss);
T.obs_sss    = parse_numeric_column(T.obs_sss);
if ismember("sleep_rating", string(T.Properties.VariableNames))
    T.sleep_rating = parse_numeric_column(T.sleep_rating);
else
    T.sleep_rating = T.pt_sss;
end
T = T(~isnan(T.ses) & ~isnan(T.run), :);
T.ses     = double(T.ses);
T.run     = double(T.run);
T.pt_sss  = double(T.pt_sss);
T.obs_sss = double(T.obs_sss);
T.sleep_rating = double(T.sleep_rating);
end


function T = filter_tp1_rows(T)
before_n   = height(T);
before_sub = numel(unique(T.subject));
keep = ~endsWith(upper(string(T.subject)), "TP2");
if ismember("redcap_event_name", string(T.Properties.VariableNames))
    keep = keep & ~contains(lower(string(T.redcap_event_name)), "tp2");
end
if ismember("BIDS_session", string(T.Properties.VariableNames))
    keep = keep & ~contains(lower(string(T.BIDS_session)), "tp2");
end
if ismember("session", string(T.Properties.VariableNames))
    keep = keep & ~contains(lower(string(T.session)), "tp2");
end
T = T(keep, :);
fprintf('TP1 filter: kept %d/%d rows and %d/%d subjects\n', ...
    height(T), before_n, numel(unique(T.subject)), before_sub);
end


function T = filter_pd_subjects(T, group_table_file)
try
    G = readtable(group_table_file, 'TextType', 'string', 'VariableNamingRule', 'preserve');
catch
    G = readtable(group_table_file, 'TextType', 'string');
end
names  = string(G.Properties.VariableNames);
id_col = find(strcmpi(names, 'participant_ID'), 1);
dx_col = find(strcmpi(names, 'neurological diagnosis'), 1);
if isempty(id_col) || isempty(dx_col)
    error('Group table must have participant_ID and neurological diagnosis columns.');
end
group_subject = normalize_pm_id(G.(names(id_col)));
dx = upper(strtrim(string(G.(names(dx_col)))));
pd_subjects = unique(group_subject(ismember(dx, ["PD", "IPD"])));
before_n   = height(T);
before_sub = numel(unique(T.subject));
T = T(ismember(T.subject, pd_subjects), :);
fprintf('PD filter: kept %d/%d rows and %d/%d subjects\n', ...
    height(T), before_n, numel(unique(T.subject)), before_sub);
end


function sub = normalize_pm_id(value)
sub = regexprep(upper(string(value)), '[^A-Z0-9]', '');
end


function x = parse_numeric_column(value)
if isnumeric(value)
    x = double(value);
else
    value = string(value);
    x = nan(size(value));
    for i = 1:numel(value)
        tok = regexp(value(i), '\d+', 'match', 'once');
        if ~isempty(tok)
            x(i) = str2double(tok);
        end
    end
end
end


function setup_config_path(get_config_path)
if ~isempty(get_config_path)
    get_config_path = cluster_path(get_config_path);
    if ~isfile(get_config_path)
        error('Missing get_config.m: %s', get_config_path);
    end
    repo_dir = fileparts(get_config_path);
    addpath_if_dir(repo_dir);
    addpath_if_dir(fullfile(repo_dir, 'QC', 'utilities'));
    addpath_if_dir(fullfile(repo_dir, 'FCProcess'));
    addpath_if_dir(fullfile(repo_dir, 'Utilities'));
end
if isempty(which('get_config'))
    error('get_config.m not on path. Pass run_ooda_between_pd_conditions(''getConfigPath'', ...).');
end
end


function opts = parse_inputs(varargin)
p = inputParser;
addParameter(p, 'sleepTable',        '', @(x) ischar(x)||isstring(x));
addParameter(p, 'groupTable',        '', @(x) ischar(x)||isstring(x));
addParameter(p, 'outRoot',           '', @(x) ischar(x)||isstring(x));
addParameter(p, 'getConfigPath',     '', @(x) ischar(x)||isstring(x));
addParameter(p, 'treeFunctionsFile', '', @(x) ischar(x)||isstring(x));
addParameter(p, 'atlasDir', '/projects/illinois/las/psych/cgratton/Atlases', ...
    @(x) ischar(x)||isstring(x));
addParameter(p, 'runR',           false, @islogical);
addParameter(p, 'numPerms',        1000, @isnumeric);
addParameter(p, 'minFrames',       375, @isnumeric);   % >5 min at 800 ms TR
addParameter(p, 'sleepyGroupMinutes', 5, @isnumeric);  % strict > threshold
addParameter(p, 'capFrames',       0, @isnumeric);     % 0 = use all qualifying data
addParameter(p, 'useFisherZ',  false, @islogical);
addParameter(p, 'excludeSubjects', {'PM25040', 'PM24031'}, @(x) iscell(x)||isstring(x)||ischar(x));
parse(p, varargin{:});
opts = p.Results;
opts.sleepTable        = char(opts.sleepTable);
opts.groupTable        = char(opts.groupTable);
opts.outRoot           = char(opts.outRoot);
opts.getConfigPath     = char(opts.getConfigPath);
opts.treeFunctionsFile = char(opts.treeFunctionsFile);
opts.atlasDir          = char(opts.atlasDir);
opts.excludeSubjects   = string(opts.excludeSubjects);
end

function z = fisher_z_transform(r)
% Apply Fisher's atanh transform to off-diagonal correlation values.
r = max(min(double(r), 0.999999), -0.999999);
z = atanh(r);
for s = 1:size(z, 3)
    slice = z(:, :, s);
    slice(1:size(slice,1)+1:end) = 0;
    z(:, :, s) = slice;
end
end


function addpath_if_dir(p)
if exist(p, 'dir'), addpath(p); end
end


function p = cluster_path(p)
p = char(p);
p = strrep(p, '/Volumes/illinois-las-psych-gratton', ...
              '/projects/illinois/las/psych/cgratton');
end
