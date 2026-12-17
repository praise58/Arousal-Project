function cfg = get_config(sub)

% This is the config file, it has all the paths and variables needed to run
% the GrattonLab pipeline. 
% Modify this file when starting a project and check the paths.
%
% Inputs: 
%       - sub: (str), subject number
%
% Outputs: struc

cfg = {}; %initialize empty structure

%%%%%%%%%%%%%%%%%%%%%%%%%
% GENERAL CONFIG        %
%%%%%%%%%%%%%%%%%%%%%%%%%

cfg.labDir = '/projects/illinois/las/psych/cgratton'; %Lab Folder
if ~exist(cfg.labDir, 'dir') && exist('/Volumes/illinois-las-psych-gratton', 'dir')
    cfg.labDir = '/Volumes/illinois-las-psych-gratton';
end
cfg.projectDir = fullfile(cfg.labDir, 'PD'); % Where is the dataset main folder?
cfg.niftiDir = fullfile(cfg.projectDir, 'Nifti'); % Where are the derivatives stored?
cfg.derivsDir = fullfile(cfg.niftiDir, 'derivatives'); % Where are the derivatives stored?
cfg.demographics_source_file = fullfile(cfg.derivsDir, 'QC', 'PM_DemogClinInfo_Deidentified_10192026.xlsx');
cfg.demographics_file = fullfile(cfg.derivsDir, 'QC', 'demographics_current.csv'); % derived public CSV shared by MATLAB/Python QC
cfg.fmriprep = 'fmriprep-24.1.1'; % fMRIPrep version token; keep synchronized with progressReport/run_fcproc.sh
cfg.fmriprepDir = sprintf('preproc_%s', cfg.fmriprep); % Folder containing fMRIPrep outputs

cfg.TR = 0.800;

%%%%%%%%%%%%%%%%%%%%%%%%%
% TOOLBOX SET UP        %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.preproc_path = fileparts(mfilename('fullpath')); % Where is the active Gratton pipeline code?
cfg.niftiread_toolbox = sprintf('%s/networks-pm/software/nifti',cfg.labDir); % Where is the nifti-read toolbox?
cfg.bids_toolbox = sprintf('%s/networks-pm/software/bids-matlab', cfg.labDir); % Where is the bids-matlab toolbox?
cfg.hline_vline = sprintf('%s/networks-pm/software/hline_vline', cfg.labDir); % Where is the hline_vline toolbox?

cfg.singularity_cmd_start = ''; %previously in cfg
cfg.afni_sif = [cfg.labDir '/singularity_images/afni_make_build_latest.sif']; %previously in cfg
cfg.templateflow_dir = [cfg.labDir '/Atlases/templateflow/']; %previously in cfg
cfg.fsl_cmd_start = ''; %previously in cfg
cfg.ants_sif = [cfg.labDir '/singularity_images/ants_v2.4.0.sif']; %previously in cfg
cfg.surface_scripts = sprintf('%s/SurfacePipeline', cfg.preproc_path); %where are the executables for preprocessing fsavg2fslr? If you downloaded this git, this should be already ok

cfg.ants_dir = fullfile(cfg.labDir, 'Scripts' , 'antsbin' , 'ANTS-build' , 'Examples');
cfg.workbench_dir = fullfile(cfg.labDir, 'Scripts', 'workbench2', 'bin_linux64');
cfg.workbench_cmd = fullfile(cfg.workbench_dir, 'wb_command');
cfg.Caret5_Command = fullfile(cfg.labDir, 'Scripts', 'caret', 'bin_linux64');
cfg.c3d_dir = fullfile(cfg.labDir, 'Scripts', 'c3d-1.0.0-Linux-x86_64', 'bin');
cfg.wb_dir = fullfile(cfg.labDir, 'Scripts', 'workbench_new', 'workbench' , 'bin_linux64');
cfg.fs_bin_dir = sprintf('%s/Scripts/freesurfer/bin', cfg.labDir);
cfg.scripts_dir = fullfile(cfg.labDir, 'Scripts');
cfg.toblerone_dir = fullfile(cfg.projectDir, 'Scripts', 'playing_around');
cfg.toblerone_python = fullfile(cfg.toblerone_dir, 'toblerone-venv311', 'bin', 'python');
cfg.toblerone_runner = fullfile(cfg.toblerone_dir, 'toblerone_pve_runner.py');
cfg.toblerone_output_dir = fullfile(cfg.toblerone_dir, 'toblerone_batch_outputs');
cfg.toblerone_py_lib_dir = '/sw/apps/python/3.11.11/lib';
cfg.toblerone_supr = 4;

%%%%%%%%%%%%%%%%%%%%%%%%%
% MOTION CALC - FDCalc.m%
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.contig_frames = 5; % Number of continuous samples w/o high FD necessary for inclusion
cfg.headSize = 50; % assume 50 mm head radius
cfg.FDthresh = 0.2;
cfg.fFDthresh = 0.1;
cfg.run_min = 50; % minimum number of frames in a run

%%%%%%%%%%%%%%%%%%%%%%%%%
% MAKE_FS_MASKS         %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.fmriprepTopDir = fullfile(cfg.derivsDir, cfg.fmriprepDir);
cfg.space = 'MNI152NLin6Asym';
cfg.voxdim = '2'; % voxel size
cfg.GMprobseg_thresh = 0.5; % threshold for the gray matter
cfg.eroiterwm = 3; % number of erosions to perform for WM
cfg.WMprobseg_thresh = 0.9;
cfg.eroitercsf = 1; % number of erosions to perform for CSF
cfg.CSFprobseg_thresh = 0.9;
cfg.include_brainstem_ventricles_masks = 1; %toggle to include custom rectangular masks to be multiplied with the fmriprep masks
cfg.maskDir = sprintf('%s/networks-pm/masks', cfg.labDir); %

%%%%%%%%%%%%%%%%%%%%%%%%%
% FC PROCESS            %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.outputDir = sprintf('%s/FCProc_24', cfg.derivsDir); % Where the denoised files will be stored?
cfg.tmasktype = 'regular'; %'ones' or something else (ones = take everything except short periods at the start of each scan
cfg.space = 'MNI152NLin6Asym'; %template in use
cfg.res = sprintf('res-%s',cfg.voxdim); %'','res-2' or 'res-3' (voxel resolutions for output), res-1=1mm, res-2=2mm, res-3=0.5mm
cfg.GMthresh = 0.5; %used for nuis regressors. Check that these (esp WM/CSF look ok; GM mostly used for grayplot)
cfg.WMthresh = 0.9; %thresholded prior to FCprocess (make_fs_masks script), but keeping for QC variable
cfg.CSFthresh = 0.9;  %thresholded prior to FCprocess (make_fs_masks script), but keeping for QC variable (copied by JC because I'm using this output)
cfg.WMerode = '3'; %how many erosions did the WM mask go through?
cfg.CSFerode = '1'; %how many erosions did the CSF mask go through?
cfg.denoise_switches = 'defaults2'; %what denoising options will you apply? 'defaults2' will get the GL's usual ones 
cfg.QCmat = 1; %toggle. Set to 1 to save the QCmat file to inspect denoising options
cfg.dropFr = 5; % number of frames to drop at the beginning
cfg.FDtype = 'fFD'; %Which motion to use? FD= fmriprep outputs, fFD=GL's motion calculation
cfg.residuals = 'None'; % to address potential residuals feild (to indicate residuals for task FC). Set to 'None' if there are no residuals

%%%%%%%%%%%%%%%%%%%%%%%%%
%    MAKE RSFC MATRIX   %
%%%%%%%%%%%%%%%%%%%%%%%%%

cfg.FCdir = cfg.outputDir; % Where the denoised FCproc outputs are stored
cfg.atlas_dir = sprintf('%s/networks-pm/Atlases',cfg.labDir); %Where are the atlases?
cfg.atlas = 'Seitzman300'; %What atlas will be used? 
cfg.FDtype = 'fFD';

% HybraPD subcortical-to-cortical network connectivity
cfg.hybrapd_dir = fullfile(cfg.labDir, 'member_directories', 'jchernicky', 'HybraPD-main');
cfg.hybrapd_atlas_2mm = fullfile(cfg.hybrapd_dir, 'HybraPD_34ROIs_MNI_2mm.label.nii.gz');
cfg.hybrapd_group_dlabel = fullfile(cfg.labDir, 'member_directories', 'jchernicky', ...
    'OODA', 'OODA_jake', 'jakeMatching_verts', ...
    'group-120avg_vertexwise_assignment_cleanMin15.dlabel.nii');
cfg.hybrapd_output_dir = fullfile(cfg.derivsDir, 'HybraPD_networkFC');

%%%%%%%%%%%%%%%%%%%%%%%%%
% FSAVG2FSLR            %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.freesurfer_dir = sprintf('%s/defaced_FS73_outputs', cfg.derivsDir);
cfg.fsLR_output_dir = sprintf('%s/FREESURFER_fs_LR',cfg.freesurfer_dir); % where will the high-res, native, and low-res meshes be stored?
cfg.fsLR_32k_dir    = sprintf('%s/sub-%s/MNI/fsaverage_LR32k', cfg.fsLR_output_dir, sub); % per-subject 32k fs_LR surface folder (used by motorstripe QC)
cfg.preproc_anat_dir = cfg.fmriprepTopDir; % Where is the subjects' anatomical data (from fmriprep)
cfg.postfreesurfer_script = sprintf('%s/SurfacePipeline/PostFreeSurferPipeline_fsavg2fslr_fmriprep.sh', cfg.preproc_path); % Where is the HCP bash script? The current version is provided in this GIT (more traceable)
cfg.midres = '0'; %toggle to also output 59k
% Native -> fs_LR registration sphere: 'MSMSulc' (MSM sulc, sphere.MSMSulc) or
% 'FS' (FreeSurfer, sphere.reg.reg_LR). PostFreeSurfer builds the fs_LR
% surfaces with it AND postFCproc projects BOLD onto them with it (via
% SurfacePipeline/surface_reg_settings.m), so the two always match.
% If you change it, rerun postFS and then postFCproc.
cfg.surface_reg = 'MSMSulc';

%%%%%%%%%%%%%%%%%%%%%%%%%
% postFCPREPROC         %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.fcprocessed_funcdata_dir = cfg.outputDir;
cfg.vertex_num = '32'; %number of vertex that the functional data will be projected to
cfg.res_short = '222'; %sucortical res for mask ???
cfg.subcort_mask_res = '222'; %volumetric subcortical CIFTI mask resolution token
cfg.fcprocessed_funcdata_dir_suffix = '_fmriprep_zmdt_resid_ntrpl_bpss_zmdt';
cfg.CIFTIoutfolder = sprintf('%s/postFCproc_24_CIFTI', cfg.derivsDir);
cfg.qc_datalist_dir = fullfile(cfg.derivsDir, 'QC', sprintf('sub-%s', sub), 'datalists');
cfg.datalist_dir = cfg.qc_datalist_dir; % original and QC-filtered datalists live together under QC/sub-*/datalists
cfg.datalist_file = fullfile(cfg.datalist_dir, sprintf('%s_Datalist_%s.txt', sub, cfg.fmriprep));
cfg.qc_datalist_file = fullfile(cfg.qc_datalist_dir, sprintf('%s_Datalist_%s_QC.txt', sub, cfg.fmriprep));
cfg.qc_sleep_table_file = fullfile(cfg.derivsDir, 'QC', 'sleep_table_sss.csv'); % canonical sleep table: sub, ses, run, sss (final adjudicated rating); add subjects one row at a time
cfg.qc_sleep_auto_refresh = false; % canonical keep decisions are human-reviewed; never overwrite with legacy parser
cfg.qc_arousal_source_dir = fullfile(cfg.derivsDir, 'QC', 'scan_sheets'); % per-subject [Completed_]PM#####_QC.xlsx scan sheets (moved from member_directories/jchernicky/arousal/QC on 2026-12-15; log in QC/arousal/scan_sheets_move_20261215.tsv)
cfg.qc_arousal_audit_file = fullfile(cfg.derivsDir, 'QC', 'arousal', 'adjudication_audit.json');

cfg.qc_sleep_rating_exclude_threshold = 6; % exclude sss rating >= this
cfg.qc_datalist_force_rebuild = true; % rebuild QC datalist during individual QC so sleep filtering stays current
cfg.boldref_corr_min = 0.3;           % auto-exclude runs with mean cross-run boldref corr below this

% --- QC_v3 group/auto-exclude thresholds (used by the review + group overview) ---
% A subject/run breaching these renders red in the overview and is flagged for
% (manual) exclusion. Edit here once; compile_group_qc, run_qc_group, and the
% group web view all read these values.
cfg.qc_min_usable_min   = 10;    % minimum usable (low-motion) minutes
cfg.qc_min_cortical_minutes = 40; % minimum post-motion/sleep minutes for cortical analyses
cfg.qc_min_subcortical_minutes = 100; % minimum post-motion/sleep minutes for subcortical analyses
cfg.qc_max_mean_ffd     = 0.3;   % maximum mean filtered FD (mm)
cfg.qc_min_pct_good_runs= 50;    % minimum % of runs passing motion
cfg.qc_min_tsnr_cifti   = 50;    % minimum mean CIFTI tSNR
cfg.qc_min_tsnr_gm      = 50;    % minimum mean GM tSNR
cfg.qc_max_reg_flagged  = 2;     % maximum # registration-flagged runs
cfg.qc_max_motorstripe  = 0.35;  % maximum mean motor-stripe score
cfg.qc_min_rel_cortex   = 0.8;   % minimum cortex split-half reliability r
% cfg.bold_min_filesize_mb = 2.0;     % override auto-computed compressed BOLD floor (MB); default: 2.0 MB for 2mm, 0.7 MB for >2mm
cfg.qc_sleep_auto_refresh = false; % canonical sss table is maintained manually (one row per sub/ses/run); no auto-regeneration
cfg.medial_mask_L = sprintf('%s/Scripts/CIFTI_RELATED/Resources/cifti_masks/L.atlasroi.%sk_fs_LR.shape.gii',cfg.labDir, cfg.vertex_num); %where is the L surface atlas?
cfg.medial_mask_R = sprintf('%s/Scripts/CIFTI_RELATED/Resources/cifti_masks/R.atlasroi.%sk_fs_LR.shape.gii',cfg.labDir, cfg.vertex_num); %where is the R surface atlas?
cfg.subcort_mask = sprintf('%s/Scripts/CIFTI_RELATED/Resources/cifti_masks/subcortical_mask_LR_%s_MNI_Label.nii.gz', cfg.labDir, cfg.subcort_mask_res); %where is the subcortical mask? This is the volumetric 222-space CIFTI label mask
cfg.sw_medial_mask_L = []; % [] disables smallwall mode, provide to enable 
cfg.sw_medial_mask_R = []; % [] disables smallwall mode, provide to enable 
cfg.smoothnum = 1.27;  % sigma for smoothing kernel [sigma:FWHM 0.85:2mm, 1.27:3mm, 1.70:4mm, 2.55:6mm]
cfg.space_short = 'MNI';
cfg.T1name_end = '_space-MNI152NLin6Asym_desc-preproc_T1w.nii.gz';
cfg.force_remake_concat = 0;
cfg.force_ribbon = 0;
cfg.force_goodvoxels = 0;
cfg.do_smallwall = true;
cfg.freelabels = sprintf('%s/Scripts/CIFTI_RELATED/Cifti_creation/FreeSurferAllLut.txt',cfg.labDir); %/home/data/scripts/Cifti_creation/FreeSurferAllLut.txt

%%%%%%%%%%%%%%%%%%%%%%%%%
% make-dconn            %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.data_folder = cfg.CIFTIoutfolder;
cfg.tmask_folder = cfg.fmriprepTopDir;
cfg.output_file = sprintf('%s/sub-%s/sub-%s_allsess_tmasked.dconn.nii', cfg.CIFTIoutfolder, sub, sub); %CHANGE IF NEEDED
cfg.concatenate_all = '1';

%%%%%%%%%%%%%%%%%%%%%%%%%
% MOTOR STRIPE QC       %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.motorstripe_thresh = 0.35; % flag runs with mean stripiness above this value

%%%%%%%%%%%%%%%%%%%%%%%%%
% SCRATCH / TEMP        %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.user_name = getenv('USER');
if isempty(cfg.user_name)
    cfg.user_name = getenv('LOGNAME');
end
if isempty(cfg.user_name)
    cfg.user_name = 'unknown_user';
end
cfg.scratch_root = fullfile('/scratch', cfg.user_name); % ICC shared scratch; purged after 30 days per NCSA docs
cfg.networkanalysis_scratch_root = fullfile(cfg.scratch_root, 'grattonlab_networkanalysis');
cfg.networkanalysis_parallel_job_storage = fullfile(cfg.networkanalysis_scratch_root, 'parallel_jobs');

%%%%%%%%%%%%%%%%%%%%%%%%%
% NETWORK ANALYSIS      %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.networkanalysis_rootname = 'network_analysis'; % subject-level output folder created under cfg.CIFTIoutfolder/sub-*/
cfg.networkanalysis_concat_name = sprintf('sub-%s_task-rest_concat.dtseries.nii', sub); % concatenated kept-rest dtseries
cfg.networkanalysis_low_snr_metric = 'mode1000'; % 'mode1000' (Gordon-style) or 'tSNR'
cfg.networkanalysis_low_snr_metric_file = fullfile(cfg.derivsDir, 'QC', sprintf('sub-%s', sub), 'SNR', 'surface', ...
    sprintf('sub-%s_mean_mode1000_32k_fsLR.dtseries.nii', sub)); % source file for low-SNR masking
cfg.networkanalysis_low_snr_metric_file_tsnr = fullfile(cfg.derivsDir, 'QC', sprintf('sub-%s', sub), 'SNR', 'surface', ...
    sprintf('sub-%s_mean_tSNR_32k_fsLR.dtseries.nii', sub)); % optional alternate low-SNR source

% Reference surfaces / priors
cfg.networkanalysis_use_subject_midthickness_for_distance = true; % use subject fsLR32k midthickness surfaces when building the distance matrix
cfg.networkanalysis_conte_midthickness_L = fullfile(cfg.labDir, 'Atlases', '32k_ConteAtlas_v2_distribute', 'Conte69.L.midthickness.32k_fs_LR.surf.gii');
cfg.networkanalysis_conte_midthickness_R = fullfile(cfg.labDir, 'Atlases', '32k_ConteAtlas_v2_distribute', 'Conte69.R.midthickness.32k_fs_LR.surf.gii');
cfg.networkanalysis_subject_midthickness_L = fullfile(cfg.fsLR_output_dir, sprintf('sub-%s', sub), 'MNI', 'fsaverage_LR32k', ...
    sprintf('sub-%s.L.midthickness.32k_fs_LR.surf.gii', sub));
cfg.networkanalysis_subject_midthickness_R = fullfile(cfg.fsLR_output_dir, sprintf('sub-%s', sub), 'MNI', 'fsaverage_LR32k', ...
    sprintf('sub-%s.R.midthickness.32k_fs_LR.surf.gii', sub));
cfg.networkanalysis_utilities_dir = fullfile(cfg.preproc_path, 'NetworkAnalysis', 'GrattonLab_SubnetworkWorkflow', 'utilities');
cfg.networkanalysis_priors_file = fullfile(cfg.networkanalysis_utilities_dir, 'priors_ZL.mat'); % 17 net prior from ZL Neuron paper
cfg.networkanalysis_rmt_code_dir = fullfile(cfg.labDir, 'member_directories', 'jchernicky', 'rmt_parcellation');

% Low-SNR masking
cfg.networkanalysis_make_low_snr_mask = true; % toggle whether to create/use a cortical low-SNR exclusion mask
cfg.networkanalysis_low_snr_threshold = 750; % Gordon-style mode1000 threshold

% Subcortical local regression
cfg.networkanalysis_regress_nearby_cortex_from_subcortex = true; % regress nearby cortical signal from subcortical voxels before Infomap
cfg.networkanalysis_subcortical_regression_distance_mm = 30; % regress cortical signal within this distance of each subcortical voxel
cfg.networkanalysis_infomap_distance_exclusion_mm = 20; % Infomap graph-construction distance exclusion
cfg.networkanalysis_distance_nworkers = 16; % workers used when building the distance matrix; keep this modest because many concurrent wb_command geodesic jobs can crash on shared filesystems

% Workflow toggles
cfg.networkanalysis_shared_infomap_method = 'gordon'; % shared preprocessing + infomap backbone
cfg.networkanalysis_run_gordon = true; % across-threshold automatic branch
cfg.networkanalysis_run_lynch = true; % single-threshold/manual branch

% Gordon 2020-style settings
cfg.networkanalysis_gordon_thresholds = [.0001 .0002 .0005 .001 .002 .005 .01 .02 .05];
cfg.networkanalysis_gordon_makebinary = 1;
cfg.networkanalysis_gordon_numreps = 50;
cfg.networkanalysis_gordon_numpools = 9;
cfg.networkanalysis_gordon_min_cluster_size = 400; % simplify/regularize minimum community size
cfg.networkanalysis_gordon_mincol = 1; % starting column used by consensus_maker_knowncolors
cfg.networkanalysis_gordon_dostripes = 0;
cfg.networkanalysis_gordon_groupnetworksfile = ''; % optional template dscalar for known-color matching
cfg.networkanalysis_gordon_neighbor_threshold_mm = 10; % neighborhood radius used for Gordon-style cleanup
cfg.networkanalysis_gordon_final_min_cluster_size = 100; % final consensus cleanup size
cfg.networkanalysis_gordon_speckle_iters = 2; % despeckle passes
cfg.networkanalysis_gordon_hole_iters = 2; % hole-filling passes

% Lynch-style settings
cfg.networkanalysis_lynch_thresholds = cfg.networkanalysis_gordon_thresholds; % Lynch coloring reads from the shared Gordon-style Infomap columns
cfg.networkanalysis_lynch_numreps = 100;
cfg.networkanalysis_lynch_numpools = 9; % match the number of graph densities
cfg.networkanalysis_lynch_min_cluster_size = 10; % spatial filtering minimum cluster size
cfg.networkanalysis_lynch_column = 6; % single threshold column to label
cfg.networkanalysis_lynch_excluded_networks = {}; % e.g. {'SomatoCognitiveAction'}
cfg.networkanalysis_lynch_manual_xls = ''; % optional manual-decision spreadsheet

% MSHBM single-subject settings
cfg.networkanalysis_mshbm_code_dir = fullfile(cfg.preproc_path, 'NetworkAnalysis', 'simple_nets', 'CBIG-master');
cfg.networkanalysis_mshbm_target_mesh = 'fs_LR_32k'; % use postFCproc fsLR32k CIFTIs directly
cfg.networkanalysis_mshbm_group_prior = fullfile(cfg.networkanalysis_mshbm_code_dir, ...
    'stable_projects', 'brain_parcellation', 'Kong2019_MSHBM', 'lib', 'group_priors', 'HCP_40', 'Params_Final.mat');
cfg.networkanalysis_mshbm_w = 100; % HCP fs_LR_32k replication default
cfg.networkanalysis_mshbm_c = 30;  % HCP fs_LR_32k replication default
cfg.networkanalysis_mshbm_output_name = sprintf('sub-%s_mshbm_17networks', sub);
cfg.networkanalysis_mshbm_write_dlabel = true; % also export a Workbench-ready label file

% Areal MSHBM (Kong2022) single-subject settings
% Only gMSHBM has bundled group priors in CBIG; cMSHBM/dMSHBM priors are not shipped.
cfg.networkanalysis_areal_mshbm_model    = 'gMSHBM';
cfg.networkanalysis_areal_mshbm_num_rois = 600;
cfg.networkanalysis_areal_mshbm_w        = 50;
cfg.networkanalysis_areal_mshbm_c        = 10;
cfg.networkanalysis_areal_mshbm_beta     = 50; % fs_LR_32k ships gMSHBM priors at beta50
cfg.networkanalysis_areal_mshbm_group_prior = fullfile(cfg.networkanalysis_mshbm_code_dir, ...
    'stable_projects', 'brain_parcellation', 'Kong2022_ArealMSHBM', 'lib', 'group_priors', ...
    'HCP_fs_LR_32k_40sub', num2str(cfg.networkanalysis_areal_mshbm_num_rois), ...
    'gMSHBM', sprintf('beta%d', cfg.networkanalysis_areal_mshbm_beta), 'Params_Final.mat');
cfg.networkanalysis_areal_mshbm_write_dlabel = true;

% ArealMSHBM parcel-level Infomap (glna_run_infomap_mshbm_parcels)
% Runs Infomap on a parcel-x-parcel FC matrix derived from the areal MSHBM
% dlabel output, then paints each parcel's community ID back to every vertex
% inside that parcel so the existing vertex-level Gordon/Lynch coloring
% machinery can consume the result unchanged.
% Parcels are ~10^2-10^3 nodes, so run a broad threshold sweep in one
% multi-column Infomap output rather than separate folders.
%cfg.networkanalysis_parcel_infomap_thresholds = 0.01:0.01:0.1;
%cfg.networkanalysis_parcel_infomap_thresholds = unique([ ...
    % 0.001:0.001:0.010, ...
    % 0.015:0.005:0.050, ...
    % 0.075 0.10]); % sparse-weighted 0.1% to 10%, 20 columns— BE SURE TO ADUJUST THE LYNCH COLUMN TO CHOOSE 1% (10 IN THIS CASE)
%cfg.networkanalysis_parcel_infomap_thresholds = 0.005:0.005:0.05; % shifting this more sparse to see what happens — not getting SCAN from above

% cfg.networkanalysis_parcel_infomap_thresholds = unique([ ...
%     0.001, 0.002, 0.003, 0.004, 0.005, ...
%     0.006, 0.007, 0.008, 0.009, 0.010, ...
%     0.015, 0.020, 0.025, 0.030, 0.035, ...
%     0.040, 0.045, 0.050, ...
%     0.075, 0.100]);

cfg.networkanalysis_parcel_infomap_thresholds = unique([ ...
    0.005:0.001:0.010, ...   % 0.5% to 1.0% in 0.1% increments
    0.020:0.010:0.050]);     % 2.0% to 5.0% in 1.0% increments

cfg.networkanalysis_parcel_infomap_xdistance_mm = 20; % parcel-center Euclidean distance exclusion
cfg.networkanalysis_parcel_infomap_makebinary = 0;
cfg.networkanalysis_parcel_infomap_numreps = cfg.networkanalysis_gordon_numreps;
cfg.networkanalysis_parcel_infomap_numpools = numel(cfg.networkanalysis_parcel_infomap_thresholds);
cfg.networkanalysis_parcel_infomap_use_concat_corrmat = true; % true = concat-FC, false = mean-of-session FC

% Auto-color the parcel Infomap result at the end of glna_run_infomap_mshbm_parcels.
% Writes into <parcels>/coloring/{gordon2020,lynch}/ so it does
% not overwrite vertex-level colorings under coloring/.
cfg.networkanalysis_parcel_auto_color = true;
%cfg.networkanalysis_parcel_color_methods = {'lynch','gordon'};
cfg.networkanalysis_parcel_color_methods = {'lynch','gordon_lynchpriors'};
%cfg.networkanalysis_parcel_color_methods = {'gordon'};
% Gordon-side overrides for parcel-painted inputs. Communities here are made of
% whole painted parcels, so the vertex-level size 400 is mostly still reasonable,
% but expose a dedicated knob to tune without touching the vertex branch.
cfg.networkanalysis_parcel_gordon_min_cluster_size = 50;
cfg.networkanalysis_parcel_gordon_mincol = 1;
cfg.networkanalysis_parcel_gordon_jaccard_min = 0.09; % What MM uses
cfg.networkanalysis_parcel_gordon_zach_mode = true; % true = Dice score plus best > 2x second-best before assignment
cfg.networkanalysis_parcel_gordon_zach_lastcol_fallback = true; % allow assignment at final threshold even if 2x rule fails
cfg.networkanalysis_parcel_gordon_jake_mode = true; % true = Dice with iterative margin passes: 2x, 1.5x, 1.25x, none
cfg.networkanalysis_parcel_gordon_jake_motor_margin = 1.05; % Jake mode: SMh can beat Premotor/DANII with this color margin
cfg.networkanalysis_parcel_gordon_jake_scan_margin = 1.15; % Jake mode: SCAN can beat action-control competitors with this color margin
cfg.networkanalysis_parcel_gordon_jake_auditory_margin = 1.10; % Jake mode: Auditory can beat nearby action/language competitors with this color margin
cfg.networkanalysis_parcel_gordon_jake_fallback_score_fracs = 1:-0.25:0; % Jake fallback: all-network WTA, no margin, relax floors until filled
cfg.networkanalysis_parcel_gordon_lynchprior_score_min = 0.08;
cfg.networkanalysis_parcel_gordon_sprior_anchor_col = 6; % SPRIOR: 1% anchor column for current 10-column sweep
cfg.networkanalysis_parcel_gordon_sprior_seed_top_spatial_frac = 0.01; % SPRIOR: seed FC maps from top 1% group-spatial vertices
cfg.networkanalysis_parcel_gordon_sprior_large_networks = { ...
    'Default_Parietal', ...
    'Default_Retrosplenial', ...
    'CinguloOpercular/Action-mode', ...
    'Frontoparietal', ...
    'DorsalAttention', ...
    'Visual_Lateral', ...
    'Visual_Dorsal/VentralStream', ...
    'Somatomotor_Hand', ...
    'Somatomotor_Face', ...
    'Somatomotor_Foot'};
cfg.networkanalysis_parcel_gordon_sprior_fallback_score_fracs = 1:-0.25:0; % fallback erodes floors by 25% per sweep
cfg.networkanalysis_parcel_gordon_lynchprior_score_min_by_network = { ...
    'Default_Parietal',             0.08; ...
    'Default_Retrosplenial',        0.07; ...
    'CinguloOpercular/Action-mode', 0.08; ...
    'Frontoparietal',               0.08; ...
    'DorsalAttention',              0.07; ...
    'Language',                     0.06; ...
    'Salience/MedialParietal',      0.07; ...
    'Visual_Dorsal/VentralStream',  0.07; ...
    'Visual_Lateral',               0.08; ...
    'Visual_V1',                    0.07; ...
    'Visual_V5',                    0.05; ...
    'Somatomotor_Hand',             0.06; ...
    'Somatomotor_Face',             0.08; ...
    'Somatomotor_Foot',             0.06; ...
    'SomatoCognitiveAction',        0.07; ...
    'Auditory',                     0.05; ...
    'Premotor/DorsalAttentionII',   0.06};
cfg.networkanalysis_parcel_gordon_top_prior_fraction = 0.30; % fallback: keep top 30% of positive continuous prior values
cfg.networkanalysis_parcel_gordon_low_snr_censor_fraction = 0.20; % zero parcels with >=20% low-SNR vertices
cfg.networkanalysis_parcel_gordon_mask_mode = 'motorstripe_tsnr'; % 'motorstripe_tsnr' or 'legacy_low_snr'
cfg.networkanalysis_parcel_gordon_motorstripe_score_thresh = 0.35; % parcel mean motor-stripe score
cfg.networkanalysis_parcel_gordon_tsnr_bottom_fraction = 0.10; % bottom 10% tSNR vertices
cfg.networkanalysis_parcel_gordon_tsnr_censor_fraction = 0.20; % parcel occupancy threshold for bottom-tSNR vertices
    % FROM ZACH: Known network colors (Power network ordering)
    % DMN-B, DMN-A, CO, FP, DAN, LANG, SAL, PMN, VIS, SM-hand, SM-face, SM-foot, AUD, VIS-med, Premotor
    %potential_colors = [16 1 9 3 5 7 8 15 2 10 11 17 12 4 6 14 13];
cfg.networkanalysis_parcel_gordon_network_order = { ... %this order is from ZL's script
    'Default_Parietal', ...
    'Default_Retrosplenial', ...
    'CinguloOpercular/Action-mode', ...
    'Frontoparietal', ...
    'DorsalAttention', ...
    'Language', ...
    'Salience/MedialParietal', ...
    'Visual_Dorsal/VentralStream', ...
    'Visual_Lateral', ...
    'Visual_V1', ...
    'Visual_V5', ...
    'Somatomotor_Hand', ...
    'Somatomotor_Face', ...
    'Somatomotor_Foot', ...
    'SomatoCognitiveAction', ... % I think Zach had this (16?) first, which is interesting. I tried it and it was pretty bad.
    'Auditory', ...
    'Premotor/DorsalAttentionII'};
cfg.networkanalysis_parcel_gordon_top_prior_percent_by_network = [ ...
    60, ... % Default_Parietal
    60, ... % Default_Retrosplenial
    15, ... % CinguloOpercular/Action-mode
    35, ... % Frontoparietal
    30, ... % DorsalAttention
    29, ... % Language
    22, ... % Salience/MedialParietal
    30, ... % Visual_Dorsal/VentralStream
    20, ... % Visual_Lateral
    25, ... % Visual_V1
    50, ... % Visual_V5
    27, ... % Somatomotor_Hand
    27, ... % Somatomotor_Face
    22, ... % Somatomotor_Foot
    15, ... % SomatoCognitiveAction
    16, ... % Auditory
    25];    % Premotor/DorsalAttentionII
cfg.networkanalysis_parcel_gordon_debug = true;
% Lynch-side: choose explicit Infomap column from cfg, not the run wrapper.
cfg.networkanalysis_parcel_lynch_column = 6;

%%%%%%%%%%%%%%%%%%%%%%%%%
% JETSTREAM             %
%%%%%%%%%%%%%%%%%%%%%%%%%
cfg.jetstream_root = fullfile(cfg.labDir, 'member_directories', 'jchernicky', 'OODA', 'jetstream');
cfg.jetstream_output_root = fullfile(cfg.jetstream_root, 'outputs', 'subject_outputs');
cfg.jetstream_main = fullfile(cfg.jetstream_root, 'code', 'run_jetstream_main.m');
cfg.jetstream_subject_slurm = fullfile(cfg.jetstream_root, 'code', 'slurm', 'run_jetstream_subject.sh');

%%%%%%%%%%%%%%%%%%%%%%%%%
% JAKEMATCHING SWITCHES  %
%%%%%%%%%%%%%%%%%%%%%%%%%
% Required by Scripts/jakeMatching/code/config/jakeMatching_config.m (errors
% if any is missing, except the optional reuse-template block at the end).
% Values below match jakeMatching's package defaults; edit any line to
% change behavior for this project.

% --- Output location ---
% Where jakeMatching WRITES its per-subject tree (prep concats/split-halves,
% distance mats, matching outputs), as <output_root>/sub-XX/network_analysis/.
% Inputs (MSHBM parcels, source concat) are always read from cfg.CIFTIoutfolder.
% Defaults to cfg.CIFTIoutfolder; change to e.g. fullfile(cfg.derivsDir,
% 'jakeMatching') to keep outputs out of the postFCproc CIFTI tree.
cfg.jakeMatching_output_root = cfg.CIFTIoutfolder;

% --- Matching method: how FC/spatial scores are computed and combined ---
cfg.jakeMatching_match_space = 'parcel';            % 'parcel' | 'vertexwise'
cfg.jakeMatching_score_method = 'weighted';         % 'weighted' = 0.50*FC + 0.50*spatial; 'product' = literal Lynch/PFM FC_similarity .* spatial_score
cfg.jakeMatching_fc_weight = 0.50;
cfg.jakeMatching_spatial_weight = 0.50;
cfg.jakeMatching_fc_match_top_frac = 0.05;
cfg.jakeMatching_fc_match_threshold_mode = 'weighted';
cfg.jakeMatching_spatial_match_top_frac = 1;
cfg.jakeMatching_spatial_match_threshold_mode = 'weighted';
cfg.jakeMatching_use_density_weights = 1;           % 0/1: use bundled density map to vary FC/spatial weighting
cfg.jakeMatching_density_min_fc_weight = 0.10;
cfg.jakeMatching_density_max_fc_weight = 0.90;

% --- SNR/motor-stripe masking (BOTH parcel and vertex modes) ---
% jakeMatching_use_mask is the single on/off switch for both units: 1 =
% censor low-tSNR/motor-striped cortex (parcel drops whole parcels; vertex
% leaves those vertices unassigned), 0 = assign everything. Default below
% reproduces old behavior (on whenever cfg.derivsDir is set).
cfg.jakeMatching_use_mask = double(isfield(cfg, 'derivsDir') && ~isempty(cfg.derivsDir));
cfg.networkanalysis_parcel_template_use_mask = cfg.jakeMatching_use_mask; % legacy alias (still validated as required)
cfg.networkanalysis_parcel_template_xdistance_mm = 20;      % parcel-neighborhood exclusion radius (mm)
% cfg.networkanalysis_parcel_gordon_motorstripe_score_thresh, _tsnr_bottom_fraction,
% and _tsnr_censor_fraction already set above (NETWORK ANALYSIS section)

% --- Vertexwise-mode-only matching/cleanup parameters ---
cfg.jakeMatching_vertexwise_distance_exclusion_mm = 20;
cfg.jakeMatching_vertexwise_chunk_size = 128;
cfg.jakeMatching_vertexwise_cleanup_min_component_vertices = 25;
cfg.jakeMatching_vertexwise_cleanup_max_iter = 2;
cfg.jakeMatching_vertexwise_cleanup_mode = 'neighbor_majority';
cfg.jakeMatching_vertexwise_write_raw_assignment = 1;
cfg.jakeMatching_vertexwise_write_vertex_scores = 1;

% --- Output/diagnostic write switches (large files; turn off to save disk/time) ---
cfg.jakeMatching_write_mean_dtseries = 1;
cfg.jakeMatching_write_seedmaps = 1;
cfg.jakeMatching_write_corrmat = 1;
cfg.jakeMatching_make_corrmat_plot = 1;
cfg.jakeMatching_auto_capture = 1;                  % Workbench screenshot of final assignment

% --- Rest concat / subcortical regression build behavior ---
cfg.jakeMatching_run_subcortical_regression = 1;
cfg.jakeMatching_build_concat_cifti = 1;             % build/reuse concat before matching if needed
cfg.jakeMatching_force_concat_cifti = 0;             % rebuild even if an existing concat is found
jm_distance_nworkers = str2double(getenv('OMP_NUM_THREADS'));
if isnan(jm_distance_nworkers) || jm_distance_nworkers < 1
    jm_distance_nworkers = 1;
end
cfg.jakeMatching_distance_nworkers = jm_distance_nworkers;   % workers for building the grayordinate distance matrix
% cfg.networkanalysis_subcortical_regression_distance_mm already set above (NETWORK ANALYSIS section)

% --- Reuse existing corrmat/distmat/concat instead of rebuilding (optional) ---
% '%s' is filled in with the bare subject ID when jakeMatching runs.
% cfg.jakeMatching_input_cifti_template = fullfile(cfg.CIFTIoutfolder, ...
%     'sub-%s', 'network_analysis', 'prep', 'concat', 'sub-%s_task-rest_concat.dtseries.nii');
% cfg.jakeMatching_distance_matrix_template = fullfile(cfg.CIFTIoutfolder, ...
%     'sub-%s', 'network_analysis', 'prep', 'distance', 'DistanceMatrix.mat');
% cfg.jakeMatching_parcel_distance_template = fullfile(cfg.CIFTIoutfolder, ...
%     'sub-%s', 'network_analysis', 'parcels', 'infomap', 'sub-%s_parcel_distance.mat');

%%%%%%%%%%%%%%%%%%%%%%%%%
% STANDALONE SCAN       %
%%%%%%%%%%%%%%%%%%%%%%%%%
% Explicit QC-retained run selection; SCAN never falls back to discovered runs.
cfg.analyses_datalist = cfg.qc_datalist_file;
cfg.scan.cifti_toolbox = fullfile(cfg.scripts_dir, 'Scripts_general', ...
    'Workbench_Scripts', 'cifti-matlab-master');
cfg.scan.prior_file = fullfile(cfg.scripts_dir, 'jakeMatching', 'code', 'priors', 'priors_ZL.mat');
% Supply authoritative resources; empty fields intentionally fail preflight.
cfg.scan.prior_identity_file = '';
cfg.scan.motor_mask_file = ''; % supplied Face_dependence_regression_ROIs.dscalar.nii, map 1
scan_cache_dir = fullfile(cfg.CIFTIoutfolder, sprintf('sub-%s', sub), ...
    'network_analysis', 'jakeMatching_SCAN', 'cache');
cfg.scan.cache_file = fullfile(scan_cache_dir, sprintf('sub-%s_SCAN_subcortreg.dtseries.nii', sub));
cfg.scan.cache_manifest = fullfile(scan_cache_dir, 'cache_manifest.mat');
cfg.scan.fc_similarity_thresholds = .20; % experimental spatial FC correlation; optional [.15 .20 .25]
cfg.scan.seed_fraction = .05;
cfg.scan.reference_fraction = .05;
cfg.scan.min_seed_size = 3;
cfg.scan.min_reference_size = 3;
cfg.scan.co_margin = 0; % strict CO-minus-best-effector > margin
cfg.scan.max_iterations = 50;
cfg.scan.chunk_size = 64;
cfg.scan.temporal_split = true;

end
