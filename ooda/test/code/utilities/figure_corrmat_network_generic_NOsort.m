function h = figure_corrmat_network_generic_NOsort(matrix_orig,atlas_params,varargin)
% FROM Tim - works for his network structure

%networks = {'Unlabeled';'SM';'SM (lat)';'CO';'Auditory';'DMN';'Memory';'Visual';'FP';'Salience';'Sub-cortex';'Ventral Attn';'Dorsal Attn';'Cerebellum'};
networks = atlas_params.networks;
colors_new = atlas_params.colors;

matrix = matrix_orig; %(atlas_params.sorti,atlas_params.sorti);

h = figure('Color',[0.8275 0.8275 0.8275], ...
    'Units','pixels', ...
    'Position',[56 143 1400 1250], ...
    'PaperUnits','inches', ...
    'PaperPosition',[0 0 12 11], ...
    'PaperSize',[12 11], ...
    'PaperPositionMode','auto', ...
    'InvertHardcopy','off', ...
    'Renderer','painters'); %[56 143 1095 807]

if nargin>2
    if ~isempty(varargin{1}) & ~isempty(varargin{2})
        climlow = varargin{1};
        climhigh = varargin{2};
        imagesc(matrix,[climlow climhigh]);
    else
        imagesc(matrix);
    end
else
    imagesc(matrix);
end
%load /data/cn5/caterina/PDgrant/scripts/better_jet_colormap.mat;
%colormap(better_jet_colormap_diff);
load('/projects/illinois/las/psych/cgratton/member_directories/croman/GrattonLab-General-Repo-master/FCProcess/better_jet_colormap.mat');
colormap(better_jet_colormap_diff);


vline_new(atlas_params.transitions,'k',3);
hline_new(atlas_params.transitions,'k',3);
tickpos = atlas_params.centers;
%tickpos = [14 44 61 70 84 119 151 168 197 218 234 244 255 262];
%netpos = [0.5 29 59 64 78 91 149 154 185 210 228 241 250 261 264.5];
ax = axis;

set(gca,'XTick',tickpos,'YTick',tickpos,'Xlim',[ax(1) ax(2)],'Ylim',[ax(3) ax(4)]);

% for i = 1:length(networks)
%     rx = rectangle('Position',[netpos(i) 264.5 netpos(i+1)-netpos(i) 50],'FaceColor',[colors_new(i,1) colors_new(i,2) colors_new(i,3)],'Clipping','off','LineWidth',2);
%     ry = rectangle('Position',[-50 netpos(i) 50.5 netpos(i+1)-netpos(i)],'FaceColor',[colors_new(i,1) colors_new(i,2) colors_new(i,3)],'Clipping','off','LineWidth',2);
% end

% Use native axis tick labels instead of free-floating text objects. The
% latter can disappear after the first invisible figure in batch MATLAB.
set(gca,'XTickLabel',networks,'YTickLabel',networks, ...
    'TickLabelInterpreter','none','FontName','Helvetica', ...
    'FontWeight','bold','FontSize',9);
xtickangle(45);
colorbar;

if nargin>4
    if ~isempty(varargin{4})
        title(varargin{4},'FontWeight','bold','FontSize',10);
    end
end

axis square;
set(gca, 'Units', 'normalized', 'Position', [0.18 0.21 0.62 0.62]);
set(gca, 'LooseInset', max(get(gca, 'TightInset'), [0.08 0.08 0.08 0.08]));
