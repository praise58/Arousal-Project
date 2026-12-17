function save_figure_pdf(fig, out_file)
% Save full figure bounds so axis labels outside the plot are not cut off.

set(fig, 'PaperPositionMode', 'auto');
set(fig, 'InvertHardcopy', 'off');

try
    exportgraphics(fig, out_file, 'ContentType', 'vector', 'BackgroundColor', 'current');
catch
    try
        print(fig, out_file, '-dpdf', '-painters', '-bestfit');
    catch
        print(fig, out_file, '-dpdf', '-painters');
    end
end
end
