function status = ooda_run_r(rscript, rfile, logfile)
% ooda_run_r  Run an R script with Rscript, writing R's output to a log file.
%
%   status = ooda_run_r(rscript, rfile, logfile)     status 0 = success
%
% On Windows the command is put in a small .bat file first, because nested
% quotes (needed for paths with spaces, e.g. "Program Files") are unreliable
% when typed straight into system().

if ispc
    [d, n] = fileparts(rfile);
    bat = fullfile(d, [n '_run.bat']);
    fid = fopen(bat, 'wt');
    fprintf(fid, '@echo off\n');
    fprintf(fid, '"%s" "%s" > "%s" 2>&1\n', rscript, rfile, logfile);
    fprintf(fid, 'exit /b %%ERRORLEVEL%%\n');
    fclose(fid);
    status = system(['"' bat '"']);
else
    cmd = sprintf('env -u DYLD_LIBRARY_PATH -u DYLD_FRAMEWORK_PATH "%s" "%s" > "%s" 2>&1', ...
        rscript, rfile, logfile);
    status = system(cmd);
end
end
