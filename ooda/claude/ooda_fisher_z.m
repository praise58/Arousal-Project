function z = ooda_fisher_z(r)
% ooda_fisher_z  Fisher z (atanh) of correlation matrices; diagonal set to 0.
%   r can be n x n or n x n x nSubjects.
z = atanh(max(min(double(r), 1 - 1e-6), -1 + 1e-6));
for s = 1:size(z, 3)
    sl = z(:, :, s);
    sl(1:size(sl, 1) + 1:end) = 0;
    z(:, :, s) = sl;
end
end
