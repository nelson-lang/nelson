%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function f = ksdensityProductSum(kernel, t, centers, w, bw, isCdf, support, windowed)
  % weighted sums of per-column kernel products of two-column data at the transformed points t
  m = size(t, 1);
  n = size(centers, 1);
  f = zeros(m, 1);
  if m == 0 || n == 0
    return
  end
  w = w(:)';
  if strcmp(kernel.name, 'custom')
    for i = 1:m
      f(i) = w * customProductLocal(kernel, t(i, :), centers, bw, isCdf, support);
    end
    return
  end
  blockSize = max(1, floor(2 ^ 20 / n));
  for first = 1:blockSize:m
    index = (first:min(first + blockSize - 1, m))';
    k = 1;
    far = false;
    above = true;
    for j = 1:2
      [v, z] = columnKernelLocal(kernel, t(index, j), centers(:, j)', bw(j), isCdf, support(j));
      k = k .* v;
      if windowed && isCdf
        far = far | z < -4;
        above = above & z > 4;
      elseif windowed
        far = far | abs(z) > 4;
      end
    end
    if windowed
      % data more than 4 bandwidths away in a column add nothing, or their full weight to the cdf
      if isCdf
        k(above) = 1;
      end
      k(far) = 0;
    end
    f(index) = k * w';
  end
end
%=============================================================================
function k = customProductLocal(kernel, t, centers, bw, isCdf, support)
  % a custom kernel gets the n-by-2 scaled differences for the density, one column for the cdf
  if ~isCdf && ~any(strcmp({support.kind}, 'reflection'))
    k = prod(kernel.fun((t - centers) ./ bw), 2) / prod(bw);
    return
  end
  k = 1;
  for j = 1:2
    k = k .* columnKernelLocal(kernel, t(j), centers(:, j), bw(j), isCdf, support(j));
  end
end
%=============================================================================
function [v, z] = columnKernelLocal(kernel, t, c, h, isCdf, s)
  % kernel values of one column with the reflected copies of the data; the cdf starts at the lower bound
  z = (t - c) / h;
  bounds = [];
  if strcmp(s.kind, 'reflection')
    bounds = [s.L, s.U];
    bounds = bounds(isfinite(bounds));
  end
  v = ksdensityKernel(kernel, z, isCdf);
  for b = bounds
    v = v + ksdensityKernel(kernel, (t - (2 * b - c)) / h, isCdf);
  end
  if isCdf && ~isempty(bounds) && isfinite(s.L)
    v = v - ksdensityKernel(kernel, (s.L - c) / h, true);
    for b = bounds
      v = v - ksdensityKernel(kernel, (s.L - (2 * b - c)) / h, true);
    end
  end
  if ~isCdf
    v = v / h;
  end
end
%=============================================================================
