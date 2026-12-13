%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function k = ksdensityKernel(kernel, z, isCdf)
  % kernel density or cumulative values at the scaled distances z; a custom kernel is used as given
  switch kernel.name
    case 'normal'
      if isCdf
        k = 0.5 * erfc(-z / sqrt(2));
      else
        k = exp(-0.5 * z .^ 2) / sqrt(2 * pi);
      end
    case 'box'
      if isCdf
        k = min(max((z + sqrt(3)) / (2 * sqrt(3)), 0), 1);
      else
        k = double(abs(z) <= sqrt(3)) / (2 * sqrt(3));
      end
    case 'triangle'
      if isCdf
        u = min(max(z / sqrt(6), -1), 1);
        k = 0.5 + u - sign(u) .* u .^ 2 / 2;
      else
        k = max(0, 1 - abs(z) / sqrt(6)) / sqrt(6);
      end
    case 'epanechnikov'
      if isCdf
        u = min(max(z / sqrt(5), -1), 1);
        k = 0.5 + 0.75 * (u - u .^ 3 / 3);
      else
        k = max(0, 1 - z .^ 2 / 5) * (3 / (4 * sqrt(5)));
      end
    otherwise
      k = kernel.fun(z);
  end
end
%=============================================================================
