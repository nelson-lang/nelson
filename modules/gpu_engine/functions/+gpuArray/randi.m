%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = randi(varargin)
  % the values are drawn on the device: floor(rand * count) + first
  narginchk(1, Inf);
  limits = varargin{1};
  if isscalar(limits)
    first = 1;
    last = limits;
  else
    first = limits(1);
    last = limits(2);
  end
  if last < first || first ~= fix(first) || last ~= fix(last)
    error('Nelson:gpuArray:invalidRandiLimits', 'randi: integer limits with first <= last expected.');
  end
  r = floor(rand(varargin{2:end}, 'gpuArray') * single(last - first + 1)) + single(first);
  r = min(r, single(last));
end
%=============================================================================
