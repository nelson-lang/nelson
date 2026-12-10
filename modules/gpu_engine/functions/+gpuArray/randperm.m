%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = randperm(n, k)
  % a permutation from the order of device random numbers
  narginchk(1, 2);
  if nargin < 2
    k = n;
  end
  if k > n
    error('Nelson:gpuArray:invalidRandpermSize', 'randperm: K must be less than or equal to N.');
  end
  [~, p] = sort(rand(1, n, 'gpuArray'));
  r = p(1:k);
end
%=============================================================================
