%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function S = sprandsym(varargin)
  % sprandsym(..., 'like', p): a random sparse symmetric matrix on the device, like the gpuArray p (its values are drawn on the host)
  args = splitLike(varargin);
  % the caller asked for a device array: random values need no precision warning
  state = warning('query', 'Nelson:gpuArray:doubleToSingle');
  warning('off', 'Nelson:gpuArray:doubleToSingle');
  cleanup = onCleanup(@() warning(state.state, 'Nelson:gpuArray:doubleToSingle'));
  S = gpuArray(sprandsym(args{:}));
end
%=============================================================================
