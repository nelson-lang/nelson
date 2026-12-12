%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = gpurng(varargin)
  % gpurng(seed), gpurng('default'), gpurng('shuffle'), gpurng(settings), settings = gpurng
  narginchk(0, 2);
  nargoutchk(0, 1);
  [seed, position] = nelson.gpu.internal.rng();
  previous = struct('Type', 'CounterHash', 'Seed', seed, 'State', position);
  if nargin == 0
    varargout{1} = previous;
    return
  end
  if nargin == 2
    generator = varargin{2};
    if ~(ischar(generator) || isstring(generator)) || ~any(strcmpi(generator, {'CounterHash', 'twister'}))
      error('Nelson:gpuArray:invalidGenerator', 'gpurng: ''CounterHash'' expected as generator.');
    end
  end
  value = varargin{1};
  if isstruct(value)
    nelson.gpu.internal.rng(value.Seed, value.State);
  elseif ischar(value) || isstring(value)
    if strcmpi(value, 'default')
      nelson.gpu.internal.rng(0);
    elseif strcmpi(value, 'shuffle')
      c = clock();
      nelson.gpu.internal.rng(mod(floor(1e6 * c(6)) + 60 * floor(c(5)) + 3600 * floor(c(4)), 2^32));
    else
      error('Nelson:gpuArray:invalidRngSeed', 'gpurng: a seed, ''default'', ''shuffle'' or settings expected.');
    end
  elseif isnumeric(value) && isscalar(value) && value >= 0 && value == fix(value) && value < 2^32
    nelson.gpu.internal.rng(value);
  else
    error('Nelson:gpuArray:invalidRngSeed', 'gpurng: a seed, ''default'', ''shuffle'' or settings expected.');
  end
  if nargout > 0
    varargout{1} = previous;
  end
end
%=============================================================================
