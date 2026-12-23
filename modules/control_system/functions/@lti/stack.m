%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = stack(dimension, varargin)
  % sys = stack(dimension, sys1, sys2, ...) puts models in an array
  narginchk(2, Inf);
  nargoutchk(0, 1);
  if ~isnumeric(dimension) || ~isscalar(dimension) || dimension < 1 || dimension ~= fix(dimension)
    error('Nelson:validators:mustBePositiveInteger', '%s must be a positive integer.', 'First argument');
  end
  lists = cell(1, numel(varargin));
  for k = 1:numel(lists)
    if ~islti(varargin{k})
      varargin{k} = tf(varargin{k});
    end
    lists{k} = lti.modelList(varargin{k});
  end
  sys = lti.arrayOfModels(cat(dimension, lists{:}));
end
%=============================================================================
