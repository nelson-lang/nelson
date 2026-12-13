%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function out = optimTestScalarTrace(x, optimValues, state)
  % output function recording each call; optimTestScalarTrace('reset') clears and optimTestScalarTrace('calls') reads
  persistent calls
  if nargin == 1
    if strcmp(x, 'reset')
      calls = struct('state', {}, 'x', {}, 'funccount', {}, 'fval', {}, 'procedure', {});
    end
    out = calls;
    return
  end
  calls(end + 1) = struct('state', state, 'x', x, 'funccount', optimValues.funccount, ...
    'fval', optimValues.fval, 'procedure', optimValues.procedure);
  out = false;
end
%=============================================================================
