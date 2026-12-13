%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function out = optimTestScalarLog(f, x)
  % evaluates f(x) and records x; optimTestScalarLog('reset') clears and optimTestScalarLog('points') reads the list
  persistent points
  if ischar(f)
    if strcmp(f, 'reset')
      points = [];
    end
    out = points;
    return
  end
  points(end + 1) = x;
  out = f(x);
end
%=============================================================================
