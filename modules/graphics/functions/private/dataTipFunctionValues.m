%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% The values of a data tip row given as a function: of the x data (one input),
% or of the x and y data (two inputs). Called by the engine for each data tip.
%=============================================================================
function values = dataTipFunctionValues(fn, x, y)
  if nargin(fn) == 1
    values = fn(x);
  else
    values = fn(x, y);
  end
end
%=============================================================================
