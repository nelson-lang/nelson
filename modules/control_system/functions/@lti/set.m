%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = set(sys, varargin)
  % set(sys, name, value, ...) changes the variable sys
  % sys = set(sys, name, value, ...)
  name = inputname(1);
  sys = applyPropertyPairs(sys, varargin);
  if nargout > 0
    varargout{1} = sys;
    return
  end
  if isempty(name)
    error('Nelson:control_system:setVariable', 'The first argument must be a variable.');
  end
  assignin('caller', name, sys);
end
%=============================================================================
