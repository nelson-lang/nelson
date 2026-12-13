%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function level = optimDisplayLevel(display)
  % Display option of the scalar solvers reduced to 'off', 'notify', 'final' or 'iter'
  level = strrep(lower(char(display)), '-detailed', '');
  if strcmp(level, 'none')
    level = 'off';
  elseif ~any(strcmp(level, {'off', 'notify', 'final', 'iter'}))
    level = 'notify';
  end
end
%=============================================================================
