%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = modeContextMenuValue(value)
  % The ContextMenu of a mode object: [] or a context menu.
  if isempty(value) && isnumeric(value)
    value = [];
    return
  end
  if ~(isscalar(value) && isgraphics(value, 'uicontextmenu'))
    error('Nelson:graphics:invalidModeContextMenu', 'ContextMenu must be a context menu or [].');
  end
end
%=============================================================================
