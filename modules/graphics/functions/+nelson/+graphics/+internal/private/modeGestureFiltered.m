%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function filtered = modeGestureFiltered(f, value)
  % Whether the ButtonDownFilter took the current mode gesture of a figure:
  % modeGestureFiltered(f) reads it, modeGestureFiltered(f, value) sets it.
  persistent figures
  if isempty(figures)
    figures = [];
  end
  key = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  if nargin > 1
    figures = setdiff(figures, key);
    if value
      figures(end + 1) = key;
    end
  end
  filtered = any(figures == key);
end
%=============================================================================
