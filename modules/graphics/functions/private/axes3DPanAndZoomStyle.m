%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function style = axes3DPanAndZoomStyle(ax)
  % The 3-D pan and zoom style of each axes of ax ('limits' or 'camera'), in a
  % cell column.
  if isempty(ax) || ~all(isgraphics(ax(:), 'axes'))
    error('Nelson:graphics:invalidModeAxes', 'Axes objects expected.');
  end
  ax = ax(:);
  style = repmat({'limits'}, numel(ax), 1);
  for k = 1:numel(ax)
    if isappdata(ax(k), 'Axes3DPanAndZoomStyle')
      style{k} = getappdata(ax(k), 'Axes3DPanAndZoomStyle');
    end
  end
end
%=============================================================================
