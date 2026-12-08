%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws a bubble cloud again after one of its properties is dot-set. The C++
% set builtin calls this with the chart; the bubbles, labels and legend of its
% axes are deleted and drawn from the live property values.
function bubblecloudRefresh(h)
  if numel(h) ~= 1 || ~isgraphics(h)
    return
  end
  children = get(h, 'Children');
  for k = 1:numel(children)
    ax = children(k);
    if isgraphics(ax, 'axes') && isstruct(ax.UserData) && isfield(ax.UserData, 'GroupLevels')
      legend(ax, 'off');
      delete(get(ax, 'Children'));
      bubblecloudDraw(h, ax);
      return
    end
  end
end
%=============================================================================
