%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = newplotResetsAxes(target)
  % True when newplot on this target (empty: the current axes) resets the axes, which then
  % gets the frame of a new plot (Box on).
  if isempty(target)
    fig = groot().CurrentFigure;
    if isempty(fig) || ~isscalar(fig.CurrentAxes) || ~isgraphics(fig.CurrentAxes, 'axes')
      tf = true;
      return
    end
    ax = fig.CurrentAxes;
  elseif isgraphics(target, 'axes')
    ax = target;
  else
    ax = ancestor(target, 'axes');
  end
  tf = ~isempty(ax) && any(strcmp(ax.NextPlot, {'replace', 'replaceall'}));
end
%=============================================================================
