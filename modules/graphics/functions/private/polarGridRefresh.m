%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Rebuild the static .m polar grid after a grid property changed by dot-set.
% Called from the C++ set path so that ThetaZeroLocation, ThetaDir, RColor,
% ThetaColor, RGrid and ThetaGrid stay in sync with the plotted data.
% With onlyOnNewLimits true (a data change), the grid is drawn again only when
% the automatic radial limits move. With restyleOnly true (grid colors, alphas or
% line styles), the lines drawn take their new style in place.
function polarGridRefresh(ax, onlyOnNewLimits, restyleOnly)
  if nargin < 1 || ~polarIsAxes(ax)
    return
  end
  if nargin > 1 && onlyOnNewLimits
    polarRefresh(ax, polarGetState(ax, false), true, true);
    return
  end
  if nargin > 2 && restyleOnly
    polarRefresh(ax, polarGetState(ax, false), false, false, true);
    return
  end
  polarSetStateAndRefresh(ax, polarGetState(ax));
end
%=============================================================================
