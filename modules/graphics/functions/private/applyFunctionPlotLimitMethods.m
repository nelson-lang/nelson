%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% The function plots (fplot, fsurf, fcontour, fimplicit) frame their data
% tightly while keeping automatic limits, so a new range moves the limits.
function applyFunctionPlotLimitMethods(ax)
  if isgraphics(ax, 'axes')
    set(ax, 'XLimitMethod', 'tight', 'YLimitMethod', 'tight', 'ZLimitMethod', 'tight');
  end
end
%=============================================================================
