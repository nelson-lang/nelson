%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function disableDefaultInteractivity(ax)
  % disableDefaultInteractivity(ax)
  % turns off the built-in axes interactions (drag to pan, scroll to zoom)
  narginchk(1, 1);
  if (~isscalar(ax) || ~(isgraphics(ax, 'axes') || isgraphics(ax, 'polaraxes')))
    error('Nelson:graphics:interaction:InvalidInputAxes', 'Input must be an axes handle.');
  end
  nelson.graphics.internal.defaultInteractivity(ax, 'off');
end
%=============================================================================
