%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function color = getColorAndUpdateIndex(go)
  % color of the next series of go; the axes then reserves the series index for the
  % object about to be built and moves ColorOrderIndex and LineStyleOrderIndex on as
  % LineStyleCyclingMethod says
  colorOrder = go.ColorOrder;
  if isempty(colorOrder)
    color = [0 0 0];
    return;
  end
  nbColors = size(colorOrder, 1);
  colorIndex = mod(go.ColorOrderIndex, nbColors);
  if (colorIndex == 0)
    colorIndex = nbColors;
  elseif (colorIndex < 0)
    colorIndex = 1;
  end
  color = colorOrder(colorIndex, :);
  nelson.graphics.internal.seriesCycle(go);
end
%=============================================================================
