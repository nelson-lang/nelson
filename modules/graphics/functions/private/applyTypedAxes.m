%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Shows datetime, duration or categorical values along the axes of parent that
% typedAxisInputs found typed.
function applyTypedAxes(parent, kinds)
  if isempty(kinds)
    return
  end
  ax = parent;
  if ~isgraphics(ax, 'axes')
    ax = ancestor(parent, 'axes');
  end
  for k = 1:numel(kinds)
    if kinds(k).isDate
      applyDatetimeAxis(ax, kinds(k).axisName, kinds(k).durationFormat, kinds(k).dateFormat);
    else
      nelson.graphics.internal.axisCategorical(ax, kinds(k).axisName, kinds(k).categories);
    end
  end
end
%=============================================================================
