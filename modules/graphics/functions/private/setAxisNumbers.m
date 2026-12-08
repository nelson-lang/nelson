%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Sets limits or ticks computed as numbers: an axis that shows datetime,
% duration or categorical values takes them as values of its own type.
function setAxisNumbers(ax, propertyName, values)
  axisName = upper(propertyName(1));
  kind = ax.([axisName, 'AxisScaleKind']);
  if any(strcmp(kind, {'datetime', 'duration'}))
    values = rulerTypedValue(values, ax, axisName, kind);
  end
  set(ax, propertyName, values);
end
%=============================================================================
