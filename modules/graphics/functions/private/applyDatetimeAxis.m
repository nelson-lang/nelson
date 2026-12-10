%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Puts the requested axis ('x', 'y' or 'z') into date mode after data that was
% originally a datetime array has been plotted as serial date numbers. The
% ruler keeps numeric coordinates but the tick labels are formatted as dates,
% so the axis reads as a temporal axis.
% With durationFormat, the data was a duration array: the axis becomes a
% duration axis showing that format. dateFormat is the display format of the
% datetime data: the limits and ticks read back in it when it suits their spacing.
function applyDatetimeAxis(parent, whichAxis, durationFormat, dateFormat)
  if isgraphics(parent, 'hggroup')
    ax = ancestor(parent, 'axes');
  else
    ax = parent;
  end
  if isempty(ax) || ~isgraphics(ax, 'axes')
    return
  end
  upperAxis = upper(whichAxis);
  if nargin > 2 && ~isempty(durationFormat)
    set(ax, [upperAxis, 'AxisScaleKind'], 'duration', ...
      [upperAxis, 'AxisDurationUnit'], durationStorageUnit(durationFormat), ...
      [upperAxis, 'TickLabelFormat'], durationFormat);
    return
  end
  % Persistent date mode: the ruler (Axes.XAxis / YAxis / ZAxis) reports a
  % DatetimeRuler and steps by calendar units; its ticks, labels and label format
  % stay automatic until they are given.
  dataFormat = '';
  if nargin > 3
    dataFormat = dateFormat;
  end
  set(ax, [upperAxis, 'AxisScaleKind'], 'datetime', [upperAxis, 'AxisDatetimeFormat'], dataFormat, ...
    [upperAxis, 'TickMode'], 'auto', [upperAxis, 'TickLabelMode'], 'auto');
end
%=============================================================================
