%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function legacyPolarGrid(ax, dataMaxRadius)
  % the polar grid of polar, rose and compass drawn in a cartesian axes:
  % a disc, rings with their radius, spokes every 30 degrees and their angle
  if isempty(dataMaxRadius) || ~isfinite(dataMaxRadius) || dataMaxRadius <= 0
    [radiusMax, ringCount] = radialScale(ax, 1);
  else
    [radiusMax, ringCount] = radialScale(ax, dataMaxRadius);
  end
  textColor = get(ax, 'XColor');
  gridColor = [217 217 217] / 255;
  angles = linspace(0, 2 * pi, 101);
  xUnit = cos(angles);
  yUnit = sin(angles);
  patch(ax, 'XData', xUnit * radiusMax, 'YData', yUnit * radiusMax, ...
    'FaceColor', get(ax, 'Color'), 'EdgeColor', textColor, 'HandleVisibility', 'off');
  % ring labels along the direction at 82 degrees
  labelDirection = [cosd(82) sind(82)];
  step = radiusMax / ringCount;
  for radius = step * (1:ringCount)
    line(ax, 'XData', xUnit * radius, 'YData', yUnit * radius, 'Color', gridColor, ...
      'LineStyle', get(ax, 'GridLineStyle'), 'LineWidth', 1, 'HandleVisibility', 'off');
    text(ax, (radius + step / 20) * labelDirection(1), (radius + step / 20) * labelDirection(2), ...
      ['  ' num2str(radius)], 'HorizontalAlignment', 'left', 'VerticalAlignment', 'bottom', ...
      'Color', textColor, 'HandleVisibility', 'off');
  end
  spokes = (1:6) * pi / 6;
  for k = 1:numel(spokes)
    line(ax, 'XData', [-1 1] * cos(spokes(k)) * radiusMax, ...
      'YData', [-1 1] * sin(spokes(k)) * radiusMax, 'Color', gridColor, ...
      'LineStyle', get(ax, 'GridLineStyle'), 'LineWidth', 1, 'HandleVisibility', 'off');
  end
  % each spoke has its angle at both ends, 10 percent beyond the disc
  for k = 1:numel(spokes)
    position = 1.1 * radiusMax * [cos(spokes(k)) sin(spokes(k))];
    text(ax, position(1), position(2), int2str(30 * k), 'Color', textColor, ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle', 'HandleVisibility', 'off');
    text(ax, -position(1), -position(2), int2str(mod(30 * k + 180, 360)), 'Color', textColor, ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle', 'HandleVisibility', 'off');
  end
  view(ax, 2);
  set(ax, 'DataAspectRatio', [1 1 1]);
  axis(ax, radiusMax * [-1 1 -1.15 1.15]);
  set(ax, 'Visible', 'off');
end
%=============================================================================
function [radiusMax, ringCount] = radialScale(ax, dataMaxRadius)
  % the axes scales a square around the data: its upper Y limit is the outer ring,
  % its ticks at or above zero give the rings
  probe = line(ax, 'XData', dataMaxRadius * [-1 -1 1 1], 'YData', dataMaxRadius * [-1 1 1 -1], ...
    'HandleVisibility', 'off');
  set(ax, 'DataAspectRatio', [1 1 1]);
  limits = get(ax, 'YLim');
  ticks = get(ax, 'YTick');
  delete(probe);
  radiusMax = limits(2);
  if ~isfinite(radiusMax) || radiusMax <= 0
    radiusMax = dataMaxRadius;
  end
  ringCount = max(nnz(ticks >= 0) - 1, 2);
  if ringCount > 5
    if rem(ringCount, 2) == 0
      ringCount = ringCount / 2;
    elseif rem(ringCount, 3) == 0
      ringCount = ringCount / 3;
    end
  end
end
%=============================================================================
