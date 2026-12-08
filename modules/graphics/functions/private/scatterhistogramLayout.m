%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Places and styles the scatter axes and the two marginal histogram axes of a
% scatter histogram chart from its live properties (location, proportion,
% directions, font size, position constraint, labels).
% Used by scatterhistogram.m (creation) and scatterhistogramRefresh.m.
function scatterhistogramLayout(chart)
  state = chart.UserData;
  if ~isstruct(state) || ~isfield(state, 'ScatterAxes') || ~isgraphics(state.ScatterAxes)
    return
  end
  axScatter = state.ScatterAxes;
  axX = state.XHistogramAxes;
  axY = state.YHistogramAxes;
  location = lower(char(chart.ScatterPlotLocation));
  xOnTop = any(strcmp(location, {'southwest', 'southeast'}));
  applyAxesStyle(chart, axScatter, axX, axY);
  applyLabels(chart, axScatter, axX, xOnTop);
  applyCountLimits(axX, axY, state);
  parentSize = containerPixelSize(chart.Parent);
  if any(parentSize <= 0)
    return
  end
  if strcmpi(char(chart.PositionConstraint), 'innerposition')
    boxes = innerLayout(chart, axScatter, parentSize, location);
  else
    boxes = outerLayout(chart, axScatter, parentSize, location, xOnTop);
  end
  scale = [parentSize parentSize];
  axScatter.Position = boxes.Scatter ./ scale;
  axX.Position = boxes.XHistogram ./ scale;
  axY.Position = boxes.YHistogram ./ scale;
  storeChartPosition(chart, boxes.Scatter ./ scale);
end
%=============================================================================
function applyAxesStyle(chart, axScatter, axX, axY)
  rulerColor = [0.129 0.129 0.129];
  fontSize = chart.FontSize;
  set(axScatter, 'FontSize', fontSize, 'Box', 'on', 'TickDir', 'in', ...
    'XColor', rulerColor, 'YColor', rulerColor);
  % a marginal histogram only shows its base line
  set(axX, 'FontSize', fontSize, 'Box', 'off', 'TickDir', 'in', 'Color', 'none', ...
    'XTick', [], 'YTick', [], 'XColor', rulerColor, 'YColor', 'none');
  set(axY, 'FontSize', fontSize, 'Box', 'off', 'TickDir', 'in', 'Color', 'none', ...
    'XTick', [], 'YTick', [], 'XColor', 'none', 'YColor', rulerColor);
  % 'down' hangs the bars from a top base line, 'right' grows them from a right one
  if strcmpi(char(chart.XHistogramDirection), 'down')
    set(axX, 'YDir', 'reverse', 'XAxisLocation', 'top');
  else
    set(axX, 'YDir', 'normal', 'XAxisLocation', 'bottom');
  end
  if strcmpi(char(chart.YHistogramDirection), 'right')
    set(axY, 'XDir', 'reverse', 'YAxisLocation', 'right');
  else
    set(axY, 'XDir', 'normal', 'YAxisLocation', 'left');
  end
end
%=============================================================================
function applyLabels(chart, axScatter, axX, xOnTop)
  xlabel(axScatter, char(chart.XLabel));
  ylabel(axScatter, char(chart.YLabel));
  % the title sits above the topmost axes
  if xOnTop
    title(axX, char(chart.Title));
    title(axScatter, '');
  else
    title(axScatter, char(chart.Title));
    title(axX, '');
  end
end
%=============================================================================
function applyCountLimits(axX, axY, state)
  % the count axes are tight to the drawn histograms; a smoothed density takes the
  % automatic limits of its part within the data limits
  if isSmooth(state.XHistogram)
    axX.YLimMode = 'auto';
  else
    limits = countLimits(state.XHistogram, false);
    if ~isempty(limits)
      axX.YLim = limits;
    end
  end
  if isSmooth(state.YHistogram)
    axY.XLimMode = 'auto';
  else
    limits = countLimits(state.YHistogram, true);
    if ~isempty(limits)
      axY.XLim = limits;
    end
  end
end
%=============================================================================
function tf = isSmooth(handles)
  tf = ~isempty(handles) && isgraphics(handles(1)) && strcmp(handles(1).Type, 'line');
end
%=============================================================================
function limits = countLimits(handles, horizontal)
  low = Inf;
  high = -Inf;
  for k = 1:numel(handles)
    h = handles(k);
    if ~isgraphics(h)
      continue
    end
    if isprop(h, 'Values')
      values = [0, h.Values(:).'];
    elseif horizontal
      values = h.XData(:).';
    else
      values = h.YData(:).';
    end
    values = values(isfinite(values));
    if ~isempty(values)
      low = min(low, min(values));
      high = max(high, max(values));
    end
  end
  limits = [];
  if isfinite(low) && isfinite(high) && high > low
    limits = [low high];
  end
end
%=============================================================================
function boxes = outerLayout(chart, axScatter, parentSize, location, xOnTop)
  pt = 96 / 72;
  margin = 10 * pt;
  gap = 5 * pt;
  shrink = 11 * pt;
  fontSize = chart.FontSize;
  % room left by the hidden rulers of the marginal histograms
  xRulerRoom = 0.57 * fontSize * pt;
  yRulerRoom = 0.3 * fontSize * pt;
  titleRoom = 0;
  if xOnTop && ~isempty(char(chart.Title))
    titleRoom = 0.99 * fontSize * pt;
  end
  inset = axScatter.TightInset .* [parentSize parentSize];
  outer = chart.OuterPosition .* [parentSize parentSize];
  % the histograms are as thick as the shorter side allows, whatever the location
  availableWidth = outer(3) - (margin + inset(1)) - margin;
  availableHeight = outer(4) - (margin + inset(2)) - (margin + xRulerRoom + titleRoom);
  thickness = max(0, (1 - chart.ScatterPlotProportion) * (min(availableWidth, availableHeight) - shrink));
  xLeft = any(strcmp(location, {'southwest', 'northwest'}));
  if xLeft
    left = margin + inset(1);
    gapX = gap;
    right = margin;
    scatterLeft = left;
    yHistLeft = 0;
  else
    left = margin + yRulerRoom;
    gapX = inset(1) + gap + yRulerRoom;
    right = margin;
    scatterLeft = left + thickness + gapX;
    yHistLeft = left;
  end
  scatterWidth = outer(3) - left - right - gapX - thickness;
  if xLeft
    yHistLeft = scatterLeft + scatterWidth + gapX;
  end
  if xOnTop
    bottom = margin + inset(2);
    if ~xLeft
      % with the y histogram on the left, the reference also keeps a gap below the scatter
      bottom = bottom + gap;
    end
    gapY = gap;
    top = margin + xRulerRoom + titleRoom;
    scatterBottom = bottom;
  else
    bottom = margin + xRulerRoom;
    gapY = inset(2) + gap + xRulerRoom;
    top = margin + inset(4);
    scatterBottom = bottom + thickness + gapY;
  end
  scatterHeight = outer(4) - bottom - top - gapY - thickness;
  if xOnTop
    xHistBottom = scatterBottom + scatterHeight + gapY;
  else
    xHistBottom = bottom;
  end
  scatterWidth = max(scatterWidth, 1);
  scatterHeight = max(scatterHeight, 1);
  boxes.Scatter = [outer(1) + scatterLeft, outer(2) + scatterBottom, scatterWidth, scatterHeight];
  boxes.XHistogram = [boxes.Scatter(1), outer(2) + xHistBottom, scatterWidth, max(thickness, 1)];
  boxes.YHistogram = [outer(1) + yHistLeft, boxes.Scatter(2), max(thickness, 1), scatterHeight];
end
%=============================================================================
function boxes = innerLayout(chart, axScatter, parentSize, location)
  pt = 96 / 72;
  inner = chart.InnerPosition .* [parentSize parentSize];
  p = chart.ScatterPlotProportion;
  % the histograms follow the scatter size, never taller than the room above it
  thickness = min((1 - p) / p * min(inner(3), inner(4)), parentSize(2) - inner(4));
  thickness = max(thickness, 1);
  gap = min(5 * pt, 0.086 * thickness);
  inset = axScatter.TightInset .* [parentSize parentSize];
  fontSize = chart.FontSize;
  switch location
    case 'southwest'
      xHistBottom = inner(2) + inner(4) + gap;
      yHistLeft = inner(1) + inner(3) + gap;
    case 'southeast'
      xHistBottom = inner(2) + inner(4) + gap;
      yHistLeft = inner(1) - inset(1) - gap - 0.3 * fontSize * pt - thickness;
    case 'northeast'
      xHistBottom = inner(2) - inset(2) - gap - 0.57 * fontSize * pt - thickness;
      yHistLeft = inner(1) - inset(1) - gap - 0.3 * fontSize * pt - thickness;
    otherwise
      xHistBottom = inner(2) - inset(2) - gap - 0.57 * fontSize * pt - thickness;
      yHistLeft = inner(1) + inner(3) + gap;
  end
  boxes.Scatter = inner;
  boxes.XHistogram = [inner(1), xHistBottom, inner(3), thickness];
  boxes.YHistogram = [yHistLeft, inner(2), thickness, inner(4)];
end
%=============================================================================
function storeChartPosition(chart, position)
  % the chart Position is its scatter axes; storing it must not switch the
  % position constraint nor lay the chart out again
  if isequal(round(chart.InnerPosition * 1e6), round(position * 1e6))
    return
  end
  constraint = char(chart.PositionConstraint);
  state = chart.UserData;
  state.LayoutInProgress = true;
  chart.UserData = state;
  if strcmpi(constraint, 'outerposition')
    outer = chart.OuterPosition;
    chart.InnerPosition = position;
    chart.Position = position;
    chart.PositionConstraint = constraint;
    chart.OuterPosition = outer;
  end
  state.LayoutInProgress = false;
  chart.UserData = state;
end
%=============================================================================
function sz = containerPixelSize(parent)
  sz = [0 0];
  if isempty(parent) || ~isgraphics(parent)
    return
  end
  position = getpixelposition(parent);
  sz = position(3:4);
end
%=============================================================================
