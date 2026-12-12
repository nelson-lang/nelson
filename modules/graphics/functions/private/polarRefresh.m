%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function polarRefresh(ax, state, manageDrawLater, onlyOnNewLimits, restyleOnly)
  % onlyOnNewLimits: the grid is drawn again only when the automatic radial
  % limits move; otherwise only the data handles of the state are stored.
  % restyleOnly: only the colors, alphas or line styles of the grid lines changed;
  % the lines drawn take them in place.
  if ~polarIsAxes(ax)
    return
  end
  if nargin < 2
    state = polarGetState(ax, false);
  end
  if nargin < 3
    manageDrawLater = true;
  end
  if nargin > 4 && restyleOnly && restyleGrid(ax, state)
    return
  end
  if nargin > 3 && onlyOnNewLimits && all(isgraphics(state.GridHandles))
    state.DataHandles = validDataHandles(state.DataHandles, ax);
    previousLimits = state.RLim;
    state = updateAutoRadiusLimits(state);
    if isequal(state.RLim, previousLimits)
      ax.UserData = state;
      return
    end
  end
  fig = [];
  previousDrawLater = [];
  if manageDrawLater
    [fig, previousDrawLater] = polarBeginDrawLater(ax);
  end
  try
    deleteValidHandles(state.GridHandles);
    state.GridHandles = gobjects(0, 1);
    state.DataHandles = validDataHandles(state.DataHandles, ax);
    % a span wider than a full turn is drawn as one turn from its start
    givenThetaLim = state.ThetaLim;
    state.ThetaLim = drawnThetaLim(state.ThetaLim, state.ThetaAxisUnits);
    state = updateAutoRadiusLimits(state);
    if strcmp(state.RTickMode, 'auto')
      state.RTick = polarNiceTicks(state.RLim);
    end
    if strcmp(state.ThetaTickMode, 'auto')
      state.ThetaTick = automaticThetaTicks(state.ThetaLim, state.ThetaAxisUnits);
    end
    style = polarStyle(ax, state);
    if strcmp(state.RTickLabelMode, 'auto')
      state.RTickLabel = polarFormatTickLabels(state.RTick, false);
      state.RTickLabel = formattedLabels(state.RTick, style.R.Format, state.RTickLabel);
    end
    if strcmp(state.ThetaTickLabelMode, 'auto')
      state.ThetaTickLabel = polarThetaTickLabels(state.ThetaTick, state.ThetaLim, state.ThetaAxisUnits);
      state.ThetaTickLabel = formattedLabels(state.ThetaTick, style.Theta.Format, state.ThetaTickLabel);
    end
    maxRadius = max(abs(state.RLim));
    if maxRadius <= 0 || ~isfinite(maxRadius)
      maxRadius = 1;
    end
    [xLimits, yLimits] = polarVisibleLimits(state.ThetaLim, maxRadius, ...
      state.ThetaAxisUnits, polarZeroOffset(state), polarDirSign(state));
    % 'axis off' on a polar axes hides the grid, labels and the background disc,
    % leaving only the plotted data. The disc is the axes Color, so drop it to
    % 'none' (the figure shows through); the grid/labels are created hidden below.
    gridVisible = polarGridVisibleValue(state);
    if strcmp(gridVisible, 'off')
      discColor = 'none';
    else
      discColor = [1 1 1];
    end
    % the disc color is internal: ColorMode stays as the user left it
    colorMode = get(ax, 'ColorMode');
    set(ax, 'XLim', xLimits, 'YLim', yLimits, ...
      'PolarAxes', 'on', 'Box', 'off', 'Color', discColor, 'ColorMode', colorMode, ...
      'XTick', [], 'YTick', [], 'DataAspectRatio', [1 1 1], ...
      'PlotBoxAspectRatio', [1 1 1]);
    [state.GridHandles, gridLines, gridLabels, state.GridParts] = ...
      drawPolarGrid(ax, state, maxRadius, gridVisible, style);
    reorderPolarChildren(ax, state, gridLines, gridLabels);
    state.ThetaLim = givenThetaLim;
    polarSetState(ax, state);
    if manageDrawLater
      polarEndDrawLater(fig, previousDrawLater);
    end
  catch exception
    if manageDrawLater
      polarEndDrawLater(fig, previousDrawLater);
    end
    error(exception.message);
  end
end
%=============================================================================
function deleteValidHandles(handles)
  if isempty(handles)
    return
  end
  try
    delete(handles);
  catch
    for k = 1:numel(handles)
      try
        delete(handles(k));
      catch
      end
    end
  end
end
%=============================================================================
function handles = validDataHandles(handles, ax)
  if isempty(handles)
    handles = gobjects(0, 1);
    return
  end
  valid = isgraphics(handles);
  handles = handles(valid);
  keep = false(size(handles));
  for k = 1:numel(handles)
    keep(k) = (isgraphics(handles(k), 'line') || isgraphics(handles(k), 'functionline') ...
      || isgraphics(handles(k), 'compassplot') || isgraphics(handles(k), 'bubblechart') ...
      || isgraphics(handles(k), 'polarregion')) && isequal(handles(k).Parent, ax);
  end
  handles = handles(keep);
  handles = handles(:);
end
%=============================================================================
function state = updateAutoRadiusLimits(state)
  if ~strcmp(state.RLimMode, 'auto')
    return
  end
  maxRadius = 0;
  for k = 1:numel(state.DataHandles)
    h = state.DataHandles(k);
    if ~isprop(h, 'AffectAutoLimits') || ~strcmp(h.AffectAutoLimits, 'off')
      maxRadius = max([maxRadius, dataRadii(h)]);
    end
  end
  state.RLim = polarNiceRLimit(maxRadius);
end
%=============================================================================
function r = dataRadii(h)
  % the finite radii of a plot, or the finite radius bounds of a region
  if isgraphics(h, 'polarregion')
    r = h.RadiusSpan;
  else
    r = h.RData;
  end
  r = abs(r(isfinite(r)));
  r = r(:)';
end
%=============================================================================
function vis = polarGridVisibleValue(state)
  vis = 'on';
  if isfield(state, 'GridVisible') && strcmp(state.GridVisible, 'off')
    vis = 'off';
  end
end
%=============================================================================
function [handles, gridLines, gridLabels, parts] = drawPolarGrid(ax, state, maxRadius, gridVisible, style)
  thetaLim = thetaValuesToRadians(state.ThetaLim, state.ThetaAxisUnits);
  theta = linspace(thetaLim(1), thetaLim(2), 361);
  % Rings follow RColor and spokes ThetaColor until GridColor is given; the
  % lines blend their color with the disc by GridAlpha. Labels keep the axis color.
  rColor = polarGridColor(state, 'RColor');
  thetaColor = polarGridColor(state, 'ThetaColor');
  rLineColor = blendedColor(style.GridColor(rColor), style.GridAlpha);
  thetaLineColor = blendedColor(style.GridColor(thetaColor), style.GridAlpha);
  major = struct('LineStyle', style.GridLineStyle, 'LineWidth', style.LineWidth);
  rLineVisible = polarComponentVisible(gridVisible, state, 'RGrid');
  thetaLineVisible = polarComponentVisible(gridVisible, state, 'ThetaGrid');
  parts = struct();
  parts.RGrid = drawRadialGridLines(ax, state, theta, rLineColor, rLineVisible, major);
  parts.ThetaGrid = drawThetaGridLines(ax, state, maxRadius, thetaLineColor, thetaLineVisible, major);
  % The outer circle is the theta axis line: solid, ThetaAxis.LineWidth wide, ThetaColor at
  % GridAlpha over the ring of the grid that may lie on the limit.
  rim = struct('LineStyle', '-', 'LineWidth', style.Theta.LineWidth);
  rimColor = polarRimColor(state, thetaColor, style.GridAlpha, rLineColor, rLineVisible);
  parts.Rim = drawRim(ax, state, theta, maxRadius, rimColor, gridVisible, rim);
  % Theta ticks run inward from the rim, TickLength(1) of the diameter long, in the
  % color of the theta grid lines; the radial axis carries none.
  tickLength = polarTickLength(state, maxRadius);
  solid = struct('LineStyle', '-', 'LineWidth', style.LineWidth);
  parts.ThetaTicks = drawThetaTicks(ax, state, visibleThetaTicks(state), maxRadius, tickLength, ...
    thetaLineColor, thetaLineVisible, solid);
  % Minor grid lines: MinorGridColor once given, MinorGridAlpha and MinorGridLineStyle.
  rMinorVisible = polarComponentVisible(gridVisible, state, 'RMinorGrid');
  thetaMinorVisible = polarComponentVisible(gridVisible, state, 'ThetaMinorGrid');
  rMinorColor = blendedColor(style.MinorGridColor(rColor), style.MinorGridAlpha);
  thetaMinorColor = blendedColor(style.MinorGridColor(thetaColor), style.MinorGridAlpha);
  minor = struct('LineStyle', style.MinorGridLineStyle, 'LineWidth', style.LineWidth);
  parts.RMinorGrid = gobjects(0, 1);
  parts.ThetaMinorGrid = gobjects(0, 1);
  parts.ThetaMinorTicks = gobjects(0, 1);
  if strcmp(rMinorVisible, 'on')
    parts.RMinorGrid = drawRadialMinorGridLines(ax, state, theta, rMinorColor, rMinorVisible, minor);
  end
  if strcmp(thetaMinorVisible, 'on')
    parts.ThetaMinorGrid = drawThetaMinorGridLines(ax, state, maxRadius, thetaMinorColor, thetaMinorVisible, minor);
  end
  % Minor theta ticks, half as long, in the color of the minor grid lines, with
  % ThetaMinorTick (distinct from the full-length minor grid lines above).
  thetaTickVisible = polarComponentVisible(gridVisible, state, 'ThetaMinorTick');
  if strcmp(thetaTickVisible, 'on')
    parts.ThetaMinorTicks = drawThetaTicks(ax, state, polarMinorThetaTicks(state), maxRadius, ...
      tickLength / 2, thetaMinorColor, thetaTickVisible, solid);
  end
  gridLines = [parts.RGrid; parts.ThetaGrid; parts.Rim; parts.ThetaTicks; ...
    parts.RMinorGrid; parts.ThetaMinorGrid; parts.ThetaMinorTicks];
  gridLabels = [drawRLabels(ax, state, maxRadius, rColor, gridVisible, style.R, style.RTickLabelRotation); ...
    drawThetaLabels(ax, state, maxRadius, thetaColor, gridVisible, style.Theta)];
  handles = [gridLines; gridLabels];
end
%=============================================================================
function done = restyleGrid(ax, state)
  % Gives the drawn grid lines their new colors and line styles. False when the
  % lines are not all there: the grid is then drawn again.
  done = false;
  if ~isfield(state, 'GridParts') || ~isstruct(state.GridParts)
    return
  end
  parts = state.GridParts;
  names = {'RGrid', 'ThetaGrid', 'Rim', 'ThetaTicks', 'RMinorGrid', 'ThetaMinorGrid', 'ThetaMinorTicks'};
  for k = 1:numel(names)
    if ~isfield(parts, names{k}) || ~all(isgraphics(parts.(names{k})))
      return
    end
  end
  gridAlpha = guardedValue(ax, 'GridAlpha', 0.15);
  minorAlpha = guardedValue(ax, 'MinorGridAlpha', 0.15);
  gridColor = manualColor(ax, 'GridColor');
  minorColor = manualColor(ax, 'MinorGridColor');
  rColor = polarGridColor(state, 'RColor');
  thetaColor = polarGridColor(state, 'ThetaColor');
  rLine = blendedColor(gridColor(rColor), gridAlpha);
  thetaLine = blendedColor(gridColor(thetaColor), gridAlpha);
  rMinor = blendedColor(minorColor(rColor), minorAlpha);
  thetaMinor = blendedColor(minorColor(thetaColor), minorAlpha);
  gridStyle = guardedValue(ax, 'GridLineStyle', '-');
  minorStyle = guardedValue(ax, 'MinorGridLineStyle', ':');
  set(parts.RGrid, 'Color', rLine, 'LineStyle', gridStyle);
  set(parts.ThetaGrid, 'Color', thetaLine, 'LineStyle', gridStyle);
  set(parts.Rim, 'Color', polarRimColor(state, thetaColor, gridAlpha, rLine, ...
    polarComponentVisible(polarGridVisibleValue(state), state, 'RGrid')));
  set(parts.ThetaTicks, 'Color', thetaLine);
  set(parts.RMinorGrid, 'Color', rMinor, 'LineStyle', minorStyle);
  set(parts.ThetaMinorGrid, 'Color', thetaMinor, 'LineStyle', minorStyle);
  set(parts.ThetaMinorTicks, 'Color', thetaMinor);
  done = true;
end
%=============================================================================
function color = polarGridColor(state, name)
  color = [33 33 33] / 255;
  if isfield(state, name) && numel(state.(name)) == 3
    color = state.(name)(:)';
  end
end
%=============================================================================
function color = polarRimColor(state, thetaColor, alpha, ringColor, ringVisible)
  % ThetaColor at this opacity over the ring on the outer limit, or over the disc
  under = [1 1 1];
  if strcmp(ringVisible, 'on') && polarRingOnLimit(state)
    under = ringColor;
  end
  color = min(max(thetaColor * alpha + under * (1 - alpha), 0), 1);
end
%=============================================================================
function tf = polarRingOnLimit(state)
  tf = false;
  for k = 1:numel(state.RTick)
    r = state.RTick(k);
    if r >= state.RLim(1) && abs(polarRadialValue(state, r) - state.RLim(2)) ...
        <= 1e-12 * max(1, abs(state.RLim(2)))
      tf = true;
      return
    end
  end
end
%=============================================================================
function color = blendedColor(color, alpha)
  % A line of this color and opacity over the white disc.
  color = color * alpha + (1 - alpha);
  color = min(max(color, 0), 1);
end
%=============================================================================
function visible = polarComponentVisible(gridVisible, state, name)
  visible = gridVisible;
  if strcmp(gridVisible, 'off')
    return
  end
  if isfield(state, name) && strcmp(char(state.(name)), 'off')
    visible = 'off';
  end
end
%=============================================================================
function handle = drawRadialGridLines(ax, state, theta, color, gridVisible, lineStyle)
  gridX = [];
  gridY = [];
  angle = polarApplyConvention(state, theta);
  for k = 1:numel(state.RTick)
    r = state.RTick(k);
    % the ring on the outer limit is drawn by the rim, which takes its color
    if r < state.RLim(1) || r > state.RLim(2) || abs(polarRadialValue(state, r) - state.RLim(2)) ...
        <= 1e-12 * max(1, abs(state.RLim(2)))
      continue
    end
    rho = polarRadialValue(state, r);
    [x, y] = polarToCartesian(angle, rho * ones(size(angle)));
    gridX = [gridX, x, NaN];
    gridY = [gridY, y, NaN];
  end
  handle = drawGridLine(ax, gridX, gridY, color, gridVisible, lineStyle);
end
%=============================================================================
function handle = drawRim(ax, state, theta, maxRadius, color, gridVisible, lineStyle)
  [x, y] = polarToCartesian(polarApplyConvention(state, theta), maxRadius * ones(size(theta)));
  handle = drawGridLine(ax, x, y, color, gridVisible, lineStyle);
end
%=============================================================================
function handle = drawThetaGridLines(ax, state, maxRadius, color, gridVisible, lineStyle)
  ticks = visibleThetaTicks(state);
  x = NaN(1, 3 * numel(ticks));
  y = x;
  for k = 1:numel(ticks)
    value = ticks(k);
    th = polarApplyConvention(state, thetaValueToRadians(value, state.ThetaAxisUnits));
    offset = 3 * (k - 1);
    x(offset + 1:offset + 3) = [0 maxRadius * cos(th) NaN];
    y(offset + 1:offset + 3) = [0 maxRadius * sin(th) NaN];
  end
  lineStyle.AlignVertexCenters = 'on';
  handle = drawGridLine(ax, x, y, color, gridVisible, lineStyle);
end
%=============================================================================
function handle = drawGridLine(ax, x, y, color, gridVisible, lineStyle)
  if isempty(x)
    handle = gobjects(0, 1);
    return
  end
  % straight spokes sit on pixel centers; curved rings keep their smooth outline
  align = 'off';
  if isfield(lineStyle, 'AlignVertexCenters')
    align = lineStyle.AlignVertexCenters;
  end
  handle = nelson.graphics.internal.line('Parent', ax, 'XData', x, 'YData', y, ...
    'Color', color, 'LineStyle', lineStyle.LineStyle, 'LineWidth', lineStyle.LineWidth, ...
    'AlignVertexCenters', align, 'Clipping', 'off', 'HandleVisibility', 'off', 'HitTest', 'off', ...
    'Tag', '__nelson_polar_grid__', 'Visible', gridVisible);
end
%=============================================================================
function handles = drawRLabels(ax, state, maxRadius, color, gridVisible, font, rotation)
  handles = gobjects(min(numel(state.RTick), numel(state.RTickLabel)), 1);
  count = 0;
  labelAngle = polarRAxisLocationAngle(state);
  labels = state.RTickLabel;
  for k = 1:min(numel(state.RTick), numel(labels))
    r = state.RTick(k);
    if r < state.RLim(1) || r > state.RLim(2)
      continue
    end
    angle = polarApplyConvention(state, labelAngle);
    rho = polarRadialValue(state, r);
    x = rho * cos(angle);
    y = rho * sin(angle);
    count = count + 1;
    handles(count, 1) = nelson.graphics.internal.text('Parent', ax, 'Visible', gridVisible, ...
      'Position', [x y 0], 'String', labels{k}, 'Color', color, ...
      'FontAngle', font.FontAngle, 'FontWeight', font.FontWeight, 'Rotation', rotation, ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle', ...
      'HandleVisibility', 'off', 'HitTest', 'off', ...
      'Tag', '__nelson_polar_grid__');
  end
  if count == 0
    handles = gobjects(0, 1);
  else
    handles = handles(1:count);
  end
end
%=============================================================================
function handles = drawThetaLabels(ax, state, maxRadius, color, gridVisible, font)
  handles = gobjects(min(numel(state.ThetaTick), numel(state.ThetaTickLabel)), 1);
  count = 0;
  labels = state.ThetaTickLabel;
  % Any radius outside the disc: the axes sets the pixel gap and alignment when drawn.
  radius = maxRadius * 1.06;
  for k = 1:min(numel(state.ThetaTick), numel(labels))
    value = state.ThetaTick(k);
    if value < state.ThetaLim(1) || value > state.ThetaLim(2)
      continue
    end
    th = polarApplyConvention(state, thetaValueToRadians(value, state.ThetaAxisUnits));
    count = count + 1;
    handles(count, 1) = nelson.graphics.internal.text('Parent', ax, 'Visible', gridVisible, ...
      'Position', [radius * cos(th) radius * sin(th) 0], ...
      'String', labels{k}, 'Color', color, ...
      'FontAngle', font.FontAngle, 'FontWeight', font.FontWeight, ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle', ...
      'HandleVisibility', 'off', 'HitTest', 'off', ...
      'Tag', '__nelson_polar_grid__');
  end
  if count == 0
    handles = gobjects(0, 1);
  else
    handles = handles(1:count);
  end
end
%=============================================================================
function reorderPolarChildren(ax, state, gridLines, gridLabels)
  data = state.DataHandles(:);
  known = [gridLines(:); gridLabels(:); data(:)];
  children = allchild(ax);
  if numel(children) == numel(known)
    other = gobjects(0, 1);
  else
    other = handlesNotIn(children, known);
  end
  % Built back to front: the grid sits under the data, the labels over it.
  ordered = [gridLines(:); data(:); other(:); gridLabels(:)];
  if ~isempty(ordered)
    % Children run top first, so the stack is handed back the other way up.
    ax.Children = flipud(ordered);
  end
end
%=============================================================================
function selected = handlesNotIn(handles, excluded)
  selected = gobjects(0, 1);
  for k = 1:numel(handles)
    if ~isKnownHandle(handles(k), excluded)
      selected(end + 1, 1) = handles(k);
    end
  end
end
%=============================================================================
function tf = isKnownHandle(handle, handles)
  tf = false;
  for k = 1:numel(handles)
    if isequal(handles(k), handle)
      tf = true;
      return
    end
  end
end
%=============================================================================
function radians = deg2radLocal(degrees)
  radians = degrees * pi / 180;
end
%=============================================================================
function ticks = automaticThetaTicks(thetaLim, thetaAxisUnits)
  % multiples of the largest step, in degrees, giving at least four ticks
  degreesPerUnit = 1;
  if strcmp(thetaAxisUnits, 'radians')
    degreesPerUnit = 180 / pi;
  end
  limits = thetaLim * degreesPerUnit;
  for step = [30 15 10 5 2 1]
    ticks = step * (ceil(limits(1) / step - 1e-9):floor(limits(2) / step + 1e-9));
    if numel(ticks) >= 4
      break
    end
  end
  ticks = ticks / degreesPerUnit;
end
%=============================================================================
function ticks = visibleThetaTicks(state)
  ticks = state.ThetaTick;
  ticks = ticks(ticks >= state.ThetaLim(1) & ticks <= state.ThetaLim(2));
  ticks = ticks(polarKeptThetaTicks(ticks, state.ThetaLim, state.ThetaAxisUnits));
end
%=============================================================================
function thetaLim = drawnThetaLim(thetaLim, thetaAxisUnits)
  fullCircle = 360;
  if strcmp(thetaAxisUnits, 'radians')
    fullCircle = 2 * pi;
  end
  if thetaLim(2) - thetaLim(1) > fullCircle
    thetaLim(2) = thetaLim(1) + fullCircle;
  end
end
%=============================================================================
function radians = thetaValuesToRadians(values, thetaAxisUnits)
  radians = values;
  if strcmp(thetaAxisUnits, 'degrees')
    radians = values * pi / 180;
  end
end
%=============================================================================
function radians = thetaValueToRadians(value, thetaAxisUnits)
  radians = value;
  if strcmp(thetaAxisUnits, 'degrees')
    radians = deg2radLocal(value);
  end
end
%=============================================================================
function angle = polarApplyConvention(state, theta)
  % Map a data angle (radians) to a plot angle: angle = zeroOffset + dirSign * theta.
  angle = polarZeroOffset(state) + polarDirSign(state) .* theta;
end
%=============================================================================
function offset = polarZeroOffset(state)
  offset = 0;
  if ~isfield(state, 'ThetaZeroLocation')
    return
  end
  switch char(state.ThetaZeroLocation)
    case 'top'
      offset = pi / 2;
    case 'left'
      offset = pi;
    case 'bottom'
      offset = -pi / 2;
    otherwise
      offset = 0;
  end
end
%=============================================================================
function sign = polarDirSign(state)
  sign = 1;
  if isfield(state, 'ThetaDir') && strcmp(char(state.ThetaDir), 'clockwise')
    sign = -1;
  end
end
%=============================================================================
function rho = polarRadialValue(state, r)
  % Geometric radius of a data value; RDir 'reverse' mirrors it about RLim.
  rho = r;
  if isfield(state, 'RDir') && strcmp(char(state.RDir), 'reverse')
    rho = state.RLim(1) + state.RLim(2) - r;
  end
end
%=============================================================================
function angle = polarRAxisLocationAngle(state)
  % Angle (radians) along which the radial tick labels are placed.
  angle = deg2radLocal(80);
  if isfield(state, 'RAxisLocation') && isscalar(state.RAxisLocation) ...
      && isfinite(state.RAxisLocation)
    angle = thetaValueToRadians(state.RAxisLocation, state.ThetaAxisUnits);
  end
end
%=============================================================================
function handle = drawRadialMinorGridLines(ax, state, theta, color, gridVisible, lineStyle)
  gridX = [];
  gridY = [];
  angle = polarApplyConvention(state, theta);
  ticks = polarMinorRadialTicks(state);
  for k = 1:numel(ticks)
    rho = polarRadialValue(state, ticks(k));
    [x, y] = polarToCartesian(angle, rho * ones(size(angle)));
    gridX = [gridX, x, NaN];
    gridY = [gridY, y, NaN];
  end
  handle = drawGridLine(ax, gridX, gridY, color, gridVisible, lineStyle);
end
%=============================================================================
function handle = drawThetaMinorGridLines(ax, state, maxRadius, color, gridVisible, lineStyle)
  ticks = polarMinorThetaTicks(state);
  x = NaN(1, 3 * numel(ticks));
  y = x;
  for k = 1:numel(ticks)
    th = polarApplyConvention(state, thetaValueToRadians(ticks(k), state.ThetaAxisUnits));
    offset = 3 * (k - 1);
    x(offset + 1:offset + 3) = [0 maxRadius * cos(th) NaN];
    y(offset + 1:offset + 3) = [0 maxRadius * sin(th) NaN];
  end
  handle = drawGridLine(ax, x, y, color, gridVisible, lineStyle);
end
%=============================================================================
function len = polarTickLength(state, maxRadius)
  len = 0;
  if isfield(state, 'TickLength') && ~isempty(state.TickLength)
    len = 2 * maxRadius * max(double(state.TickLength(1)), 0);
  end
end
%=============================================================================
function handle = drawThetaTicks(ax, state, ticks, maxRadius, tickLength, color, gridVisible, lineStyle)
  % Radial strokes from the rim inward, one per theta value.
  if ~(tickLength > 0)
    handle = gobjects(0, 1);
    return
  end
  x = NaN(1, 3 * numel(ticks));
  y = x;
  for k = 1:numel(ticks)
    th = polarApplyConvention(state, thetaValueToRadians(ticks(k), state.ThetaAxisUnits));
    offset = 3 * (k - 1);
    x(offset + 1:offset + 3) = [(maxRadius - tickLength) * cos(th) maxRadius * cos(th) NaN];
    y(offset + 1:offset + 3) = [(maxRadius - tickLength) * sin(th) maxRadius * sin(th) NaN];
  end
  handle = drawGridLine(ax, x, y, color, gridVisible, lineStyle);
end
%=============================================================================
function ticks = polarMinorRadialTicks(state)
  major = state.RTick;
  ticks = polarMinorValues(major(major >= state.RLim(1) & major <= state.RLim(2)));
end
%=============================================================================
function ticks = polarMinorThetaTicks(state)
  major = state.ThetaTick;
  ticks = polarMinorValues(major(major >= state.ThetaLim(1) & major <= state.ThetaLim(2)));
end
%=============================================================================
function ticks = polarMinorValues(major)
  % Minor values inside each major interval, cut as on a linear ruler.
  ticks = [];
  for k = 1:numel(major) - 1
    seg = linspace(major(k), major(k + 1), polarMinorParts(major(k + 1) - major(k)) + 1);
    ticks = [ticks, seg(2:end - 1)];
  end
end
%=============================================================================
function parts = polarMinorParts(step)
  % Leading digits forming a whole number from 2 to 4 give steps of half that unit,
  % from 5 to 9 steps of the unit; any other step is cut in five.
  parts = 5;
  if ~(step > 0) || ~isfinite(step)
    return
  end
  mantissa = step / 10 ^ floor(log10(step));
  digit = round(mantissa);
  if abs(mantissa - digit) <= 1e-6 && digit >= 2
    if digit < 5
      parts = 2 * digit;
    else
      parts = digit;
    end
  end
end
%=============================================================================
function style = polarStyle(ax, state)
  % Grid and label styling read from the polar axes and its two rulers.
  style.GridAlpha = guardedValue(ax, 'GridAlpha', 0.15);
  style.GridLineStyle = guardedValue(ax, 'GridLineStyle', '-');
  style.MinorGridAlpha = guardedValue(ax, 'MinorGridAlpha', 0.15);
  style.MinorGridLineStyle = guardedValue(ax, 'MinorGridLineStyle', ':');
  style.LineWidth = guardedValue(ax, 'LineWidth', 0.5);
  style.RTickLabelRotation = guardedValue(ax, 'RTickLabelRotation', 0);
  style.GridColor = manualColor(ax, 'GridColor');
  style.MinorGridColor = manualColor(ax, 'MinorGridColor');
  style.R = rulerStyle(ax, 'RAxis', style.LineWidth);
  style.Theta = rulerStyle(ax, 'ThetaAxis', style.LineWidth);
end
%=============================================================================
function colorOf = manualColor(ax, name)
  % A given color replaces the axis color passed in; otherwise the axis color stays.
  colorOf = @(axisColor) axisColor;
  if isprop(ax, [name 'Mode']) && strcmp(ax.([name 'Mode']), 'manual')
    color = ax.(name);
    colorOf = @(axisColor) color;
  end
end
%=============================================================================
function ruler = rulerStyle(ax, name, lineWidth)
  ruler = struct('FontAngle', guardedValue(ax, 'FontAngle', 'normal'), ...
    'FontWeight', guardedValue(ax, 'FontWeight', 'normal'), 'LineWidth', lineWidth, 'Format', '');
  if ~isprop(ax, name)
    return
  end
  axis = ax.(name);
  if isempty(axis) || ~isgraphics(axis)
    return
  end
  ruler.FontAngle = axis.FontAngle;
  ruler.FontWeight = axis.FontWeight;
  ruler.LineWidth = axis.LineWidth;
  if isprop(axis, 'TickLabelFormatMode') && strcmp(axis.TickLabelFormatMode, 'manual')
    ruler.Format = axis.TickLabelFormat;
  end
end
%=============================================================================
function value = guardedValue(ax, name, fallback)
  value = fallback;
  if isprop(ax, name)
    value = ax.(name);
  end
end
%=============================================================================
function labels = formattedLabels(values, format, labels)
  % A format given to the ruler writes each tick value with it.
  if isempty(format)
    return
  end
  labels = cell(numel(labels), 1);
  for k = 1:numel(labels)
    labels{k} = sprintf(format, values(k));
  end
end
%=============================================================================
