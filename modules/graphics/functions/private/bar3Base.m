%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function h = bar3Base(horizontal, varargin)
  args = convertStringToCharArgs(varargin);
  [parent, args] = graphicsParseParent(args);
  [data, rowPositions, args] = parseBar3Data(args);
  opts = parseBar3Options(args);
  ax = graphicsTargetAxes(parent);
  if isempty(parent)
    parent = ax;
  end
  h = drawBars(parent, ax, data, rowPositions, horizontal, opts);
  applyBar3Axes(ax, data, rowPositions, horizontal, opts);
end
%=============================================================================
function [data, rowPositions, args] = parseBar3Data(args)
  if isempty(args) || ~isnumeric(args{1}) || ~isreal(args{1})
    error('Nelson:validators:mustBeNumeric', '%s must be numeric.', 'Value');
  end
  if numel(args) >= 2 && isExplicitPositionSyntax(args{1}, args{2})
    rowPositions = double(args{1}(:));
    data = double(args{2});
    args = args(3:end);
  else
    data = double(args{1});
    args = args(2:end);
  end
  if isvector(data)
    data = data(:);
  end
  if ~exist('rowPositions', 'var')
    rowPositions = (1:size(data, 1)).';
  end
  if numel(rowPositions) ~= size(data, 1)
    error('Nelson:bar3Base:invalidPositionVectorLength', 'Position vector length must match data rows.');
  end
  if any(~isfinite(rowPositions))
    error('Nelson:bar3Base:invalidPositionVector', 'Position vector must contain finite values.');
  end
end
%=============================================================================
function tf = isExplicitPositionSyntax(positions, data)
  tf = isnumeric(data) && isreal(data) && isvector(positions) && ~isscalar(data);
end
%=============================================================================
function opts = parseBar3Options(args)
  opts = struct('BarWidth', 0.8, 'Style', 'detached', 'FaceColor', 'flat', ...
    'EdgeColor', repmat(33 / 255, 1, 3), 'FaceAlpha', 1, 'LineStyle', '-', 'LineWidth', 0.5);
  if ~isempty(args) && isnumeric(args{1}) && isscalar(args{1})
    opts.BarWidth = double(args{1});
    args = args(2:end);
  end
  if ~isempty(args) && isText(args{1})
    value = char(args{1});
    if any(strcmpi(value, {'detached', 'grouped', 'stacked'}))
      opts.Style = lower(value);
      args = args(2:end);
    elseif isColorString(value)
      opts.FaceColor = getColorShortName(value);
      args = args(2:end);
    end
  end
  if rem(length(args), 2) ~= 0
    error('Nelson:graphics:nameValueArgumentsExpected', 'Name-value arguments expected.');
  end
  for k = 1:2:length(args)
    name = lower(char(args{k}));
    value = args{k + 1};
    switch name
      case {'barwidth', 'width'}
        opts.BarWidth = double(value);
      case 'facecolor'
        opts.FaceColor = value;
      case 'edgecolor'
        opts.EdgeColor = value;
      case 'facealpha'
        opts.FaceAlpha = double(value);
      case 'linestyle'
        opts.LineStyle = value;
      case 'linewidth'
        opts.LineWidth = double(value);
      otherwise
        error('Nelson:graphics:unsupportedProperty', 'Unsupported "%s" option.', 'bar3');
    end
  end
  if ~isscalar(opts.BarWidth) || ~isfinite(opts.BarWidth) || opts.BarWidth <= 0
    error('Nelson:graphics:mustBePositiveScalar', '%s must be a positive scalar.', 'BarWidth');
  end
end
%=============================================================================
function h = drawBars(parent, ax, data, rowPositions, horizontal, opts)
  [rows, cols] = size(data);
  h = gobjects(1, cols);
  bases = zeros(rows, cols);
  if strcmp(opts.Style, 'stacked')
    bases = stackedBases(data);
  end
  for col = 1:cols
    [xData, yData, zData] = surfaceDataForColumn(data, bases, rowPositions, col, horizontal, opts);
    cData = col * ones(size(zData));
    h(col) = surface('Parent', parent, 'XData', xData, 'YData', yData, ...
      'ZData', zData, 'CData', cData, 'FaceColor', opts.FaceColor, ...
      'EdgeColor', opts.EdgeColor, 'FaceAlpha', opts.FaceAlpha, ...
      'LineStyle', opts.LineStyle, 'LineWidth', opts.LineWidth, ...
      'FaceLighting', 'flat', 'BackFaceLighting', 'reverselit');
  end
end
%=============================================================================
function bases = stackedBases(data)
  [rows, cols] = size(data);
  bases = zeros(rows, cols);
  running = zeros(rows, 1);
  for col = 1:cols
    bases(:, col) = running;
    running = running + data(:, col);
  end
end
%=============================================================================
function [xData, yData, zData] = surfaceDataForColumn(data, bases, rowPositions, col, horizontal, opts)
  [rows, cols] = size(data);
  xData = [];
  yData = [];
  zData = [];
  for row = 1:rows
    [xlim, positionLimits] = barFootprint(row, col, cols, rowPositions, opts);
    base = bases(row, col);
    top = base + data(row, col);
    [xBlock, yBlock, zBlock] = cuboidBlock(xlim, positionLimits, base, top, horizontal);
    xData = [xData; xBlock];
    yData = [yData; yBlock];
    zData = [zData; zBlock];
  end
end
%=============================================================================
function [xlim, positionLimits] = barFootprint(row, col, cols, rowPositions, opts)
  width = opts.BarWidth;
  positionUnit = rowPositionUnit(rowPositions);
  switch opts.Style
    case 'grouped'
      groupWidth = automaticGroupWidth(width, cols);
      xSpan = groupWidth * width / cols;
      positionSpan = xSpan * positionUnit;
      offset = (col - (cols + 1) / 2) * groupWidth * positionUnit / cols;
      xlim = [1 - xSpan / 2, 1 + xSpan / 2];
      center = rowPositions(row) + offset;
      positionLimits = [center - positionSpan / 2, center + positionSpan / 2];
    case 'stacked'
      xlim = [1 - width / 2, 1 + width / 2];
      span = width * positionUnit;
      positionLimits = [rowPositions(row) - span / 2, rowPositions(row) + span / 2];
    otherwise
      xlim = [col - width / 2, col + width / 2];
      span = width * positionUnit;
      positionLimits = [rowPositions(row) - span / 2, rowPositions(row) + span / 2];
  end
end
%=============================================================================
function unit = rowPositionUnit(rowPositions)
  if numel(rowPositions) < 2
    unit = 1;
    return
  end
  steps = abs(diff(rowPositions(:).'));
  steps = steps(steps > 0);
  if isempty(steps)
    unit = 1;
  else
    unit = min(steps);
  end
end
%=============================================================================
function groupWidth = automaticGroupWidth(width, cols)
  if cols <= 1
    groupWidth = width;
  else
    groupWidth = min(width, cols / (cols + 1.5));
  end
end
%=============================================================================
function [xBlock, yBlock, zBlock] = cuboidBlock(xlim, positionLimits, base, top, horizontal)
  xBlock = [NaN xlim(1) xlim(2) NaN; xlim(1) xlim(1) xlim(2) xlim(2); ...
    xlim(1) xlim(1) xlim(2) xlim(2); NaN xlim(1) xlim(2) NaN; ...
    NaN xlim(1) xlim(2) NaN; NaN NaN NaN NaN];
  pBlock = [NaN positionLimits(1) positionLimits(1) NaN; ...
    positionLimits(1) positionLimits(1) positionLimits(1) positionLimits(1); ...
    positionLimits(2) positionLimits(2) positionLimits(2) positionLimits(2); ...
    NaN positionLimits(2) positionLimits(2) NaN; ...
    NaN positionLimits(1) positionLimits(1) NaN; NaN NaN NaN NaN];
  vBlock = [NaN base base NaN; base top top base; base top top base; ...
    NaN base base NaN; NaN base base NaN; NaN NaN NaN NaN];
  if horizontal
    yBlock = vBlock;
    zBlock = pBlock;
  else
    yBlock = pBlock;
    zBlock = vBlock;
  end
end
%=============================================================================
function applyBar3Axes(ax, data, rowPositions, horizontal, opts)
  if isempty(ax)
    return
  end
  % the value and row rulers keep automatic limits; the column ruler fits the bars
  [rows, cols] = size(data);
  xLimits = xAxisLimits(cols, opts);
  ax.XLim = xLimits;
  applyBar3Aspect(ax, xLimits, rows, horizontal);
  applyBar3Ticks(ax, rowPositions, cols, horizontal, opts);
  applyBar3ColorLimits(ax, cols);
  ax.SortMethod = 'depth';
  view(ax, 3);
  grid(ax, 'on');
end
%=============================================================================
function applyBar3ColorLimits(ax, cols)
  % Each series surface carries a uniform CData equal to its column index
  % (1..cols). A uniform CData reports a degenerate color range per surface, so
  % the axis auto CLim scan cannot recover the overall [1 cols] span on its own.
  % Set it explicitly, keeping a floor of 2 so a single series stays [1 2].
  ax.CLim = [1, max(cols, 2)];
end
%=============================================================================
function applyBar3Aspect(ax, xLimits, rows, horizontal)
  % The plot-box x extent is the column-axis range itself (diff of the axis
  % limits), not a padded footprint: padding x here would stretch the box
  % sideways and flatten the bars relative to their height.
  dx = diff(xLimits);
  if horizontal
    dz = rows + 1;
    dy = (sqrt(5) - 1) / 2 * dz;
  else
    dy = rows + 1;
    dz = (sqrt(5) - 1) / 2 * dy;
  end
  ax.PlotBoxAspectRatio = [dx dy dz];
  ax.YDir = 'reverse';
end
%=============================================================================
function applyBar3Ticks(ax, rowPositions, cols, horizontal, opts)
  ax.XTick = columnTickValues(cols, opts);
  rowTicks = rowTickValues(rowPositions);
  if isempty(rowTicks)
    return
  end
  if horizontal
    ax.ZTick = rowTicks;
  else
    ax.YTick = rowTicks;
  end
end
%=============================================================================
function ticks = columnTickValues(cols, opts)
  if strcmp(opts.Style, 'detached') && cols > 1
    ticks = 1:cols;
  else
    ticks = [];
  end
end
%=============================================================================
function ticks = rowTickValues(rowPositions)
  rows = numel(rowPositions);
  if rows <= 15
    ticks = rowPositions(:).';
  else
    ticks = [];
  end
end
%=============================================================================
function limits = xAxisLimits(cols, opts)
  width = opts.BarWidth;
  switch opts.Style
    case 'grouped'
      limits = [1 - width / (2 * cols), 1 + width / (2 * cols)];
    case 'stacked'
      limits = [1 - width / 2, 1 + width / 2];
    otherwise
      limits = [1 - width / 2, cols + width / 2];
  end
end
%=============================================================================
function tf = isColorString(value)
  names = [getColorShortNameList(), getColorNameList()];
  tf = any(strcmpi(value, names));
end
%=============================================================================
function tf = isText(value)
  tf = ischar(value) || isStringScalar(value);
end
%=============================================================================
