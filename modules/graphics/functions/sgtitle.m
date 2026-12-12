%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = sgtitle(varargin)
  narginchk(0, 10000);
  nargoutchk(0, 1);

  inputArguments = convertStringToCharArgs(varargin);
  if isempty(inputArguments)
    h = currentGridTitle();
    if nargout > 0
      varargout{1} = h;
    end
    return
  end

  if isTitleTarget(inputArguments{1})
    if numel(inputArguments) < 2
      error('Nelson:title:textExpected', 'Invalid input argument: title text expected.');
    end
    target = inputArguments{1};
    textValue = inputArguments{2};
    propertyArguments = inputArguments(3:end);
  else
    target = currentTitleTarget();
    textValue = inputArguments{1};
    propertyArguments = inputArguments(2:end);
  end
  target = parentFromPropertyArguments(target, propertyArguments);

  if isgraphics(target, 'tiledlayout')
    h = title(target, textValue, propertyArguments{:});
  else
    h = figureTitle(target, textValue, propertyArguments{:});
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
function h = currentGridTitle()
  target = currentTitleTarget();
  if isgraphics(target, 'tiledlayout')
    h = target.Title;
  elseif isgraphics(target, 'figure')
    h = findFigureTitleText(target);
  elseif isgraphics(target, 'axes')
    h = findFigureTitleText(ancestor(target, 'figure'));
  else
    h = [];
  end
end
%=============================================================================
function tf = isTitleTarget(value)
  tf = isscalar(value) && (isgraphics(value, 'figure') ...
    || isgraphics(value, 'tiledlayout') || isgraphics(value, 'axes'));
end
%=============================================================================
function target = parentFromPropertyArguments(target, propertyArguments)
  for k = 1:2:numel(propertyArguments) - 1
    if ischar(propertyArguments{k}) && strcmpi(propertyArguments{k}, 'Parent') ...
        && isTitleTarget(propertyArguments{k + 1})
      target = propertyArguments{k + 1};
    end
  end
end
%=============================================================================
function target = currentTitleTarget()
  fig = gcf();
  if isgraphics(fig, 'figure')
    children = fig.Children;
    for k = 1:numel(children)
      if isgraphics(children(k), 'tiledlayout')
        target = children(k);
        return
      end
    end
    if isgraphics(fig.CurrentAxes, 'axes')
      target = fig;
      return
    end
  end
  target = fig;
end
%=============================================================================
function h = figureTitle(target, textValue, varargin)
  if isgraphics(target, 'figure')
    fig = target;
  else
    fig = ancestor(target, 'figure');
  end
  titlePosition = [0.5 0.95 0];

  oldTitle = findFigureTitleText(fig);
  h = nelson.graphics.internal.subplottext('Parent', fig, ...
    'AutoParent', 'off', ...
    'String', textValue, ...
    'Units', 'normalized', ...
    'Position', titlePosition, ...
    'HorizontalAlignment', 'center', ...
    'VerticalAlignment', 'middle', ...
    'FontWeight', 'normal', ...
    'FontName', 'Helvetica', ...
    'Color', [0.129411764705882 0.129411764705882 0.129411764705882], ...
    varargin{:});
  if isempty(oldTitle)
    reserveFigureTitleSpace(fig, h);
  else
    delete(oldTitle);
  end
end
%=============================================================================
function h = findFigureTitleText(fig)
  h = [];
  children = fig.Children;
  for k = 1:numel(children)
    if isgraphics(children(k)) && strcmp(children(k).Type, 'subplottext')
      h = children(k);
      return
    end
  end
end
%=============================================================================
function reserveFigureTitleSpace(fig, titleText)
  axesList = directFigureAxes(fig);
  if isempty(axesList)
    return
  end

  gridPositions = zeros(numel(axesList), 4);
  for k = 1:numel(axesList)
    gridPositions(k, :) = axesList(k).Position;
  end

  [leftEdges, bottomEdges] = subplotGridEdges(gridPositions);
  if isempty(leftEdges) || isempty(bottomEdges)
    return
  end

  n = numel(leftEdges);
  m = numel(bottomEdges);
  if m * n ~= numel(axesList)
    return
  end

  % the grid cells, kept for the subplot calls that come after the title
  cells = cell(0, 2);
  for k = 1:numel(axesList)
    try
      gridCell = axesList(k).SubplotCell_Hidden;
    catch
      gridCell = [];
    end
    if numel(gridCell) == 6 && gridCell(1) >= 1
      cells(end + 1, :) = {axesList(k), gridCell};
    end
  end
  [innerLeft, innerBottom, innerWidth, innerHeight] = subplotInnerGrid(m, n, fig);
  [outerLeft, outerBottom, outerWidth, outerHeight] = subplotOuterGrid(m, n, fig);
  if isempty(innerLeft)
    scale = gridScaleBelowFigureTitle(axesList, gridPositions, fig, titleText);
  end
  for k = 1:numel(axesList)
    col = nearestIndex(leftEdges, gridPositions(k, 1));
    rowFromBottom = nearestIndex(bottomEdges, gridPositions(k, 2));
    if col == 0 || rowFromBottom == 0
      return
    end
    if ~isempty(outerLeft)
      axesList(k).OuterPosition = [outerLeft(col), outerBottom(rowFromBottom), ...
        outerWidth(col), outerHeight(rowFromBottom)];
    end
    if isempty(innerLeft)
      axesList(k).Position = gridPositions(k, :) .* [1 scale 1 scale];
    else
      axesList(k).Position = [innerLeft(col), innerBottom(rowFromBottom), innerWidth, innerHeight];
    end
    % the reference never pins ticks here: the resized axes keep XTick*Mode 'auto'
  end
  layout.scale = axesList(1).Position(4) / gridPositions(1, 4);
  layout.cells = cells;
  setappdata(fig, '__SubplotTitleLayout__', layout);
end
%=============================================================================
function [leftEdges, bottomEdges] = subplotGridEdges(outerPositions)
  leftEdges = uniqueWithTolerance(outerPositions(:, 1));
  bottomEdges = uniqueWithTolerance(outerPositions(:, 2));
  if numel(leftEdges) < 1 || numel(bottomEdges) < 1
    leftEdges = [];
    bottomEdges = [];
  end
end
%=============================================================================
function values = uniqueWithTolerance(values)
  tolerance = 1e-10;
  values = sort(values(:).');
  kept = [];
  for k = 1:numel(values)
    if isempty(kept) || abs(values(k) - kept(end)) > tolerance
      kept = [kept, values(k)];
    end
  end
  values = kept;
end
%=============================================================================
function index = nearestIndex(values, value)
  tolerance = 1e-10;
  [distance, index] = min(abs(values - value));
  if isempty(distance) || distance > tolerance
    index = 0;
  end
end
%=============================================================================
function [left, bottom, width, height] = subplotInnerGrid(rows, columns, fig)
  if useDefaultSubplotLayout(fig) && rows == 2 && columns == 1
    left = 0.13;
    bottom = [0.1056923293379875 0.56097376913957209];
    width = 0.775;
    height = 0.32780263665714104;
    return
  elseif useDefaultSubplotLayout(fig) && rows == 2 && columns == 2
    left = [0.13 0.570340909090909];
    bottom = [0.1056923293379875 0.56097376913957209];
    width = 0.334659090909091;
    height = 0.32780263665714104;
    return
  end

  if useCompactSubplotLayout(fig) && rows == 2
    if columns == 1
      left = 0.13;
      bottom = [0.103098992534494 0.547209346211096];
      width = 0.775;
      height = 0.319759454647153;
      return
    elseif columns == 2
      left = [0.13 0.570340909090909];
      bottom = [0.105076594691879 0.557705689162709];
      width = 0.334659090909091;
      height = 0.325892948018998;
      return
    end
  end

  left = [];
  bottom = [];
  width = [];
  height = [];
end
%=============================================================================
function scale = gridScaleBelowFigureTitle(axesList, gridPositions, fig, titleText)
  % The grid shrinks toward the bottom of the figure until the decorations of its top row
  % fit under the band of the figure title: the top margin of the default axes, or the
  % title text and its gap when that is taller.
  scale = 1;
  figurePosition = fig.Position;
  if ~strcmp(fig.Units, 'pixels') || numel(figurePosition) < 4 || figurePosition(4) <= 0
    return
  end
  figureHeight = figurePosition(4);
  fontPixels = titleText.FontSize * 4 / 3;
  band = max(0.075 * figureHeight, 1.25 * fontPixels + 6.7);
  tops = (gridPositions(:, 2) + gridPositions(:, 4)) * figureHeight;
  gridTop = max(tops);
  if gridTop <= 0
    return
  end
  topRow = axesList(abs(tops - gridTop) <= 0.5);
  scale = min(1, max(0, (figureHeight - band - topRowInset(topRow, figureHeight)) / gridTop));
end
%=============================================================================
function inset = topRowInset(topRow, figureHeight)
  % Height in pixels the decorations of the top row stick out above their boxes.
  inset = 0;
  for k = 1:numel(topRow)
    if ~strcmp(topRow(k).Units, 'normalized')
      continue
    end
    inset = max(inset, topRow(k).TightInset(4) * figureHeight);
    % a 3D box counts the half tick label a 2D one sticks out at its top
    if ~isequal(topRow(k).View, [0 90])
      inset = max(inset, 0.585 * topRow(k).FontSize * 4 / 3);
    end
  end
end
%=============================================================================
function [left, bottom, width, height] = subplotOuterGrid(rows, columns, fig)
  left = [];
  bottom = [];
  width = [];
  height = [];
  if rows ~= 2
    return
  end
  if useDefaultSubplotLayout(fig) && columns == 1
    left = 0;
    bottom = [0.06289907821294019 0.52588605102157837];
    width = 1;
    height = [0.40829583618260112 0.40059030317554756];
    return
  elseif useDefaultSubplotLayout(fig) && columns == 2
    left = [0.078960138648180245 0.53426345806092634];
    bottom = [0.06289907821294019 0.52588605102157837];
    width = [0.39261431809092123 0.40965363750173889];
    height = [0.40829583618260112 0.40059030317554756];
    return
  end
  if useCompactSubplotLayout(fig)
    if columns == 1
      left = 0;
      bottom = [0.061355744884428 0.507789057565393];
      width = 1;
      height = [0.403857774760988 0.401534815756624];
      return
    elseif columns == 2
      left = [0.0789601386481802 0.533351661636479];
      bottom = [0.0625326453610331 0.51828540086362];
      width = [0.392614318090921 0.410565433926187];
      height = [0.410791969813611 0.407668308781855];
      return
    end
  end
end
%=============================================================================
function tf = useCompactSubplotLayout(fig)
  position = fig.Position;
  tf = numel(position) >= 4 && abs(position(3) - 620) <= 1 && abs(position(4) - 460) <= 1;
end
%=============================================================================
function tf = useDefaultSubplotLayout(fig)
  position = fig.Position;
  tf = numel(position) >= 4 && abs(position(3) - 859) <= 1 ...
    && abs(position(4) - 517) <= 1;
end
%=============================================================================
function axesList = directFigureAxes(fig)
  children = fig.Children;
  axesList = [];
  for k = 1:numel(children)
    if isgraphics(children(k), 'axes')
      axesList = [axesList, children(k)];
    end
  end
end
%=============================================================================

