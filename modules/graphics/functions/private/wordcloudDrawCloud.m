%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Draws (or redraws) a word cloud into its axes from words + sizes + opts, and
% installs the resize handler. Shared by wordcloud.m (creation) and
% wordcloudRefresh.m (a property dot-set), so the cloud reacts in place.
function textHandles = wordcloudDrawCloud(ax, words, sizes, opts)
  % only the 100 largest words count, for the font scale as for the display;
  % a color per word follows its word through the sort and the selection
  perWordColor = isnumeric(opts.Color) && size(opts.Color, 2) == 3 && ...
    size(opts.Color, 1) == numel(words) && numel(words) > 1;
  [keptWords, keptSizes, order] = displayedWords(words, sizes, 100);
  nDisplayed = min(numel(keptWords), max(0, opts.MaxDisplayWords));
  drawOptions = opts;
  if perWordColor
    drawOptions.Color = opts.Color(order(1:nDisplayed), :);
  end
  % the font scale spans the words kept, so hiding words keeps the size of the others
  drawOptions.SizeScale = double(keptSizes(:));
  [textHandles, layout] = drawWords(ax, keptWords(1:nDisplayed), keptSizes(1:nDisplayed), drawOptions);
  axis(ax, 'off');
  % Box 'on' outlines the chart with the frame of its axes
  if strcmp(char(opts.Box), 'on')
    set(ax, 'Visible', 'on', 'Box', 'on', 'XTick', [], 'YTick', [], ...
      'XColor', [0 0 0], 'YColor', [0 0 0], 'Color', 'none');
  end
  fig = ancestor(ax, 'figure');
  installWordCloudResizeFcn(fig, ax, textHandles, layout);
end
%=============================================================================
function [words, sizes, order] = displayedWords(words, sizes, maxWords)
  % the maxWords largest words, largest first, and their indices
  [sizes, order] = sort(sizes(:), 'descend');
  n = min(numel(words), max(0, maxWords));
  order = order(1:n);
  words = words(order);
  sizes = sizes(1:n);
end
%=============================================================================
function [textHandles, layout] = drawWords(parent, words, sizes, opts)
  textHandles = [];
  layout = struct();
  if isempty(words)
    return
  end
  [x, y, fontSizes, frame] = packedLayout(parent, words, sizes, opts);
  [colors, perWordColor] = wordColors(opts.Color, numel(words));
  % a color per word leaves no word to highlight
  if ~perWordColor
    nHighlighted = highlightedCount(sizes, opts.SizePower);
    colors(1:nHighlighted, :) = repmat(validatecolor(opts.HighlightColor), nHighlighted, 1);
  end
  % word sizes are in pixels
  for k = 1:numel(words)
    textHandles(end + 1, 1) = text(parent, x(k), y(k), words{k}, ...
      'FontUnits', 'pixels', 'FontSize', fontSizes(k), ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle', ...
      'FontName', opts.FontName, 'Color', colors(k, :));
  end
  parent.Position = frame.AxesPosition;
  xlim(parent, frame.XLim);
  ylim(parent, frame.YLim);
  if ~isempty(opts.Title)
    textHandles(end + 1, 1) = text(parent, frame.TitleX, frame.TitleY, 0.5, opts.Title, ...
      'FontSize', frame.TitleFontSize, 'FontWeight', 'bold', ...
      'HorizontalAlignment', 'center', 'VerticalAlignment', 'bottom', ...
      'FontName', opts.FontName, 'Color', [0 0 0], 'Clipping', 'off');
  end
  layout = wordCloudLayoutState(parent, textHandles, words, sizes, opts);
end
%=============================================================================
function layout = wordCloudLayoutState(ax, textHandles, words, sizes, opts)
  layout = struct();
  fig = ancestor(ax, 'figure');
  if isempty(fig) || ~isgraphics(fig) || isempty(textHandles)
    return
  end
  layout.Words = words;
  layout.Sizes = sizes;
  layout.Options = opts;
end
%=============================================================================
function installWordCloudResizeFcn(parent, ax, textHandles, layout)
  if isempty(parent) || ~isgraphics(parent, 'figure') || isempty(textHandles) || isempty(fieldnames(layout))
    return
  end
  % a figure that auto resizes its children never calls SizeChangedFcn
  if ~isempty(parent.SizeChangedFcn) || strcmp(char(parent.AutoResizeChildren), 'on')
    return
  end
  parent.SizeChangedFcn =@(src, event) resizeWordCloud(src, ax, textHandles, layout);
end
%=============================================================================
function resizeWordCloud(fig, ax, textHandles, layout)
  % the words are laid out again for the new figure size
  if isempty(fig) || ~isgraphics(fig) || isempty(ax) || ~isgraphics(ax)
    return
  end
  [x, y, fontSizes, frame] = packedLayout(ax, layout.Words, layout.Sizes, layout.Options);
  ax.Position = frame.AxesPosition;
  ax.XLim = frame.XLim;
  ax.YLim = frame.YLim;
  nWords = numel(layout.Words);
  for k = 1:min(nWords, numel(textHandles))
    if isgraphics(textHandles(k))
      set(textHandles(k), 'Position', [x(k), y(k), 0], 'FontSize', fontSizes(k));
    end
  end
  if numel(textHandles) > nWords && isgraphics(textHandles(nWords + 1))
    textHandles(nWords + 1).Position = [frame.TitleX, frame.TitleY, 0.5];
  end
end
%=============================================================================
function [x, y, fontSizes, frame] = packedLayout(parent, words, sizes, opts)
  % Words go one by one, largest first, to the free place nearest the center
  % of the layout (an oval, or the whole box for 'rectangle'): the layout is
  % the figure less 3 pixels, less a 21-pixel band for a title. Font sizes run
  % from the smallest to the largest by size raised to SizePower; all
  % shrink together, by steps of 1/1.1, until every word has a place.
  figSize = wordCloudFigureSize(parent);
  titleBand = 0;
  if ~isempty(opts.Title)
    titleBand = 21;
  end
  layoutWidth = max(figSize(1) - 3, 16);
  layoutHeight = max(figSize(2) - 3 - titleBand, 16);
  % with a title, the axes stop 3.5 pixels above the layout and the title sits on them
  axesHeight = 1;
  if titleBand > 0
    axesHeight = min(1, (layoutHeight + 3.5) / figSize(2));
  end
  frame = struct('XLim', [-layoutWidth, layoutWidth] / 2, ...
    'YLim', [-layoutHeight, layoutHeight] / 2, ...
    'TitleX', 0, 'TitleY', layoutHeight / 2 + 2.18, 'TitleFontSize', 11, ...
    'AxesPosition', [0, 0, 1, axesHeight]);
  n = numel(words);
  weights = normalizedSizes(sizes, opts.SizePower, sizeScale(sizes, opts));
  [widths, tops, bottoms] = wordBoxes(parent, words, opts.FontName);
  % the largest word is 0.1562 of the layout width or 0.199 of its height,
  % whichever is larger, in pixels
  largest = max(0.1562 * layoutWidth, 0.199 * layoutHeight);
  % the smallest is 0.092 of the largest in an oval, 0.149 in a rectangle
  smallest = 0.092;
  if strcmp(opts.Shape, 'rectangle')
    smallest = 0.149;
  end
  for attempt = 1:60
    fontSizes = round(largest * (smallest + (1 - smallest) * weights));
    fontSizes = max(fontSizes, 1);
    [x, y, placed] = placeWords(widths, tops, bottoms, fontSizes, ...
      layoutWidth, layoutHeight, opts);
    if placed || largest < 2
      break
    end
    largest = largest / 1.1;
  end
  fontSizes = fontSizes(:);
  x = x(:);
  y = y(:);
  if numel(x) < n
    x(end + 1:n) = 0;
    y(end + 1:n) = 0;
  end
end
%=============================================================================
function [x, y, placed] = placeWords(widths, tops, bottoms, fontSizes, layoutWidth, layoutHeight, opts)
  % a grid of 2-pixel cells whose cumulative sums give the free boxes in a few
  % operations; a box stays in the layout box and, for an oval, its center
  % stays in the oval inscribed in the layout box
  cell = 2;
  cols = floor(layoutWidth / cell);
  rows = floor(layoutHeight / cell);
  a = layoutWidth / 2;
  b = layoutHeight / 2;
  isOval = ~strcmp(opts.Shape, 'rectangle');
  taken = false(rows, cols);
  phase = layoutPhases(numel(fontSizes), opts.LayoutNum);
  n = numel(fontSizes);
  x = zeros(n, 1);
  y = zeros(n, 1);
  placed = true;
  for k = 1:n
    fontPixels = fontSizes(k);
    % a margin of 2 pixels and 4 % of the font size on each side
    margin = 2 + 0.04 * fontPixels;
    boxCols = ceil((widths(k) * fontPixels + 2 * margin) / cell);
    boxRows = ceil(((tops(k) - bottoms(k)) * fontPixels + 2 * margin) / cell);
    if boxCols > cols || boxRows > rows
      placed = false;
      return
    end
    summed = zeros(rows + 1, cols + 1);
    summed(2:end, 2:end) = cumsum(cumsum(double(taken), 1), 2);
    lastRow = rows - boxRows + 1;
    lastCol = cols - boxCols + 1;
    count = summed(1 + boxRows:end, 1 + boxCols:end) - summed(1:lastRow, 1 + boxCols:end) ...
      - summed(1 + boxRows:end, 1:lastCol) + summed(1:lastRow, 1:lastCol);
    [freeRows, freeCols] = find(count == 0);
    % box centers, nearest the center first: by the oval, or by the rectangle
    centerX = ((freeCols - 1) + boxCols / 2) * cell - layoutWidth / 2;
    centerY = layoutHeight / 2 - ((freeRows - 1) + boxRows / 2) * cell;
    [distance, inside] = centerDistances(centerX / a, centerY / b, isOval);
    freeRows = freeRows(inside);
    freeCols = freeCols(inside);
    centerX = centerX(inside);
    centerY = centerY(inside);
    distance = distance(inside);
    if isempty(freeRows)
      placed = false;
      return
    end
    if phase(k) ~= 0
      distance = distance .* (1 + 0.35 * cos(atan2(centerY / b, centerX / a) - phase(k)));
    end
    [~, best] = min(distance);
    r0 = freeRows(best);
    c0 = freeCols(best);
    taken(r0:r0 + boxRows - 1, c0:c0 + boxCols - 1) = true;
    x(k) = centerX(best);
    % the text is centered on its full line, the box on its glyphs
    y(k) = centerY(best) - 0.5 * (tops(k) + bottoms(k)) * fontPixels;
  end
end
%=============================================================================
function [distance, inside] = centerDistances(u, v, isOval)
  % distance of box centers from the middle, in half widths and half heights:
  % elliptic for an oval, whose centers must stay inside it, else by the rectangle
  if isOval
    distance = u.^2 + v.^2;
    inside = distance <= 1;
  else
    distance = max(abs(u), abs(v)).^2;
    inside = true(size(distance));
  end
end
%=============================================================================
function phase = layoutPhases(n, layoutNum)
  % LayoutNum 1 places each word at the nearest free place; another number
  % leans each word toward a direction of its own
  phase = zeros(n, 1);
  if layoutNum == 1
    return
  end
  k = (1:n)';
  value = sin(k * 12.9898 + layoutNum * 78.233) * 43758.5453;
  phase = 2 * pi * (value - floor(value));
end
%=============================================================================
function [widths, tops, bottoms] = wordBoxes(parent, words, fontName)
  % width per pixel of font size; top and bottom of the glyphs from
  % the middle of the line, in font sizes: ascenders reach 0.37, lowercase
  % 0.17, the baseline lies at -0.3465 and descenders reach -0.557
  n = numel(words);
  widths = zeros(n, 1);
  tops = zeros(n, 1);
  bottoms = zeros(n, 1);
  probe = text(parent, 0, 0, '', 'Units', 'pixels', 'FontUnits', 'pixels', 'FontSize', 100, ...
    'FontName', fontName, 'Visible', 'off');
  for k = 1:n
    word = char(words{k});
    set(probe, 'String', word);
    extent = get(probe, 'Extent');
    widths(k) = extent(3) / 100;
    if any(ismember(word, ['bdfhijklt', 'A':'Z', '0':'9', '''"!?/\()[]{}|#$%&@^']))
      tops(k) = 0.37;
    else
      tops(k) = 0.17;
    end
    if any(ismember(word, 'gjpqyQ,;()[]{}|@$'))
      bottoms(k) = -0.557;
    else
      bottoms(k) = -0.3465;
    end
  end
  delete(probe);
end
%=============================================================================
function figSize = wordCloudFigureSize(parent)
  figSize = [1074 647];
  fig = ancestor(parent, 'figure');
  if isempty(fig) || ~isgraphics(fig)
    return
  end
  pos = fig.Position;
  if numel(pos) >= 4 && pos(3) > 0 && pos(4) > 0
    figSize = pos(3:4);
  end
end
%=============================================================================
function [colors, perWordColor] = wordColors(color, n)
  perWordColor = isnumeric(color) && size(color, 2) == 3 && size(color, 1) == n && n > 1;
  if perWordColor
    colors = color;
  else
    % the k-th word moves toward mid gray by (k - 1) / 99
    baseColor = validatecolor(color);
    mix = (0:n - 1)' / 99;
    colors = min(max(baseColor + mix * (0.5 - baseColor), 0), 1);
  end
end
%=============================================================================
function values = normalizedSizes(sizes, sizePower, scaleSizes)
  % sizes raised to sizePower, mapped to [0 1] over the range of scaleSizes
  % (sizes itself by default); an empty range maps every size to 1
  if nargin < 3
    scaleSizes = sizes;
  end
  values = double(sizes(:)) .^ sizePower;
  scaleValues = double(scaleSizes(:)) .^ sizePower;
  low = min(scaleValues);
  span = max(scaleValues) - low;
  if span > 0
    values = (values - low) ./ span;
  else
    values = ones(size(values));
  end
end
%=============================================================================
function scaleSizes = sizeScale(sizes, opts)
  scaleSizes = sizes;
  if isfield(opts, 'SizeScale') && ~isempty(opts.SizeScale)
    scaleSizes = opts.SizeScale;
  end
end
%=============================================================================
function n = highlightedCount(sizes, sizePower)
  % the words above half of the size range take the highlight color, five at
  % most; words of one size highlight the first one
  if max(sizes) == min(sizes)
    n = min(1, numel(sizes));
    return
  end
  n = min(5, sum(normalizedSizes(sizes, sizePower) > 0.5));
end
%=============================================================================
