%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [ax, h1, h2] = plotyy(varargin)
  % plotyy(x1, y1, x2, y2), plotyy(x1, y1, x2, y2, fun), plotyy(x1, y1, x2, y2, fun1, fun2),
  % plotyy(ax, ...): two y-axes sharing the x data, ticks lined up on both sides
  nargoutchk(0, 3);
  [parent, args] = graphicsParseParent(varargin);
  [x1, y1, x2, y2, fun1, fun2] = plotyyArguments(args);
  if isempty(parent)
    ax1 = newplot();
  else
    ax1 = newplot(parent);
  end
  fig = ancestor(ax1, 'figure');
  h1 = plotOn(fig, ax1, fun1, x1, y1);
  ax2 = axes('Parent', fig, 'Units', ax1.Units, 'Position', ax1.Position);
  h2 = plotOn(fig, ax2, fun2, x2, y2);
  continueColorCycle(ax2, h2, numel(h1));
  set(ax2, 'Units', ax1.Units, 'Position', ax1.Position, 'Color', 'none', ...
    'YAxisLocation', 'right', 'Box', 'off', 'HitTest', 'off', 'NextPlot', 'replace');
  set(ax1, 'Box', 'on', 'NextPlot', 'replace');
  % the two axes move and resize together
  link = nelson.graphics.internal.graphicsLink('create', [ax1, ax2], {'Position'}, false);
  nelson.graphics.internal.graphicsLink('sync', link);
  sharedXLimits(ax1, ax2);
  if strcmp(ax1.YScale, 'linear') && strcmp(ax2.YScale, 'linear')
    alignYTicks(ax1, ax2);
  end
  axisColorFromSeries(ax1, h1);
  axisColorFromSeries(ax2, h2);
  % the left axes is the current one, the right one stays on top to show its data
  set(fig, 'CurrentAxes', ax1);
  uistack(ax2, 'top');
  ax = [ax1, ax2];
end
%=============================================================================
function [x1, y1, x2, y2, fun1, fun2] = plotyyArguments(args)
  if numel(args) < 4
    error('Nelson:plotyy:notEnoughInputs', 'Not enough input arguments.');
  end
  if numel(args) > 6
    error('Nelson:plotyy:tooManyInputs', 'Too many input arguments.');
  end
  [x1, y1, x2, y2] = args{1:4};
  fun1 = 'plot';
  if numel(args) >= 5
    fun1 = args{5};
  end
  fun2 = fun1;
  if numel(args) == 6
    fun2 = args{6};
  end
  if ~(ischar(fun1) || isstring(fun1) || isa(fun1, 'function_handle')) ...
      || ~(ischar(fun2) || isstring(fun2) || isa(fun2, 'function_handle'))
    error('Nelson:plotyy:invalidFunction', 'Plot functions must be names or function handles.');
  end
end
%=============================================================================
function h = plotOn(fig, ax, fun, x, y)
  % the plot function draws in the current axes, as any user function would
  set(fig, 'CurrentAxes', ax);
  if isstring(fun)
    fun = char(fun);
  end
  if ischar(fun) && ~any(exist(fun) == [2 3 5])
    error('Nelson:plotyy:undefinedFunction', 'Undefined function ''%s''.', fun);
  end
  h = feval(fun, x, y);
  h = h(:)';
end
%=============================================================================
function continueColorCycle(ax, h, offset)
  % the right side series follow the left side ones in the color order
  colorOrder = ax.ColorOrder;
  for k = 1:numel(h)
    if isprop(h(k), 'ColorMode') && strcmp(h(k).ColorMode, 'auto') && ~isempty(colorOrder)
      row = mod(offset + k - 1, size(colorOrder, 1)) + 1;
      set(h(k), 'Color', colorOrder(row, :), 'ColorMode', 'auto');
    end
  end
  ax.ColorOrderIndex = numel(h) + 1;
end
%=============================================================================
function sharedXLimits(ax1, ax2)
  limits1 = ax1.XLim;
  limits2 = ax2.XLim;
  limits = [min(limits1(1), limits2(1)), max(limits1(2), limits2(2))];
  set([ax1, ax2], 'XLim', limits);
end
%=============================================================================
function axisColorFromSeries(ax, h)
  % one series gives its color to its y-axis
  if isscalar(h) && isprop(h, 'Color') && isnumeric(h.Color) && numel(h.Color) == 3
    ax.YColor = h.Color;
  end
end
%=============================================================================
function alignYTicks(ax1, ax2)
  % both axes get the same number of tick intervals, on round steps no finer than their own
  [limits1, step1] = autoTickLayout(ax1);
  [limits2, step2] = autoTickLayout(ax2);
  options1 = roundedLayouts(limits1, step1);
  options2 = roundedLayouts(limits2, step2);
  counts = intersect(options1(:, 1), options2(:, 1));
  counts = counts(counts <= 8);
  if isempty(counts)
    counts = union(options1(:, 1), options2(:, 1));
    counts = counts(counts <= 8);
  end
  % the least unused range wins; on a tie, about five intervals
  best = [];
  bestCost = [inf, inf];
  for m = counts(:)'
    layout1 = layoutWithCount(options1, limits1, step1, m);
    layout2 = layoutWithCount(options2, limits2, step2, m);
    waste = layoutSpan(layout1) / diff(limits1) + layoutSpan(layout2) / diff(limits2);
    cost = [round(waste * 1e9) / 1e9, abs(m - 5)];
    if cost(1) < bestCost(1) || (cost(1) == bestCost(1) && cost(2) < bestCost(2))
      bestCost = cost;
      best = [layout1; layout2];
    end
  end
  if ~isempty(best)
    applyLayout(ax1, best(1, :));
    applyLayout(ax2, best(2, :));
  end
end
%=============================================================================
function [limits, step] = autoTickLayout(ax)
  limits = ax.YLim;
  ticks = ax.YTick;
  if numel(ticks) >= 2
    step = ticks(2) - ticks(1);
  else
    step = diff(limits);
  end
  if ~(diff(limits) > 0) || ~(step > 0)
    limits = limits(1) + [-1 1];
    step = 1;
  end
end
%=============================================================================
function options = roundedLayouts(limits, step0)
  % [intervals, low, high, step] for each round step from step0 up
  options = zeros(0, 4);
  for s = roundSteps(step0)
    low = floor(limits(1) / s + 1e-9) * s;
    high = ceil(limits(2) / s - 1e-9) * s;
    m = max(1, round((high - low) / s));
    if ~any(options(:, 1) == m)
      options(end + 1, :) = [m, low, low + m * s, s]; %#ok<AGROW>
    end
  end
end
%=============================================================================
function steps = roundSteps(step0)
  k = floor(log10(step0));
  steps = reshape([1; 2; 5] * 10 .^ (k:(k + 4)), 1, []);
  steps = steps(steps >= step0 * (1 - 1e-9));
end
%=============================================================================
function layout = layoutWithCount(options, limits, step0, m)
  row = find(options(:, 1) == m, 1);
  if ~isempty(row)
    layout = options(row, 2:4);
    return
  end
  % no step lands on m intervals: the highest limit moves up
  for s = roundSteps(step0)
    low = floor(limits(1) / s + 1e-9) * s;
    if low + m * s >= limits(2) - 1e-9 * s
      layout = [low, low + m * s, s];
      return
    end
  end
  layout = [limits(1), limits(2), diff(limits) / m];
end
%=============================================================================
function span = layoutSpan(layout)
  span = layout(2) - layout(1);
end
%=============================================================================
function applyLayout(ax, layout)
  step = layout(3);
  m = round((layout(2) - layout(1)) / step);
  ticks = round((layout(1) + (0:m) * step) / step) * step;
  set(ax, 'YLim', [ticks(1), ticks(end)], 'YTick', ticks);
end
%=============================================================================
