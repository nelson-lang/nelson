%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function scatterhistogramRefresh(h)
  % lays a scatter histogram chart out again after a layout property changed
  if ~isgraphics(h) || ~strcmp(h.Type, 'scatterhistogram')
    return
  end
  state = h.UserData;
  if ~isstruct(state) || (isfield(state, 'LayoutInProgress') && state.LayoutInProgress)
    return
  end
  state = redrawDistributions(h, state);
  scatterhistogramLayout(h);
end
%=============================================================================
function state = redrawDistributions(h, state)
  % a histogram and a smoothed density are different objects: a style that goes
  % from one to the other draws the distributions again
  style = char(h.HistogramDisplayStyle);
  opts = state.Options;
  if strcmp(style, 'smooth') == strcmp(opts.HistogramDisplayStyle, 'smooth')
    if ~strcmp(style, opts.HistogramDisplayStyle)
      state.Options.HistogramDisplayStyle = style;
      h.UserData = state;
    end
    return
  end
  colors = zeros(state.Groups.Count, 3);
  for k = 1:state.Groups.Count
    colors(k, :) = seriesColor(state.Scatter(k), h.Color);
  end
  opts.HistogramDisplayStyle = style;
  if isscalar(opts.LineWidth)
    opts.LineWidth = h.LineWidth;
  end
  if isscalar(opts.LineStyle)
    opts.LineStyle = {char(h.LineStyle)};
  end
  delete(state.XHistogram(isgraphics(state.XHistogram)));
  delete(state.YHistogram(isgraphics(state.YHistogram)));
  [state.XHistogram, state.YHistogram] = scatterhistogramDistributions( ...
    state.XHistogramAxes, state.YHistogramAxes, state.XRenderData, state.YRenderData, ...
    opts, state.Groups, colors);
  state.Options = opts;
  h.UserData = state;
end
%=============================================================================
function color = seriesColor(scatterHandle, chartColor)
  % the colour of a group is that of its markers
  color = chartColor(1, :);
  if isgraphics(scatterHandle) && isnumeric(scatterHandle.MarkerEdgeColor) ...
      && numel(scatterHandle.MarkerEdgeColor) == 3
    color = scatterHandle.MarkerEdgeColor;
  end
end
%=============================================================================
