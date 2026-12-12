%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = newplot(varargin)
  narginchk(0, 1);
  nargoutchk(0, 1);

  gr = groot();
  applyFigureNextPlot = false;
  if (nargin() == 1)
    ax = varargin{1};
    if isempty(ax)
      ax = gca();
      % gca() may have just created the figure; refresh the stale (empty)
      % CurrentFigure captured above so fig.NextPlot below is valid.
      fig = gr.CurrentFigure;
    elseif isgraphics(ax, 'figure')
      fig = takeNewFigure(ax);
      ax = fig.CurrentAxes;
      applyFigureNextPlot = true;
      if isempty(ax)
        ax = axes(fig);
      end
    else
      fig = ancestor(ax, 'figure');
    end
  else
    if ~isempty(gr.CurrentFigure)
      takeNewFigure(gr.CurrentFigure);
    end
    ax = gca();
    fig = gr.CurrentFigure;
  end

  if isscalar(ax) && (isgraphics(ax, 'heatmap') || isgraphics(ax, 'parallelplot'))
    ax = releaseChartAxes(ax);
  end
  if isscalar(ax) && isgraphics(ax) && ~isprop(ax, 'NextPlot')
    % a standalone chart (scatterhistogram) gives its place to a new axes
    holder = ax.Parent;
    delete(ax);
    ax = axes(holder);
  end

  figNextPlot = lower(fig.NextPlot);
  if (applyFigureNextPlot && any(strcmp(figNextPlot, {'replace', 'replacechildren', 'replaceall'})))
    clf(fig);
    ax = gca();
  end

  axNextPlot = lower(ax.NextPlot);
  if (strcmp(axNextPlot, 'replacechildren'))
    cla(ax);
  elseif (strcmp(axNextPlot, 'replace') && strcmp(get(ax, 'YYAxis'), 'on'))
    % with two y rulers, 'replace' clears the active side and leaves the other one
    cla(ax);
    resetAxesAutoModes(ax);
    resetAxesTextObjects(ax);
  elseif (strcmp(axNextPlot, 'replace'))
    % 'replace' deletes the children and resets every property of the axes but its
    % Position and its Units.
    % reset deletes the title, the labels and the secondary labels too
    cla(ax);
    reset(ax);
    nelson.graphics.internal.seriesCycle(ax, 1);
  elseif (strcmp(axNextPlot, 'replaceall'))
    cla(ax);
    reset(ax);
    nelson.graphics.internal.seriesCycle(ax, 1);
  end
  if (nargin() == 1)
    h = ax;
  else
    h = gca();
  end
  if (nargout == 1)
    varargout{1} = h;
  end
end
%=============================================================================
% A figure whose NextPlot is 'new' is left as it is: the plot goes to a new figure.
function fig = takeNewFigure(fig)
  if strcmpi(fig.NextPlot, 'new')
    fig = figure('Visible', fig.Visible);
  end
end
%=============================================================================
function ax = releaseChartAxes(chart)
  % a new plot takes the place of a hosted chart: its colorbar or legend goes, its
  % axes is reused
  state = chart.UserData;
  ax = state.Axes;
  decorations = {'Colorbar', 'Legend'};
  for k = 1:numel(decorations)
    name = decorations{k};
    if isfield(state, name) && isscalar(state.(name)) && isgraphics(state.(name))
      delete(state.(name));
    end
  end
end
%=============================================================================
function resetAxesAutoModes(ax)
  modeProperties = {'XLimMode', 'YLimMode', 'ZLimMode', 'CLimMode', 'ALimMode', ...
    'XTickMode', 'YTickMode', 'ZTickMode', 'XTickLabelMode', 'YTickLabelMode', ...
    'ZTickLabelMode', 'DataAspectRatioMode', 'PlotBoxAspectRatioMode', ...
    'CameraPositionMode', 'CameraTargetMode', 'CameraUpVectorMode', ...
    'CameraViewAngleMode'};
  for k = 1:numel(modeProperties)
    name = modeProperties{k};
    if isprop(ax, name)
      set(ax, name, 'auto');
    end
  end
end
%=============================================================================
