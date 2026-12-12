%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [args, replaced, placement] = standaloneChartPlace(args, chartLabel)
  % without a Parent, a standalone chart takes the place of the current axes (or chart) of
  % the current figure; given a tiled layout, the place of its current axes. A held axes
  % cannot receive one. The caller deletes the replaced axes once the chart exists (in a
  % tiled layout the chart takes its tile), then applies placement (Units, Position).
  replaced = [];
  placement = {};
  [fig, layout, givenParent] = placementTarget(args);
  if isempty(fig)
    return
  end
  current = fig.CurrentAxes;
  if ~isReplaceable(current, givenParent, layout)
    if ~givenParent
      args = [{'Parent', fig}, args];
    end
    return
  end
  checkNotHeld(fig, current, chartLabel);
  replaced = current;
  if ~givenParent
    args = [{'Parent', current.Parent}, args];
  end
  if ~isgraphics(current.Parent, 'tiledlayout')
    placement = {'Units', current.Units, 'Position', current.Position};
  end
end
%=============================================================================
function [fig, layout, givenParent] = placementTarget(args)
  % the figure whose current axes may be replaced: the current figure without a Parent,
  % the figure of a tiled layout given as Parent, none for another Parent
  fig = [];
  layout = [];
  parentIndex = find(strcmp(args(1:2:end), 'Parent'), 1, 'last');
  givenParent = ~isempty(parentIndex);
  if ~givenParent
    fig = gcf();
    return
  end
  parent = args{2 * parentIndex};
  if isscalar(parent) && isgraphics(parent, 'tiledlayout')
    layout = parent;
    fig = ancestor(parent, 'figure');
  end
end
%=============================================================================
function tf = isReplaceable(current, givenParent, layout)
  % a current axes, in the given tiled layout when one is given
  tf = isscalar(current) && isgraphics(current);
  if tf && givenParent
    tf = isequal(current.Parent, layout);
  end
end
%=============================================================================
function checkNotHeld(fig, current, chartLabel)
  if isprop(current, 'NextPlot') && strcmp(current.NextPlot, 'add') && strcmp(fig.NextPlot, 'add')
    error('Nelson:graphics:chartOnHeldAxes', 'Adding %s to an axes is not supported. Turn hold off.', chartLabel);
  end
end
%=============================================================================
