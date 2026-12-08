%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Shows the legend of one stacked plot panel. The panel legend has the font size
% of its axes and its lower-left corner at a fixed fraction of the panel: 0.05
% from the left or bottom edge, 0.40 for the middle, 0.75 toward the right or top.
% Used by stackedplot.m (creation) and stackedplotRefresh.m.
function lg = stackedplotPanelLegend(ax, labels, location)
  [fx, fy] = legendAnchor(location);
  if isempty(labels)
    labels = {};
  end
  lg = legend(ax, labels);
  % an automatic location gives the legend its natural size, kept by 'none'
  set(lg, 'FontSize', ax.FontSize, 'Location', 'northeast');
  set(lg, 'Location', 'none', 'Units', 'normalized');
  panel = ax.Position;
  box = lg.Position;
  lg.Position = [panel(1) + fx * panel(3), panel(2) + fy * panel(4), box(3), box(4)];
end
%=============================================================================
function [fx, fy] = legendAnchor(location)
  names = {'northeast', 'northwest', 'north', 'southeast', 'southwest', 'south', 'east', 'west'};
  anchors = [0.75 0.75; 0.05 0.75; 0.40 0.75; 0.75 0.05; 0.05 0.05; 0.40 0.05; 0.75 0.40; 0.05 0.40];
  k = find(strcmpi(char(location), names), 1);
  if isempty(k)
    error('Nelson:stackedplot:invalidLegendLocation', ...
      'LegendLocation must be a compass direction such as ''northeast'', ''south'' or ''west''.');
  end
  fx = anchors(k, 1);
  fy = anchors(k, 2);
end
%=============================================================================
