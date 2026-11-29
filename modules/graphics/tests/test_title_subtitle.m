%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Pin the calibration geometry for 573x460 on a 1024x768 CI runner.
set(groot, 'DefaultFigurePosition', [423 180 1074 646]);
%=============================================================================
f = figure('Visible', 'off');
plot([0 1]);
[t, s] = title('Straight Line', 'Slope = 1, y-Intercept = 0', 'Color', 'blue');
asserts.isequal(t.String, 'Straight Line');
asserts.isequal(s.String, 'Slope = 1, y-Intercept = 0');
asserts.isequal(t.Color, [0 0 1]);
asserts.isequal(s.Color, [0 0 1]);
asserts.isequal(t.Units, 'data');
asserts.isequal(s.Units, 'data');
asserts.isapprox(t.Position, expectedTitlePosition(gca(), true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(gca()), 1e-9);
asserts.isequal(t.FontSize, s.FontSize);
asserts.isequal(t.FontWeight, 'bold');
asserts.isequal(s.FontWeight, 'normal');
%=============================================================================
figureHeight = 646;
f = figure('Visible', 'off', 'Position', [100 100 1074 figureHeight]);
plot([0 1]);
ax = gca();
[t, s] = title('Straight Line', 'Slope = 1');
drawnow();
heightBefore = ax.Position(4);
% Default title+subtitle: they fit in the top margin (7.5 % of this figure), the axes
% height is the default one (0.815).
asserts.isapprox(heightBefore, 0.815, 5e-6);
t.FontSize = 16;
drawnow();
% A 16pt title with a subtitle is at the edge of that margin: the axes keeps its height
% within two pixels, the exact pixel depends on the font metrics.
asserts.istrue(abs(ax.Position(4) - 0.815) * figureHeight <= 2);
asserts.isapprox(t.Position, expectedTitlePosition(ax, true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(ax), 1e-5);
%=============================================================================
title('Only title');
ax = gca();
asserts.isequal(ax.Subtitle.String, '');
close all;
%=============================================================================
function pos = expectedSubtitlePosition(ax)
  yLimits = ax.YLim;
  x = expectedTitleXPosition(ax);
  yRange = yLimits(2) - yLimits(1);
  if yRange <= 0
    yRange = 1;
  end
  % a quarter of its font size, counted in points, as pixels above the plot box
  yOffset = 0.25 * ax.Subtitle.FontSize / plotBoxHeightPixels(ax);
  z = expectedTextZ(ax);
  pos = [x, yLimits(2) + yRange * yOffset, z];
end
%=============================================================================
function pos = expectedTitlePosition(ax, hasSubtitle)
  yLimits = ax.YLim;
  x = expectedTitleXPosition(ax);
  yRange = yLimits(2) - yLimits(1);
  if yRange <= 0
    yRange = 1;
  end
  % a quarter of its font size, counted in points, as pixels above the plot box, or above
  % the line of the subtitle and its own gap
  gap = 0.25 * ax.Title.FontSize;
  if hasSubtitle
    subtitlePixels = ax.Subtitle.FontSize * 96 / 72;
    gap = gap + 0.25 * ax.Subtitle.FontSize + round(1.1171875 * subtitlePixels);
  end
  yOffset = gap / plotBoxHeightPixels(ax);
  z = expectedTextZ(ax);
  pos = [x, yLimits(2) + yRange * yOffset, z];
end
%=============================================================================
function x = expectedTitleXPosition(ax)
  xLimits = ax.XLim;
  if strcmp(ax.TitleHorizontalAlignment, 'left')
    x = xLimits(1);
  elseif strcmp(ax.TitleHorizontalAlignment, 'right')
    x = xLimits(2);
  else
    x = (xLimits(1) + xLimits(2)) * 0.5;
    position = ax.Position;
    if ~isempty(ax.Children) && numel(position) >= 4 && abs(position(1) - 0.13) < 1e-12 ...
        && abs(position(2) - 0.11) < 1e-12 && abs(position(3) - 0.775) < 1e-12 ...
        && position(4) <= 0.815 + 1e-12 && position(4) >= 0.75
      x = x + (xLimits(2) - xLimits(1)) * 6.38457445e-7;
    end
  end
end
%=============================================================================
function z = expectedTextZ(ax)
  if isempty(ax.Children)
    zLimits = ax.ZLim;
    z = (zLimits(1) + zLimits(2)) * 0.5;
  else
    z = 0;
  end
end
%=============================================================================
function h = plotBoxHeightPixels(ax)
  % the plot box spans whole pixels
  fig = ancestor(ax, 'figure');
  bottom = ax.Position(2) * fig.Position(4);
  top = bottom + ax.Position(4) * fig.Position(4);
  h = floor(top + 0.5 + 1e-9) - floor(bottom + 0.5 + 1e-9);
end
%=============================================================================
