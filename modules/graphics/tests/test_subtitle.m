%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% <--ADV-CLI MODE-->
%=============================================================================
f = figure('Visible', 'off');
plot([0 2], [1 5]);
s = subtitle('Slope = 2');
ax = gca();
asserts.isequal(s.Type, 'text');
asserts.isequal(ax.Subtitle, s);
asserts.isequal(fieldnames(s), referenceTextProperties());
asserts.isequal(s.String, 'Slope = 2');
asserts.isequal(s.Units, 'data');
asserts.isapprox(s.Position, expectedSubtitlePosition(ax), 1e-9);
asserts.isequal(s.HorizontalAlignment, 'center');
asserts.isequal(s.VerticalAlignment, 'bottom');
asserts.isequal(s.FontWeight, 'normal');
asserts.isequal(s.FontName, 'Helvetica');
asserts.isequal(char(s.Clipping), 'off');
asserts.isequal(char(s.HandleVisibility), 'off');
asserts.isequal(char(s.AffectAutoLimits), 'off');
asserts.isequal(s.Color, [0.129411764705882 0.129411764705882 0.129411764705882]);
close(f);
%=============================================================================
% The top margin of this figure (7.5 % of its height) holds a title and a subtitle: the
% plot box keeps its default place. A smaller figure would give them room.
f = figure('Visible', 'off', 'Position', [100 100 1074 646]);
plot([0 2], [1 5]);
t = title('Straight Line');
s = subtitle('Slope = 2, y-Intercept = 1');
ax = gca();
drawnow();
asserts.isapprox(ax.Position, [0.13 0.11 0.775 0.815], 2.5e-6);
asserts.isequal(t.FontSize, 11);
asserts.isequal(s.FontSize, 11);
asserts.isapprox(t.Position, expectedTitlePosition(ax, true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(ax), 1e-9);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = gca();
ax.FontSize = 13;
s = subtitle('Scaled subtitle');
asserts.isapprox(s.FontSize, 14.3, 1e-12);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = gca();
ax.Visible = 'off';
s = subtitle('Hidden subtitle', 'Color', 'm');
% Like the title, a subtitle on a hidden axes stays visible.
asserts.isequal(char(s.Visible), 'on');
asserts.isequal(s.Color, [1 0 1]);
ax.Visible = 'on';
asserts.isequal(char(s.Visible), 'on');
close(f);
%=============================================================================
f = figure('Visible', 'off');
plot([0 1]);
t = title('Straight Line');
s = subtitle('Slope = 1, y-Intercept = 0', 'Color', 'blue');
asserts.isequal(t.String, 'Straight Line');
asserts.isequal(s.String, 'Slope = 1, y-Intercept = 0');
asserts.isequal(s.Color, [0 0 1]);
asserts.isequal(t.Units, 'data');
asserts.isapprox(t.Position, expectedTitlePosition(gca(), true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(gca()), 1e-9);
asserts.isequal(t.FontWeight, 'bold');
asserts.isequal(s.FontWeight, 'normal');
asserts.isequal(char(t.AffectAutoLimits), 'off');
asserts.isequal(char(s.AffectAutoLimits), 'off');
close(f);
%=============================================================================
f = figure('Visible', 'off');
plot([0 1]);
t = title('Aligned title');
s = subtitle('Aligned subtitle');
ax = gca();
ax.TitleHorizontalAlignment = 'left';
asserts.isapprox(t.Position, expectedTitlePosition(ax, true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(ax), 1e-9);
asserts.isequal(t.HorizontalAlignment, 'left');
asserts.isequal(s.HorizontalAlignment, 'left');
ax.TitleHorizontalAlignment = 'right';
asserts.isapprox(t.Position, expectedTitlePosition(ax, true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(ax), 1e-9);
asserts.isequal(t.HorizontalAlignment, 'right');
asserts.isequal(s.HorizontalAlignment, 'right');
ax.TitleHorizontalAlignment = 'center';
asserts.isapprox(t.Position, expectedTitlePosition(ax, true), 1e-3);
asserts.isapprox(s.Position, expectedSubtitlePosition(ax), 1e-9);
asserts.isequal(t.HorizontalAlignment, 'center');
asserts.isequal(s.HorizontalAlignment, 'center');
close(f);
%=============================================================================
f = figure('Visible', 'off');
s = subtitle({'Slope = 2', 'y-Intercept = 1'});
asserts.isequal(s.String, {'Slope = 2'; 'y-Intercept = 1'});
s = subtitle(["Top line" "Bottom line"], "Interpreter", "none");
asserts.isequal(s.String, {'Top line'; 'Bottom line'});
asserts.isequal(s.Interpreter, 'none');
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = axes();
s = subtitle(ax, 'Target axes', 'FontSize', 12, 'FontWeight', 'bold');
asserts.isequal(ax.Subtitle, s);
asserts.isequal(s.String, 'Target axes');
asserts.isequal(s.FontSize, 12);
asserts.isequal(s.FontWeight, 'bold');
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax = axes();
s = subtitle(ax, 'Manual subtitle position', 'Units', 'normalized', 'Position', [0.25 0.9 0]);
asserts.isequal(s.Units, 'normalized');
asserts.isequal(s.Position, [0.25 0.9 0]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
t = tiledlayout(f, 1, 2);
s = subtitle(t, 'Shared subtitle', 'Color', 'red');
asserts.istrue(isgraphics(s));
asserts.isfalse(isprop(s, 'Type'));
asserts.isfalse(isprop(s, 'Position'));
asserts.istrue(isprop(s, 'FontSizeMode'));
asserts.isequal(fieldnames(s), referenceLayoutTextProperties());
asserts.isequal(t.Subtitle, s);
asserts.isequal(s.String, 'Shared subtitle');
asserts.isequal(s.Color, [1 0 0]);
asserts.isequal(s.HorizontalAlignment, 'center');
asserts.isequal(s.VerticalAlignment, 'bottom');
asserts.isequal(s.FontSize, 12);
asserts.isequal(s.FontSizeMode, 'auto');
s.FontSizeMode = 'manual';
asserts.isequal(s.FontSizeMode, 'manual');
asserts.isequal(s.FontWeight, 'normal');
close(f);
%=============================================================================
f = figure('Visible', 'off', 'InnerPosition', [100 100 560 420]);
t = tiledlayout(f, 2, 2);
ax1 = nexttile(t);
plot(1:5, 1:5);
ax2 = nexttile(t);
plot(1:5, 5:-1:1);
subtitle(t, 'Layout subtitle');
drawnow();
% the OuterPosition of a tile is its Position widened by its TightInset; values
% measured, within 2.5e-3 (one pixel: text metrics)
layoutTolerance = 2.5e-3;
asserts.isapprox(ax1.Position, [0.13 0.5781 0.3175 0.3281], 0, layoutTolerance);
asserts.isapprox(ax1.OuterPosition, [0.11048 0.53683 0.34345 0.38556], 0, layoutTolerance);
title(t, 'Layout title');
drawnow();
asserts.isapprox(ax1.Position, [0.13 0.54913 0.3175 0.29913], 0, layoutTolerance);
asserts.isapprox(ax1.OuterPosition, [0.11048 0.50786 0.34345 0.35659], 0, layoutTolerance);
asserts.isapprox(ax2.Position, [0.5875 0.54913 0.3175 0.29913], 0, layoutTolerance);
asserts.isapprox(ax2.OuterPosition, [0.56798 0.50786 0.34345 0.35659], 0, layoutTolerance);
close(f);
%=============================================================================
f = figure('Visible', 'off');
ax1 = subplot(1, 2, 1);
ax2 = subplot(1, 2, 2);
s = subtitle([ax1 ax2], 'Array subtitle');
asserts.isequal(size(s), [1 2]);
asserts.isequal(s(1), ax1.Subtitle);
asserts.isequal(s(2), ax2.Subtitle);
asserts.isequal(s(1).String, 'Array subtitle');
asserts.isequal(s(2).String, 'Array subtitle');
close(f);
%=============================================================================
f = figure('Visible', 'off');
s1 = subtitle('First subtitle');
s1.Color = [1 0 0];
s2 = subtitle('Second subtitle');
ax = gca();
asserts.istrue(isgraphics(s1));
asserts.isequal(s1, s2);
asserts.isequal(s2.Type, 'text');
asserts.isequal(ax.Subtitle, s2);
asserts.isequal(s2.String, 'Second subtitle');
asserts.isequal(s2.Color, [1 0 0]);
close(f);
%=============================================================================
f = figure('Visible', 'off');
asserts.checkerror('subtitle(gcf(), ''bad'')', getString(message('Nelson:subtitle:invalidInputArgument')));
asserts.checkerror('subtitle(axes())', getString(message('Nelson:subtitle:textExpected')));
asserts.checkerror('subtitle(42)', getString(message('Nelson:subtitle:textExpected')));
close(f);
%=============================================================================
function pos = expectedSubtitlePosition(ax)
  xLimits = ax.XLim;
  yLimits = ax.YLim;
  if strcmp(ax.TitleHorizontalAlignment, 'left')
    x = xLimits(1);
  elseif strcmp(ax.TitleHorizontalAlignment, 'right')
    x = xLimits(2);
  else
    x = expectedTitleXPosition(ax);
  end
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
  xLimits = ax.XLim;
  yLimits = ax.YLim;
  if strcmp(ax.TitleHorizontalAlignment, 'left')
    x = xLimits(1);
  elseif strcmp(ax.TitleHorizontalAlignment, 'right')
    x = xLimits(2);
  else
    x = expectedTitleXPosition(ax);
  end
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
function z = expectedTextZ(ax)
  if isempty(ax.Children)
    zLimits = ax.ZLim;
    z = (zLimits(1) + zLimits(2)) * 0.5;
  else
    z = 0;
  end
end
%=============================================================================
function x = expectedTitleXPosition(ax)
  xLimits = ax.XLim;
  x = (xLimits(1) + xLimits(2)) * 0.5;
  if ~isempty(ax.Children)
    x = x + (xLimits(2) - xLimits(1)) * 6.38457445e-7;
  end
end
%=============================================================================
function names = referenceTextProperties()
  names = {'Color'; 'ColorMode'; 'Position'; 'String'; 'Interpreter'; 'Extent'; 'Rotation';
    'FontName'; 'FontUnits'; 'FontSize'; 'FontAngle'; 'FontWeight'; 'HorizontalAlignment';
    'VerticalAlignment'; 'EdgeColor'; 'LineStyle'; 'LineWidth'; 'BackgroundColor'; 'Margin';
    'Editing'; 'Clipping'; 'FontSmoothing'; 'Interactions'; 'Units'; 'Children'; 'Parent';
    'Visible'; 'HandleVisibility'; 'ButtonDownFcn'; 'ContextMenu'; 'BusyAction'; 'BeingDeleted';
    'Interruptible'; 'CreateFcn'; 'DeleteFcn'; 'Type'; 'Tag'; 'UserData'; 'Selected';
    'SelectionHighlight'; 'HitTest'; 'PickableParts'; 'AffectAutoLimits'; 'SeriesIndex'};
end
%=============================================================================
function names = referenceLayoutTextProperties()
  names = {'String'; 'FontName'; 'FontSize'; 'FontAngle'; 'FontWeight'; 'Rotation';
    'HorizontalAlignment'; 'VerticalAlignment'; 'Interpreter'; 'Color'; 'Children'; 'Parent';
    'Visible'; 'HandleVisibility'};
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
