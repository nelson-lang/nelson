%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Hidden colorbar properties of the reference: the X/Y ruler names stand for
% the colorbar properties, Orientation and X/YAxisLocation follow Location
% and AxisLocation, Colormap follows the axes until one is given, and Title is
% a text drawn above the bar.
%=============================================================================
function test_colorbar_hidden_properties()
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f);
  contour(ax, peaks(10));
  cb = colorbar(ax);
  %---------------------------------------------------------------------------
  % hidden names
  names = {'Title', 'Colormap', 'Orientation', 'YLim', 'XTick', 'EdgeColor', 'Editing'};
  for k = 1:numel(names)
    assert_istrue(isprop(cb, names{k}));
    assert_isfalse(any(strcmp(properties(cb), names{k})));
  end
  %---------------------------------------------------------------------------
  % ruler names stand for the colorbar properties
  pairs = {'YLim', 'Limits'; 'XLim', 'Limits'; 'YLimMode', 'LimitsMode'; ...
    'YTick', 'Ticks'; 'XTick', 'Ticks'; 'YTickMode', 'TicksMode'; ...
    'YTickLabel', 'TickLabels'; 'YTickLabelMode', 'TickLabelsMode'; ...
    'YDir', 'Direction'; 'XDir', 'Direction'; 'YColor', 'Color'; ...
    'XColor', 'Color'; 'EdgeColor', 'Color'; 'YLabel', 'Label'; 'XLabel', 'Label'};
  for k = 1:size(pairs, 1)
    assert_isequal(get(cb, pairs{k, 1}), get(cb, pairs{k, 2}));
  end
  cb.YLim = [0 5];
  assert_isequal(cb.Limits, [0 5]);
  assert_isequal(cb.LimitsMode, 'manual');
  assert_isequal(cb.YLimMode, 'manual');
  cb.YColor = [1 0 0];
  assert_isequal(cb.Color, [1 0 0]);
  assert_isequal(cb.EdgeColor, [1 0 0]);
  assert_isequal(cb.DirectionMode, 'auto');
  cb.YDir = 'reverse';
  assert_isequal(cb.Direction, 'reverse');
  assert_isequal(cb.DirectionMode, 'manual');
  %---------------------------------------------------------------------------
  % Orientation and ruler side
  assert_isequal(cb.Orientation, 'vertical');
  assert_isequal(cb.YAxisLocation, 'right');
  cb.Location = 'southoutside';
  assert_isequal(cb.Orientation, 'horizontal');
  assert_isequal(cb.YAxisLocation, 'bottom');
  assert_isequal(cb.XAxisLocation, 'bottom');
  cb.Location = 'westoutside';
  assert_isequal(cb.YAxisLocation, 'left');
  cb.Location = 'east';
  cb.AxisLocation = 'in';
  assert_isequal(cb.YAxisLocation, 'left');
  cb.AxisLocation = 'out';
  cb.Location = 'eastoutside';
  % a side given after AxisLocation was set leaves AxisLocation as it is
  cb.YAxisLocation = 'left';
  assert_isequal(cb.YAxisLocation, 'left');
  assert_isequal(cb.XAxisLocation, 'left');
  assert_isequal(cb.AxisLocation, 'out');
  assert_isequal(cb.Location, 'eastoutside');
  % the side follows a new Location once the figure is updated
  cb.Location = 'westoutside';
  drawnow();
  assert_isequal(cb.YAxisLocation, 'left');
  cb.Location = 'eastoutside';
  drawnow();
  assert_isequal(cb.YAxisLocation, 'right');
  cb.Orientation = 'horizontal';
  assert_isequal(cb.Orientation, 'horizontal');
  assert_isequal(cb.Location, 'eastoutside');
  assert_istrue(refused(cb, 'Orientation', 'zzz'));
  assert_istrue(refused(cb, 'YAxisLocation', 'zzz'));
  % on an automatic AxisLocation, a side given sets AxisLocation to 'in'
  f3 = figure('Visible', 'off');
  cb3 = colorbar(axes(f3));
  cb3.YAxisLocation = 'left';
  assert_isequal(cb3.AxisLocation, 'in');
  assert_isequal(cb3.AxisLocationMode, 'manual');
  delete(f3);
  %---------------------------------------------------------------------------
  % Colormap: the axes one until one is given
  assert_isequal(cb.Colormap, ax.Colormap);
  cb.Colormap = gray(4);
  assert_isequal(cb.Colormap, gray(4));
  assert_isfalse(isequal(ax.Colormap, gray(4)));
  assert_istrue(refused(cb, 'Colormap', [2 0 0]));
  assert_istrue(refused(cb, 'Colormap', ones(3, 2)));
  %---------------------------------------------------------------------------
  % Title: read-only text above the bar
  assert_istrue(isgraphics(cb.Title, 'text'));
  assert_isequal(cb.Title.String, '');
  assert_isequal(cb.Title.Units, 'points');
  assert_isequal(cb.Title.HorizontalAlignment, 'center');
  assert_isequal(cb.Title.VerticalAlignment, 'bottom');
  assert_isequal(cb.Title.FontSize, cb.FontSize);
  assert_istrue(refused(cb, 'Title', []));
  cb.Title.String = 'Units';
  assert_isequal(cb.Title.String, 'Units');
  cb.FontSize = 20;
  assert_isequal(cb.Title.FontSize, 9);
  %---------------------------------------------------------------------------
  % a copy keeps the title and the given colormap
  f2 = figure('Visible', 'off');
  axes(f2);
  copies = copyobj([cb, ax], f2);
  assert_isequal(copies(1).Title.String, 'Units');
  assert_isequal(copies(1).Colormap, gray(4));
  delete(f2);
  delete(f);
end
%=============================================================================
function tf = refused(h, name, value)
  tf = false;
  try
    set(h, name, value);
  catch
    tf = true;
  end
end
%=============================================================================
