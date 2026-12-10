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
% Brushing: Shift toggles the points it covers, a box in a 3-D view, linked
% brushing and the workspace (linkdata, refreshdata, Create Variable).
%=============================================================================
function test_brush_linkdata()
  checkExtendToggles();
  checkThreeDBox();
  checkExport();
  checkRefreshdata();
  checkLinkdata();
  checkLinkedBrushing();
end
%=============================================================================
function checkExtendToggles()
  [f, h] = brushFigure();
  brushBox(f, [0.15 0.55], [0 1], false);
  assert_isequal(find(h.BrushData), 2:5);
  % with Shift, the covered points change state: 4 and 5 leave, 6 and 7 join
  brushBox(f, [0.35 0.75], [0 1], true);
  assert_isequal(find(h.BrushData), [2 3 6 7]);
  % without Shift, the box replaces the brush
  brushBox(f, [0.85 1], [0 1], false);
  assert_isequal(find(h.BrushData), [9 10]);
  close(f);
end
%=============================================================================
function checkThreeDBox()
  [f, h] = brushFigure();
  ax = ancestor(h, 'axes');
  set(h, 'ZData', 1:10);
  set(ax, 'ZLim', [0 10]);
  view(ax, 3);
  [px, py] = __data_to_figure_pixels__(ax, h.XData, h.YData, h.ZData);
  assert_istrue(all(isfinite([px, py])));
  % a box around the drawn points 3 to 5, whatever their depth
  box = [min(px(3:5)) - 1, max(px(3:5)) + 1, min(py(3:5)) - 1, max(py(3:5)) + 1];
  inside = find(px >= box(1) & px <= box(2) & py >= box(3) & py <= box(4));
  request = struct('action', 'brush', 'mode', 'region', ...
    'axesHandle', __web_graphics_handle__(ax, 'number'), ...
    'regionXFrac', [0 1], 'regionYFrac', [0 1], 'regionPx', box, 'extend', false);
  __web_figure_action__(__web_graphics_handle__(f, 'number'), jsonencode(request));
  assert_isequal(find(h.BrushData), inside);
  assert_istrue(all(ismember(3:5, inside)));
  close(f);
end
%=============================================================================
function checkExport()
  [f, h] = brushFigure();
  h.BrushData = uint8([0 1 1 0 0 0 0 0 0 0]);
  evalin('base', 'clear brushedData brushedData1');
  brushMenu(f, 'export');
  assert_isequal(evalin('base', 'brushedData'), [2 20; 3 30]);
  % the name already taken, the next one
  brushMenu(f, 'export');
  assert_isequal(evalin('base', 'brushedData1'), [2 20; 3 30]);
  evalin('base', 'clear brushedData brushedData1');
  close(f);
end
%=============================================================================
function checkRefreshdata()
  f = figure('Visible', 'off');
  assignin('base', 'refreshSource', [1 2 3]);
  h = plot(1:3);
  h.YDataSource = 'refreshSource * 2';
  refreshdata(h);
  assert_isequal(h.YData, [2 4 6]);
  % the workspace of the caller
  localValues = [7 8 9];
  h.YDataSource = 'localValues';
  refreshdata(f, 'caller');
  assert_isequal(h.YData, [7 8 9]);
  h.YDataSource = 'undefinedRefreshSource';
  assert_checkerror('refreshdata(h)', 'Undefined variable: undefinedRefreshSource');
  assert_checkerror('refreshdata(h, ''global'')', ...
    'The workspace must be ''base'' or ''caller''.', 'Nelson:refreshdata:invalidWorkspace');
  evalin('base', 'clear refreshSource');
  close(f);
end
%=============================================================================
function checkLinkdata()
  assignin('base', 'linkX', 1:5);
  assignin('base', 'linkY', (1:5) .^ 2);
  f = figure('Visible', 'off');
  h = plot(evalin('base', 'linkX'), evalin('base', 'linkY'));
  ld = linkdata(f);
  assert_isequal(ld.Enable, 'off');
  linkdata(f, 'on');
  assert_isequal(ld.Enable, 'on');
  assert_isequal({char(h.XDataSource), char(h.YDataSource)}, {'linkX', 'linkY'});
  % a change of the variable redraws the chart
  evalin('base', 'linkY(2) = 100;');
  waitFor(@() isequal(h.YData, [1 100 9 16 25]));
  assert_isequal(h.YData, [1 100 9 16 25]);
  % Enable is read only, the state is checked
  assert_checkerror('ld.Enable = ''off'';', 'Cannot set property: Enable');
  assert_checkerror('linkdata(f, ''maybe'')', ...
    'State must be either ''on'', ''off'', ''toggle'' or ''showdialog''.', ...
    'Nelson:linkdata:invalidState');
  linkdata(f, 'toggle');
  assert_isequal(ld.Enable, 'off');
  % unlinked, the chart keeps its data
  evalin('base', 'linkY(3) = -1;');
  for k = 1:10
    pause(0.05);
    drawnow();
  end
  assert_isequal(h.YData, [1 100 9 16 25]);
  close(f);
  evalin('base', 'clear linkX linkY');
end
%=============================================================================
function checkLinkedBrushing()
  assignin('base', 'sharedY', [3 1 4 1 5 9]);
  f1 = figure('Visible', 'off');
  h1 = plot(evalin('base', 'sharedY'), 'o');
  set(ancestor(h1, 'axes'), 'XLim', [0 7], 'YLim', [0 10]);
  f2 = figure('Visible', 'off');
  h2 = bar(evalin('base', 'sharedY'));
  linkdata(f1, 'on');
  linkdata(f2, 'on');
  assert_isequal(char(h2.YDataSource), 'sharedY');
  % brushing the first figure brushes the same points in the second
  brushBox(f1, [0 0.5], [0 1], false);
  assert_isequal(find(h1.BrushData), 1:3);
  assert_isequal(find(h2.BrushData), 1:3);
  % taking the brushed points out writes the variable
  brushMenu(f1, 'remove');
  assert_isequal(evalin('base', 'sharedY'), [1 5 9]);
  waitFor(@() isequal(h2.YData, [1 5 9]));
  assert_isequal(h2.YData, [1 5 9]);
  close([f1, f2]);
  evalin('base', 'clear sharedY');
end
%=============================================================================
function [f, h] = brushFigure()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes('Parent', f);
  h = line('Parent', ax, 'XData', 1:10, 'YData', (1:10) * 10, 'Marker', 'o');
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  drawnow();
end
%=============================================================================
function brushBox(f, xFraction, yFraction, extend)
  ax = get(f, 'CurrentAxes');
  request = struct('action', 'brush', 'mode', 'region', ...
    'axesHandle', __web_graphics_handle__(ax, 'number'), ...
    'regionXFrac', xFraction, 'regionYFrac', yFraction, 'extend', extend);
  __web_figure_action__(__web_graphics_handle__(f, 'number'), jsonencode(request));
end
%=============================================================================
function brushMenu(f, mode)
  request = struct('action', 'brush', 'mode', mode);
  __web_figure_action__(__web_graphics_handle__(f, 'number'), jsonencode(request));
end
%=============================================================================
function waitFor(condition)
  % the link timer runs while the figures are drawn
  for k = 1:60
    if condition()
      return;
    end
    pause(0.05);
    drawnow();
  end
end
%=============================================================================
