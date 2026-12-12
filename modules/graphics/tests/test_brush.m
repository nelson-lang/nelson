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
% BrushData: [] by default, any numeric array kept as given
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
p = plot(1:10, (1:10) .^ 2, '-o');
assert_isequal(p.BrushData, []);
assert_isequal(class(p.BrushData), 'double');
p.BrushData = uint8([0 0 1 1 0 0 0 0 0 1]);
assert_isequal(p.BrushData, uint8([0 0 1 1 0 0 0 0 0 1]));
p.BrushData = [1 0];
assert_isequal(p.BrushData, [1 0]);
p.BrushData = [0 2 0 0 0 0 0 0 0 0];
assert_isequal(p.BrushData, [0 2 0 0 0 0 0 0 0 0]);
msg = [_('Got error for property: BrushData'), newline, ...
  _('BrushData must be a numeric array (a nonzero element brushes a point).')];
assert_checkerror('p.BrushData = logical([0 1]);', msg);
assert_checkerror('p.BrushData = ''abc'';', msg);
% changing the data keeps the marks
p.BrushData = uint8([0 0 1 1 0 0 0 0 0 1]);
p.XData = 2:11;
assert_isequal(p.BrushData, uint8([0 0 1 1 0 0 0 0 0 1]));
% a hidden property holds the color the marks are drawn in
assert_isfalse(any(strcmp(fieldnames(get(p)), 'BrushColor')));
assert_isequal(get(p, 'BrushColor'), [1 0 0]);
close(f);
%=============================================================================
% the charts that take brushing
f = figure('Visible', 'off');
charts = {@() plot3(1:3, 1:3, 1:3), @() scatter(1:3, 1:3), @() surf(peaks(3)), ...
  @() bar(1:3), @() area(1:3), @() stem(1:3), @() stairs(1:3)};
for k = 1:numel(charts)
  clf(f);
  h = charts{k}();
  assert_istrue(isprop(h, 'BrushData'));
  assert_isequal(h.BrushData, []);
end
clf(f);
assert_istrue(isprop(bubblechart(1:3, 1:3, 1:3), 'BrushData'));
clf(f);
assert_istrue(isprop(compass(1, 1), 'BrushData'));
% function plots are not brushed
clf(f);
assert_isfalse(isprop(fplot(@sin), 'BrushData'));
clf(f);
assert_isfalse(isprop(fplot3(@sin, @cos, @(t) t), 'BrushData'));
clf(f);
assert_isfalse(isprop(fsurf(@(x, y) x + y), 'BrushData'));
clf(f);
assert_isfalse(isprop(image(magic(3)), 'BrushData'));
% lines and surfaces made by line(), surface() and the plots built on them are not brushed
clf(f);
ax = axes(f);
hold(ax, 'on');
assert_isfalse(isprop(line(ax, [0 1], [0 1]), 'BrushData'));
assert_isfalse(isprop(surface(ax, peaks(3)), 'BrushData'));
assert_isfalse(isprop(pcolor(ax, peaks(3)), 'BrushData'));
assert_isfalse(any(isprop(bar3(ax, magic(3)), 'BrushData')));
assert_isfalse(any(isprop(ribbon(ax, peaks(3)), 'BrushData')));
assert_istrue(isprop(plot(ax, 1:3), 'BrushData'));
assert_istrue(isprop(mesh(ax, peaks(3)), 'BrushData'));
assert_isequal(numel(findall(ax, '-property', 'BrushData')), 2);
clf(f);
assert_isfalse(isprop(histogram(1:3), 'BrushData'));
close(f);
%=============================================================================
% the frame is at the device scale: a pixel of a 560 pixels wide figure, read at that scale
pixelAt = @(img, row, column) squeeze(img(round((row - 0.5) * size(img, 2) / 560 + 0.5), ...
  round((column - 0.5) * size(img, 2) / 560 + 0.5), :))';
%=============================================================================
% a brushed line: a translucent band over its run of brushed points, a disc on the
% brushed point alone
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f, 'Position', [0 0 1 1], 'XLim', [0 10], 'YLim', [0 10], 'Visible', 'off');
hold(ax, 'on');
h = plot(ax, 1:9, 5 * ones(1, 9), 'Color', [0 0 1]);
set(f, 'Color', [1 1 1]);
img = getframe(f).cdata;
assert_isequal(pixelAt(img, 208, 224), uint8([255 255 255]));
h.BrushData = [0 1 1 0 0 0 0 1 0];
img = getframe(f).cdata;
% the band between the brushed points 2 and 3: the brush color at a fifth of its strength
assert_isequal(pixelAt(img, 208, 140), uint8([255 204 204]));
assert_isequal(pixelAt(img, 213, 140), uint8([255 204 204]));
assert_isequal(pixelAt(img, 216, 140), uint8([255 255 255]));
% no band between unbrushed points
assert_isequal(pixelAt(img, 208, 280), uint8([255 255 255]));
% the disc of the brushed point 8, alone
assert_isequal(pixelAt(img, 208, 448), uint8([255 204 204]));
assert_isequal(pixelAt(img, 208, 476), uint8([255 255 255]));
close(f);
%=============================================================================
% a brushed scatter: its brushed markers in red
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f, 'Position', [0 0 1 1], 'Visible', 'off');
s = scatter(ax, 1:3, [2 2 2], 200, [0 0 1], 'filled');
set(ax, 'XLim', [0 4], 'YLim', [0 4]);
s.BrushData = [0 1 0];
img = getframe(f).cdata;
assert_isequal(pixelAt(img, 210, 280), uint8([255 0 0]));
assert_isequal(pixelAt(img, 210, 140), uint8([0 0 255]));
close(f);
%=============================================================================
% a brushed bubble chart: its brushed bubbles in opaque red
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f, 'Position', [0 0 1 1], 'Visible', 'off');
bc = bubblechart(ax, 1:3, [2 2 2], [1 1 1], [0 0 1]);
set(ax, 'XLim', [0 4], 'YLim', [0 4]);
bc.BrushData = [0 1 0];
img = getframe(f).cdata;
assert_isequal(pixelAt(img, 210, 280), uint8([255 0 0]));
assert_isfalse(isequal(pixelAt(img, 210, 140), uint8([255 0 0])));
close(f);
%=============================================================================
% brushed bars, stems, areas and stairs are drawn in the brush color
charts = {@(ax) bar(ax, 1:3, [2 2 2]), [0 1 0], [315 280], [315 140]; ...
  @(ax) stem(ax, 1:3, [2 2 2]), [0 1 0], [315 280], [315 140]; ...
  @(ax) area(ax, 1:3, [2 2 2]), [1 1 0], [315 210], [315 350]; ...
  @(ax) stairs(ax, 1:3, [2 2 2]), [1 0 0], [210 210], [210 350]};
for k = 1:size(charts, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  ax = axes(f, 'Position', [0 0 1 1], 'Visible', 'off');
  h = charts{k, 1}(ax);
  set(ax, 'XLim', [0 4], 'YLim', [0 4]);
  h.BrushData = charts{k, 2};
  img = getframe(f).cdata;
  brushedPixel = charts{k, 3};
  otherPixel = charts{k, 4};
  assert_isequal(pixelAt(img, brushedPixel(1), brushedPixel(2)), uint8([255 0 0]));
  assert_isfalse(isequal(pixelAt(img, otherPixel(1), otherPixel(2)), uint8([255 0 0])));
  % clearing the marks draws the chart as it was
  h.BrushData = [];
  img = getframe(f).cdata;
  assert_isfalse(isequal(pixelAt(img, brushedPixel(1), brushedPixel(2)), uint8([255 0 0])));
  close(f);
end
%=============================================================================
% a brushed surface: a face whose four corners are brushed is red
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f, 'Position', [0 0 1 1], 'Visible', 'off');
sf = surf(ax, zeros(3), 'FaceColor', [0 0 1], 'EdgeColor', 'none');
view(ax, 2);
set(ax, 'XLim', [1 3], 'YLim', [1 3]);
sf.BrushData = [1 1 0; 1 1 0; 0 0 0];
img = getframe(f).cdata;
assert_isequal(pixelAt(img, 315, 140), uint8([255 0 0]));
assert_isequal(pixelAt(img, 105, 420), uint8([0 0 255]));
close(f);
%=============================================================================
% brush: one object per figure, its mode and its color
f = figure('Visible', 'off');
b = brush(f);
assert_isequal(class(b), 'BrushObject');
assert_isequal(b.FigureHandle, f);
assert_isequal(char(b.Enable), 'off');
assert_isequal(b.Color, [1 0 0]);
assert_isequal(char(b.UseLegacyExplorationModes), 'off');
brush(f, 'on');
assert_isequal(char(b.Enable), 'on');
brush(f, 'toggle');
assert_isequal(char(b.Enable), 'off');
brush(f);
assert_isequal(char(b.Enable), 'on');
brush(f, 'off');
b2 = brush(f);
assert_istrue(b2 == b);
assert_isequal(char(b.Enable), 'off');
brush(f, 'g');
assert_isequal(b.Color, [0 1 0]);
brush(f, [0 0 1]);
assert_isequal(b.Color, [0 0 1]);
brush(f, '#ff00ff');
assert_isequal(b.Color, [1 0 1]);
b.Color = 'red';
assert_isequal(b.Color, [1 0 0]);
assert_checkerror('brush(f, ''zz'');', ...
  'Brush color must be an RGB triplet, a color name or a hexadecimal color code.');
assert_checkerror('b.Enable = ''maybe'';', 'Enable must be ''on'' or ''off''.');
assert_checkerror('brush(1, ''on'');', 'First argument must be a figure handle.');
close(f);
%=============================================================================
% brushing from the figure window: a box, Shift adding, a click
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Position', [0.1 40 / 300 0.8 200 / 300], 'XLim', [0 10], 'YLim', [0 100]);
hold(ax, 'on');
h = plot(ax, 1:10, (1:10) .^ 2);
hold(ax, 'on');
s = scatter(ax, 1:10, 50 * ones(1, 10));
drawnow();
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
request = struct('action', 'brush', 'axesHandle', axesHandle, 'mode', 'region', ...
  'regionXFrac', [0.25 0.45], 'regionYFrac', [0.75 1]);
response = jsondecode(nelson.graphics.internal.webFigureAction(handle, jsonencode(request)));
assert_istrue(isfield(response, 'displayList'));
assert_isequal(h.BrushData, uint8([0 0 1 1 0 0 0 0 0 0]));
assert_isequal(s.BrushData, []);
request.regionXFrac = [0.75 0.95];
request.regionYFrac = [0 0.6];
request.extend = true;
nelson.graphics.internal.webFigureAction(handle, jsonencode(request));
assert_isequal(h.BrushData, uint8([0 0 1 1 0 0 0 1 1 0]));
assert_isequal(s.BrushData, uint8([0 0 0 0 0 0 0 1 1 0]));
% a new box without Shift replaces what is brushed
request.extend = false;
request.regionXFrac = [0 0.15];
request.regionYFrac = [0.9 1];
nelson.graphics.internal.webFigureAction(handle, jsonencode(request));
assert_isequal(h.BrushData, uint8([1 0 0 0 0 0 0 0 0 0]));
assert_isequal(s.BrushData, []);
% a click brushes the point under it: x = 5 is at 0.1 + 0.4 of the width
pick = struct('action', 'brush', 'axesHandle', axesHandle, 'mode', 'point', ...
  'x', 40 + 0.5 * 320, 'y', 40 + 0.25 * 200, 'extend', false);
nelson.graphics.internal.webFigureAction(handle, jsonencode(pick));
assert_isequal(h.BrushData, uint8([0 0 0 0 1 0 0 0 0 0]));
% the brush color of the figure goes with the marks
brush(f, 'm');
nelson.graphics.internal.webFigureAction(handle, jsonencode(request));
assert_isequal(get(h, 'BrushColor'), [1 0 1]);
% the callbacks of the brush run around a gesture
b = brush(f);
b.ActionPostCallback = @(src, event) setappdata(src, 'brushedAxes', event.Axes);
nelson.graphics.internal.webFigureAction(handle, jsonencode(request));
assert_isequal(getappdata(f, 'brushedAxes'), ax);
% clear takes every mark away
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'clear')));
assert_isequal(h.BrushData, []);
close(f);
%=============================================================================
% the menu of the brushed data: remove, remove unbrushed, replace with NaN
f = figure('Visible', 'off');
ax = axes(f);
hold(ax, 'on');
h = plot(ax, 1:5, [10 20 30 40 50]);
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
h.BrushData = uint8([0 1 1 0 0]);
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'remove')));
assert_isequal(h.XData, [1 4 5]);
assert_isequal(h.YData, [10 40 50]);
assert_isequal(h.BrushData, []);
h.BrushData = [1 0 1];
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'removeunbrushed')));
assert_isequal(h.XData, [1 5]);
assert_isequal(h.YData, [10 50]);
h.BrushData = [0 1];
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'nan')));
assert_isequal(h.XData, [1 5]);
assert_isequal(h.YData, [10 NaN]);
cla(ax);
% a scatter loses the size and the color of its removed points, not a shared color
s = scatter(ax, 1:3, 4:6, [10 20 30], [0 0 1]);
s.BrushData = [0 1 0];
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'remove')));
assert_isequal(s.XData, [1 3]);
assert_isequal(s.SizeData, [10 30]);
assert_isequal(s.CData, [0 0 1]);
s.CData = [1 0 0; 0 1 0];
s.BrushData = [1 0];
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'remove')));
assert_isequal(s.YData, 6);
assert_isequal(s.CData, [0 1 0]);
cla(ax);
sf = surf(ax, magic(3));
sf.BrushData = [1 0 0; 0 0 0; 0 0 1];
nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'brush', 'mode', 'remove')));
assert_isequal(sf.ZData, [NaN 1 6; 3 5 7; 4 9 NaN]);
assert_checkerror(['nelson.graphics.internal.webFigureAction(', ...
  'handle, jsonencode(struct(''action'', ''brush'', ''mode'', ''paint'')));'], ...
  'Unknown brushing mode.');
close(f);
%=============================================================================
