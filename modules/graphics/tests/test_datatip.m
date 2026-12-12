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
% A DataTip is a child of its series: it sits on a point of the series, snapped to
% the nearest vertex (or between two vertices with SnapToDataVertex 'off') in the
% display space of the axes, and its Content lists the rows of the DataTipTemplate
% at that point. Measured values.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
h = plot(ax, 1:10, (1:10).^2);
dt = datatip(h);
assert_isequal(class(dt), 'nelson.graphics.datatip.DataTip');
assert_isequal(dt.Type, 'datatip');
assert_isequal(dt.Tag, 'datatip');
assert_isequal(dt.Location, 'northeast');
assert_isequal(char(dt.SnapToDataVertex), 'on');
assert_isequal(dt.DataIndex, 1);
assert_isequal(dt.InterpolationFactor, 0);
assert_isequal(dt.FontSize, 10);
assert_isequal(dt.FontAngle, 'normal');
assert_isequal(dt.Interpreter, 'tex');
assert_isequal(dt.FontName, 'Helvetica');
assert_isequal(dt.LocationMode, 'auto');
assert_isequal(dt.FontSizeMode, 'auto');
assert_isequal(dt.Content, {'X 1'; 'Y 1'});
assert_isequal([dt.X, dt.Y, dt.Z], [1 1 0]);
assert_isequal(dt.Parent, h);
assert_isequal(numel(h.Children), 1);
assert_isequal(numel(ax.Children), 1);
names = fieldnames(dt);
assert_istrue(all(ismember({'Location'; 'SnapToDataVertex'; 'DataIndex'; ...
  'InterpolationFactor'; 'Content'; 'X'; 'Y'; 'Z'}, names)));
assert_isfalse(any(ismember({'Theta'; 'R'}, names)));
%=============================================================================
% positions snap to the nearest vertex
dt2 = datatip(h, 5, 25);
assert_isequal([dt2.DataIndex, dt2.X, dt2.Y], [5 5 25]);
dt3 = datatip(h, 5.4, 27);
assert_isequal([dt3.DataIndex, dt3.X, dt3.Y], [5 5 25]);
dt4 = datatip(h, 'DataIndex', 7, 'Location', 'southwest');
assert_isequal([dt4.DataIndex, dt4.X, dt4.Y], [7 7 49]);
assert_isequal(dt4.Location, 'southwest');
assert_isequal(dt4.LocationMode, 'manual');
dt5 = datatip(h, 5.4, 27, 'SnapToDataVertex', 'off');
assert_isequal(dt5.DataIndex, 5);
assert_isapprox([dt5.X, dt5.Y], [5.31715 28.4887], 1e-3);
dt4.DataIndex = 3;
assert_isequal([dt4.X, dt4.Y], [3 9]);
% a new X keeps the current Y
dt4.X = 8;
assert_isequal([dt4.DataIndex, dt4.X, dt4.Y], [6 6 36]);
assert_isequal(numel(h.Children), 5);
assert_isequal(numel(findobj(f, 'Type', 'datatip')), 5);
assert_isequal(numel(ax.Children), 1);
%=============================================================================
% DataIndex; the position snaps in the display space of the axes, here of a box
% 0.6331 times as high as it is wide
f2 = figure('Visible', 'off', 'Position', [100 100 859 517]);
h2 = plot(axes(f2), 1:10, (1:10).^2);
d = datatip(h2, 'DataIndex', 20);
assert_isequal(d.DataIndex, 10);
msg = [_('Got error for property: DataIndex'), newline, ...
  _('Value should be an positive integer value > 0.')];
assert_checkerror('datatip(h, ''DataIndex'', 2.5)', msg);
d = datatip(h2, 4, 16);
d.DataIndex = 11;
assert_isequal(d.DataIndex, 10);
% a new Y keeps the current X
d.Y = 70;
assert_isequal([d.DataIndex, d.X, d.Y], [9 9 81]);
d.SnapToDataVertex = 'off';
d.X = 4.5;
assert_isequal(d.DataIndex, 6);
assert_isapprox([d.X, d.Y, d.InterpolationFactor], [6.25775 39.3507 0.257748], 1e-4);
msg = [_('Got error for property: Location'), newline, _('Illegal selection for property.')];
assert_checkerror('d.Location = ''bad'';', msg);
close(f2);
%=============================================================================
% fonts follow the DataTipTemplate until set on the data tip
d = datatip(h, 4, 16);
d.FontSize = 14;
assert_isequal(d.FontSizeMode, 'manual');
assert_isequal(h.DataTipTemplate.FontSize, 10);
h.DataTipTemplate.FontSize = 8;
d2 = datatip(h, 2, 4);
assert_isequal([d.FontSize, d2.FontSize], [14 8]);
assert_isequal(d2.FontSizeMode, 'auto');
h.DataTipTemplate.Interpreter = 'none';
assert_isequal(d2.Interpreter, 'none');
assert_isequal(h.DataTipTemplate.FontAngle, 'normal');
%=============================================================================
% the content reads the rows of the template
h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('I', 1:10);
assert_isequal(d2.Content, {'X 2'; 'Y 4'; 'I 2'});
h.DataTipTemplate.DataTipRows(1).Label = 'Time';
h.DataTipTemplate.DataTipRows(1).Format = '%.2f';
assert_isequal(d2.Content, {'Time 2.00'; 'Y 4'; 'I 2'});
% and follows the data
h.YData = 2 * h.YData;
assert_isequal(d2.Content, {'Time 2.00'; 'Y 8'; 'I 2'});
assert_isequal(d2.Y, 8);
delete(h);
assert_isfalse(isvalid(d2));
assert_isequal(numel(findobj(f, 'Type', 'datatip')), 0);
close(f);
%=============================================================================
% the target must take data tips
f = figure('Visible', 'off');
ax = axes(f);
assert_checkerror('datatip(ax)', _('Target must be a chart object that supports data tips.'));
close(f);
%=============================================================================
% a chart in three dimensions needs x, y and z
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
s = surf(axes(f), peaks(5));
assert_checkerror('datatip(s, 2, 3)', _('A data tip on a chart in three dimensions needs x, y and z coordinates.'));
d = datatip(s, 2, 3, 0.5);
assert_isequal(d.DataIndex, 8);
assert_isapprox([d.X, d.Y, d.Z], [2 3 -2.77361], 1e-5);
assert_isequal(d.Content, {'X 2'; 'Y 3'; 'Z -2.77361'});
close(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
sc = scatter(axes(f), 1:5, [2 4 1 3 5]);
d = datatip(sc, 3, 1);
assert_isequal([d.DataIndex, d.X, d.Y], [3 3 1]);
assert_isequal(d.Content, {'X 3'; 'Y 1'});
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
b = bar(axes(f), [3 5 2]);
d = datatip(b, 2, 5);
assert_isequal([d.DataIndex, d.X, d.Y], [2 2 5]);
assert_isequal(d.Content, {'X 2'; 'Y 5'});
close(f);
%=============================================================================
% a datetime ruler gives the position as a datetime
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = plot(axes(f), datetime(2024, 1, 1) + days(0:2), [1 2 3]);
d = datatip(h, datetime(2024, 1, 2), 2);
assert_isequal(d.DataIndex, 2);
assert_istrue(isdatetime(d.X));
assert_isequal(d.Content, {'X Jan 02, 2024, 00:00'; 'Y 2'});
d.X = datetime(2024, 1, 3);
assert_isequal(d.DataIndex, 3);
close(f);
%=============================================================================
% a polar series reads Theta in degrees and R
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = polarplot(polaraxes(f), [0 pi / 2 pi], [1 2 3]);
d = datatip(h, 'DataIndex', 2);
assert_isequal(d.Content, {'Theta 90'; 'R 2'});
assert_isapprox([d.Theta, d.R], [90 2], 1e-12);
names = fieldnames(d);
assert_istrue(all(ismember({'Theta'; 'R'}, names)));
assert_isfalse(any(ismember({'X'; 'Y'}, names)));
d = datatip(h, pi, 3);
assert_isequal(d.DataIndex, 3);
close(f);
%=============================================================================
% a click on a point pins a data tip there, a click on the same point takes it away
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
set(ax, 'XLim', [0 10], 'YLim', [0 100]);
h = line('Parent', ax, 'XData', [0 5 10], 'YData', [0 50 100]);
drawnow();
nelson.graphics.internal.webDisplayList(f);
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
request = jsonencode(struct('action', 'pick', 'x', 200, 'y', 140));
response = jsondecode(nelson.graphics.internal.webFigureAction(handle, request));
assert_istrue(response.point.pinned);
assert_istrue(isfield(response, 'displayList'));
assert_isequal(numel(h.Children), 1);
assert_isequal(h.Children(1).DataIndex, 2);
assert_isequal(h.Children(1).Content, {'X 5'; 'Y 50'});
nelson.graphics.internal.webFigureAction(handle, request);
assert_isequal(numel(h.Children), 0);
close(f);
% the panel reads where the tips are, drags one along its chart and deletes another
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
set(ax, 'XLim', [0 10], 'YLim', [0 100]);
h = line('Parent', ax, 'XData', [0 5 10], 'YData', [0 50 100]);
d1 = datatip(h, 'DataIndex', 1);
d2 = datatip(h, 'DataIndex', 3);
drawnow();
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
tips = dl.rotatableAxes(1).dataTips;
assert_isequal(numel(tips), 2);
assert_isequal(tips{1}.handle, nelson.graphics.internal.webGraphicsHandle(d1, 'number'));
assert_isapprox([tips{1}.x, tips{1}.y], [0.1, 1 - 40 / 300], 1e-2);
assert_isapprox([tips{2}.x, tips{2}.y], [0.9, 0.2], 1e-2);
assert_isfalse(isfield(tips{1}, 'current'));
assert_istrue(tips{2}.current);
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
request = jsonencode(struct('action', 'movetip', 'tip', tips{1}.handle, 'x', 205, 'y', 135));
response = jsondecode(nelson.graphics.internal.webFigureAction(handle, request));
assert_isequal(d1.DataIndex, 2);
assert_isequal(d1.Content, {'X 5'; 'Y 50'});
moved = response.displayList.rotatableAxes(1).dataTips;
assert_istrue(moved{1}.current);
% an arrow key moves a tip to the next or the previous point of its chart, not past its ends
step = @(s) nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'steptip', 'tip', ...
  tips{1}.handle, 'step', s)));
step(1);
assert_isequal([d1.DataIndex, d1.X, d1.Y], [3, 10, 100]);
step(1);
assert_isequal(d1.DataIndex, 3);
step(-1);
step(-1);
assert_isequal([d1.DataIndex, d1.X, d1.Y], [1, 0, 0]);
step(-1);
assert_isequal(d1.DataIndex, 1);
step(1);
assert_isequal(d1.Content, {'X 5'; 'Y 50'});
request = jsonencode(struct('action', 'deletetip', 'tip', tips{2}.handle));
nelson.graphics.internal.webFigureAction(handle, request);
assert_isequal(numel(h.Children), 1);
assert_isfalse(isgraphics(d2));
request = jsonencode(struct('action', 'deletetip', 'tip', nelson.graphics.internal.webGraphicsHandle(h, 'number')));
assert_checkerror('nelson.graphics.internal.webFigureAction(handle, request)', ...
  'Object is not a data tip of this figure.');
% a pointer resting on a point shows what a tip there would read, without pinning it
hover = jsondecode(nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'hover', 'x', 200, ...
  'y', 140))));
assert_istrue(hover.hover.found);
assert_isequal(hover.hover.index, 2);
assert_isapprox(hover.hover.point(:)', [0.5, 1 - 140 / 300], 1e-9);
assert_isequal({hover.hover.rows.label}, {'X', 'Y'});
assert_isequal({hover.hover.rows.value}, {'5', '50'});
assert_isequal(hover.hover.fontName, 'Helvetica');
assert_isequal(hover.hover.fontSize, 10);
assert_isequal(numel(findall(f, 'Type', 'datatip')), 1);
hover = jsondecode(nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'hover', 'x', 10, ...
  'y', 290))));
assert_isfalse(hover.hover.found);
% a chart that handles its clicks shows no tip on hover
set(h, 'ButtonDownFcn', @(varargin) []);
hover = jsondecode(nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'hover', 'x', 200, ...
  'y', 140))));
assert_isfalse(hover.hover.found);
set(h, 'ButtonDownFcn', '');
% the menu of a tip takes every tip of the figure away, on every chart
h2 = line('Parent', ax, 'XData', 1:10, 'YData', 2:11);
d3 = datatip(h, 'DataIndex', 4);
d4 = datatip(h2, 'DataIndex', 6);
response = jsondecode(nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'deletealltips'))));
assert_isequal(numel(findall(f, 'Type', 'datatip')), 0);
assert_isfalse(isgraphics(d3));
assert_isfalse(isgraphics(d4));
assert_istrue(isfield(response, 'displayList'));
close(f);
% a click on an image pins a tip on the pixel under it
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
h = image(ax, magic(4));
set(ax, 'XLim', [0.5 4.5], 'YLim', [0.5 4.5]);
drawnow();
nelson.graphics.internal.webDisplayList(f);
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
request = jsonencode(struct('action', 'pick', 'x', 240, 'y', 150));
response = jsondecode(nelson.graphics.internal.webFigureAction(handle, request));
assert_istrue(response.point.pinned);
assert_isequal(numel(h.Children), 1);
assert_isequal(h.Children(1).DataIndex, 10);
assert_isequal(h.Children(1).Content, {'[X,Y] [3 2]'; 'Index 10'; '[R,G,B] [0.258824 0.184314 0.760784]'});
close(f);
%=============================================================================
% the default rows of each chart
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
cases = {@() histogram(ax, [1 2 2 3 3 3]), {'Value 2'; 'Bin edges [1.5 2.5]'}; ...
  @() errorbar(ax, [1 2 3], [3 5 2], [0.1 0.2 0.3]), {'X 2'; 'Y 5'; 'Y Delta [-0.2 0.2]'}; ...
  @() scatter3(ax, [1 2 3], [3 5 2], [7 8 9]), {'X 2'; 'Y 5'; 'Z 8'}; ...
  @() mesh(ax, magic(3)), {'X 1'; 'Y 2'; 'Z 3'}; ...
  @() patch(ax, [0 1 1], [0 0 1], 'r'), {'X 1'; 'Y 0'}; ...
  @() bubblechart(ax, [1 2 3], [3 5 2], [4 5 6]), {'X 2'; 'Y 5'; 'Size 5'}; ...
  @() stem(ax, [3 5 2]), {'X 2'; 'Y 5'}; ...
  @() area(ax, [3 5 2]), {'X 2'; 'Y 5'}};
for k = 1:size(cases, 1)
  cla(ax);
  h = cases{k, 1}();
  d = datatip(h, 'DataIndex', 2);
  assert_isequal(d.Content, cases{k, 2});
end
[~, h] = contour(ax, peaks(10));
d = datatip(h, 'DataIndex', 2);
assert_isequal(d.Content, {'X 1'; 'Y 2'; 'Level 0.000465291'});
rows = h.DataTipTemplate.DataTipRows;
assert_isequal({rows.Label}, {'X', 'Y', 'Level'});
close(f);
f = figure('Visible', 'off');
h = polarscatter(polaraxes(f), [0 1 2], [1 2 3]);
d = datatip(h, 'DataIndex', 2);
assert_isequal(d.Content, {'Theta 57.2958'; 'R 2'});
rows = h.DataTipTemplate.DataTipRows;
assert_isequal({rows.Value}, {'ThetaData', 'RData'});
close(f);
%=============================================================================
% rows given as functions of the data, and the currency formats
f = figure('Visible', 'off');
h = plot(1:5, (1:5) * 1000);
h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Sq', @(x) x.^2);
h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Sum', @(x, y) x + y, 'eur');
h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Cost', 1234567 * (1:5), 'jpy');
h.DataTipTemplate.DataTipRows(end + 1) = dataTipTextRow('Pay', 1234.5 * (1:5), 'gbp');
d = datatip(h, 'DataIndex', 3);
assert_isequal(d.Content, {'X 3'; 'Y 3000'; 'Sq 9'; ['Sum ', char(8364), '3,003.00']; ...
  ['Cost ', char(165), '3,703,701']; ['Pay ', char(163), '3,703.50']});
close(f);
%=============================================================================
% an image tip reads the pixel center, the index of an indexed pixel and its color
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = image(magic(4));
assert_isfalse(isprop(h, 'DataTipTemplate'));
d = datatip(h, 2.4, 2.6);
assert_isequal([d.X, d.Y, d.Z, d.DataIndex], [2, 3, 0, 7]);
assert_isequal(d.Content, {'[X,Y] [2 3]'; 'Index 7'; '[R,G,B] [0.25098 0.172549 0.72549]'});
d2 = datatip(h, 'DataIndex', 16);
assert_isequal([d2.X, d2.Y], [4, 4]);
assert_isequal(d2.Content{2}, 'Index 1');
h.CData(3, 2) = 99;
assert_isequal(d.Content{2}, 'Index 99');
d.X = 4;
d.Y = 2;
assert_isequal(d.DataIndex, 14);
assert_isequal(d.Content{1}, '[X,Y] [4 2]');
assert_checkerror('datatip(h, 3, 1, 1)', _('A data tip on a chart in two dimensions needs x and y coordinates.'));
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = image([10 20], [5 8], magic(4));
d = datatip(h, 'DataIndex', 7);
assert_isapprox([d.X, d.Y], [40 / 3, 7], 1e-12);
assert_isequal(d.Content{1}, '[X,Y] [13.3333 7]');
close(f);
% scaled, integer, logical and true color data
rgb = reshape(linspace(0, 1, 60), 4, 5, 3);
cases = {@() imagesc(magic(4)), {'[X,Y] [2 3]'; 'Index 7'; '[R,G,B] [0.105882 0.666667 0.870588]'};
  @() image(uint8(magic(4))), {'[X,Y] [2 3]'; 'Index 7'; '[R,G,B] [0.254902 0.176471 0.737255]'};
  @() image(1000 * magic(4)), {'[X,Y] [2 3]'; 'Index 7000'; '[R,G,B] [0.976471 0.980392 0.0784314]'};
  @() image(rgb(:, :, 1) > 0.3), {'[X,Y] [2 3]'; 'Index 0'; '[R,G,B] [0.239216 0.14902 0.658824]'};
  @() imagesc(magic(4) - 8.5), {'[X,Y] [2 3]'; 'Index -1.5'; '[R,G,B] [0.105882 0.666667 0.870588]'};
  @() image(rgb), {'[X,Y] [2 3]'; '[R,G,B] [0.101695 0.440678 0.779661]'};
  @() image(uint8(255 * rgb)), {'[X,Y] [2 3]'; '[R,G,B] [26 112 199]'}};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 560 420]);
  h = cases{k, 1}();
  d = datatip(h, 2, 3);
  assert_isequal(d.Content, cases{k, 2});
  close(f);
end
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = imagesc(magic(4) / 7);
colormap(gca, gray);
d = datatip(h, 2, 3);
assert_isequal(d.Content(2:3), {'Index 1'; '[R,G,B] [0.4 0.4 0.4]'});
close(f);
%=============================================================================
