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
% Data tips: the UpdateFcn, DisplayStyle and SnapToDataVertex of the data cursor
% mode, a tip outside the limits left out, the panel of the 'window' style, a
% box dragged to another corner of its point.
%=============================================================================
function test_datacursormode_options()
  checkUpdateFcn();
  checkModeOptions();
  checkModeSnap();
  checkPlacement();
  checkLabelDrag();
end
%=============================================================================
function checkUpdateFcn()
  f = figure('Visible', 'off');
  ax = axes(f);
  h = plot(ax, 1:5, (1:5) .^ 2);
  dcm = datacursormode(f);
  assert_isequal({dcm.SnapToDataVertex, dcm.DisplayStyle, dcm.UpdateFcn}, {'on', 'datatip', []});
  t = datatip(h, 3, 9);
  assert_isequal(t.Content, {'X 3'; 'Y 9'});
  % the function gets the tip and where it sits, and writes its text
  dcm.UpdateFcn = @(tip, event) {'Point', sprintf('X=%g', event.Position(1)), ...
    sprintf('#%d', event.DataIndex)};
  assert_isequal(t.Content, {'Point'; 'X=3'; '#3'});
  t2 = createDatatip(dcm, h);
  assert_isequal(t2.Content, {'Point'; 'X=1'; '#1'});
  % a character vector with a newline, and a cell with extra arguments
  dcm.UpdateFcn = {@(tip, event, prefix) sprintf('%s\n%g', prefix, event.Position(2)), 'Y'};
  assert_isequal(t.Content, {'Y'; '9'});
  % back to the rows of the tip
  dcm.UpdateFcn = [];
  assert_isequal(t.Content, {'X 3'; 'Y 9'});
  % a failing function leaves the rows, with a warning
  lastwarn('');
  dcm.UpdateFcn = @(tip, event) error('broken');
  assert_isequal(t.Content, {'X 3'; 'Y 9'});
  assert_istrue(startsWith(lastwarn(), 'The UpdateFcn of the data cursor mode failed'));
  close(f);
end
%=============================================================================
function checkModeOptions()
  f = figure('Visible', 'off');
  dcm = datacursormode(f);
  assert_checkerror('dcm.DisplayStyle = ''foo'';', 'DisplayStyle must be ''datatip'' or ''window''.', ...
    'Nelson:datacursormode:invalidDisplayStyle');
  assert_checkerror('dcm.SnapToDataVertex = ''maybe'';', 'SnapToDataVertex must be ''on'' or ''off''.');
  dcm.DisplayStyle = 'Window';
  assert_isequal(dcm.DisplayStyle, 'window');
  dcm.SnapToDataVertex = false;
  assert_isequal(dcm.SnapToDataVertex, 'off');
  % accepted as given, like the reference
  dcm.UpdateFcn = 5;
  assert_isequal(dcm.UpdateFcn, 5);
  close(f);
end
%=============================================================================
function checkModeSnap()
  % in the data cursor mode, a click between two points snaps to one of them, or
  % with SnapToDataVertex 'off' stays between them
  [f, h] = tipFigure();
  handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  dcm = datacursormode(f);
  dcm.Enable = 'on';
  dcm.SnapToDataVertex = 'off';
  nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'pick', 'x', 120, 'y', 90)));
  tip = h.Children(1);
  assert_isequal(char(tip.SnapToDataVertex), 'off');
  assert_isapprox([tip.X, tip.Y], [2.5 25], 1e-6);
  delete(tip);
  dcm.SnapToDataVertex = 'on';
  nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'pick', 'x', 120, 'y', 90)));
  tip = h.Children(1);
  assert_isequal(tip.InterpolationFactor, 0);
  assert_istrue(any(abs(tip.X - [0 5]) < 1e-12));
  close(f);
end
%=============================================================================
function checkPlacement()
  [f, h] = tipFigure();
  t1 = datatip(h, 'DataIndex', 2);
  t2 = datatip(h, 'DataIndex', 2);
  tips = readTips(f);
  assert_isequal(numel(tips), 2);
  % like the reference, two tips on one point keep the same corner
  assert_isequal({t1.Location, t2.Location}, {'northeast', 'northeast'});
  assert_isapprox(tips{1}.box, tips{2}.box, 1e-12);
  % a point outside the limits leaves its tip out
  ax = ancestor(h, 'axes');
  ax.XLim = [6 10];
  assert_isequal(numel(readTips(f)), 0);
  ax.XLim = [0 10];
  % DisplayStyle 'window': the tips of scripts are hidden, a panel in the lower right
  % corner asks for a click, over the axes
  dcm = datacursormode(f);
  dcm.DisplayStyle = 'window';
  assert_isequal(numel(readTips(f)), 0);
  list = nelson.graphics.internal.webDisplayList(f);
  assert_istrue(contains(list, 'Mouse Click on Plotted Data...'));
  assert_istrue(contains(list, '"kind":"topLayer"'));
  % a tip of the mode shows its point, and the panel reads it under its chart type
  dcm.UpdateFcn = @(tip, event) sprintf('X=%g', event.Position(1));
  t3 = createDatatip(dcm, h);
  tips = readTips(f);
  assert_isequal(numel(tips), 1);
  assert_isequal(tips{1}.handle, nelson.graphics.internal.webGraphicsHandle(t3, 'number'));
  assert_isfalse(isfield(tips{1}, 'box'));
  list = nelson.graphics.internal.webDisplayList(f);
  assert_istrue(contains(list, 'Type: Line'));
  assert_istrue(contains(list, '"text":"X=0"'));
  assert_isfalse(contains(list, 'Mouse Click on Plotted Data...'));
  % the panel belongs to the window: getframe shows it, an export leaves it out
  frame = getframe(f);
  corner = double(frame.cdata(end - 66:end - 2, end - 210:end - 4, :));
  % The panel border shade varies with the browser renderer and color profile.
  % Its mid-gray pixels still distinguish it from the light figure background.
  panelPixels = all(corner > 80 & corner < 190, 3);
  assert_istrue(nnz(panelPixels) > 200);
  filename = [tempname(), '.svg'];
  exportgraphics(f, filename);
  assert_isfalse(contains(fileread(filename), 'Type: Line'));
  delete(filename);
  filename = [tempname(), '.svg'];
  saveas(f, filename);
  assert_isfalse(contains(fileread(filename), 'Type: Line'));
  delete(filename);
  % one cursor: a new tip of the mode takes the place of the former one
  t4 = createDatatip(dcm, h);
  assert_isfalse(isvalid(t3));
  assert_istrue(isvalid(t4));
  assert_isequal(char(t4.ModeTip_Hidden), 'on');
  % without UpdateFcn, the panel writes each row as plain text, label and value joined
  dcm.UpdateFcn = [];
  createDatatip(dcm, h);
  list = nelson.graphics.internal.webDisplayList(f);
  assert_istrue(contains(list, '"text":"X: 0"'));
  assert_istrue(contains(list, '"text":"Y: 0"'));
  assert_isequal(char(t1.ModeTip_Hidden), 'off');
  % back to boxes beside the points
  dcm.DisplayStyle = 'datatip';
  assert_isequal(nnz(cellfun(@(t) isfield(t, 'box'), readTips(f))), 3);
  close(f);
end
%=============================================================================
function checkLabelDrag()
  % a drag of the box puts it at another corner, an undo step
  [f, h] = tipFigure();
  handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
  tip = datatip(h, 'DataIndex', 2);
  number = nelson.graphics.internal.webGraphicsHandle(tip, 'number');
  nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'tiplocation', 'tip', number, ...
    'location', 'southwest')));
  assert_isequal(h.Children(1).Location, 'southwest');
  assert_isequal(h.Children(1).LocationMode, 'manual');
  nelson.graphics.internal.webFigureAction(handle, jsonencode(struct('action', 'undo')));
  assert_isequal(h.Children(1).Location, 'northeast');
  close(f);
end
%=============================================================================
function [f, h] = tipFigure()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  h = line('Parent', ax, 'XData', [0 5 10], 'YData', [0 50 100]);
  drawnow();
  nelson.graphics.internal.webDisplayList(f);
end
%=============================================================================
function tips = readTips(f)
  dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
  axesList = dl.rotatableAxes;
  if iscell(axesList)
    axesList = axesList{1};
  end
  tips = {};
  if isfield(axesList, 'dataTips')
    tips = axesList.dataTips;
    if isstruct(tips)
      tips = num2cell(tips);
    end
  end
end
%=============================================================================
