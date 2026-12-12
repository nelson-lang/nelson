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
% The interactions of an axes: the objects that build ax.Interactions, the
% checks of the property, its default set and InteractionsMode, what the page
% reads and what the engine does with the Dimensions of each gesture.
%=============================================================================
function test_axes_interactions()
  checkObjects();
  checkDisplay();
  f = figure('Visible', 'off');
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  checkProperty(f, ax);
  checkPage(f, ax);
  checkEngine(f, ax);
  close(f);
  checkSnapToDataVertex();
  checkRulerPan();
end
%=============================================================================
function checkObjects()
  % objects
  p = panInteraction();
  assert_isequal(p.Dimensions, "xyz");
  assert_istrue(isstring(p.Dimensions));
  assert_isequal(panInteraction('Dimensions', 'x').Dimensions, "x");
  assert_isequal(panInteraction('dimensions', "yz").Dimensions, "yz");
  assert_isequal(zoomInteraction('Dim', 'y').Dimensions, "y");
  assert_isequal(regionZoomInteraction('Dimensions', 'xz').Dimensions, "xz");
  assert_isequal(rulerPanInteraction('Dimensions', 'z').Dimensions, "z");
  assert_isequal(char(dataTipInteraction().SnapToDataVertex), 'on');
  assert_isequal(char(dataTipInteraction('SnapToDataVertex', 'off').SnapToDataVertex), 'off');
  assert_isequal(char(dataTipInteraction('SnapToDataVertex', false).SnapToDataVertex), 'off');
  q = p;
  q.Dimensions = 'xy';
  assert_isequal(q.Dimensions, "xy");
  assert_isequal(p.Dimensions, "xyz");
  assert_istrue(isequal(panInteraction, panInteraction));
  assert_isfalse(isequal(panInteraction, zoomInteraction));
  assert_checkerror('panInteraction(''Dimensions'', ''XY'')', ...
    'Dimensions must be ''x'', ''y'', ''z'', ''xy'', ''yz'', ''xz'' or ''xyz''.', ...
    'Nelson:graphics:interaction:invalidDimensions');
  assert_checkerror('panInteraction(''Dimensions'', ''yx'')', ...
    'Dimensions must be ''x'', ''y'', ''z'', ''xy'', ''yz'', ''xz'' or ''xyz''.');
  assert_checkerror('panInteraction(''Foo'', 1)', ...
    '''Foo'' is not an option of this interaction.', 'Nelson:graphics:interaction:unknownOption');
  assert_checkerror('panInteraction(''x'')', 'Each option needs a value.', ...
    'Nelson:graphics:interaction:missingValue');
  noDimensions = 'r = rotateInteraction(); r.Dimensions = ''x'';';
  assert_checkerror(noDimensions, 'This interaction has no Dimensions property.', ...
    'Nelson:graphics:interaction:noDimensions');
  assert_checkerror('p.SnapToDataVertex = ''off'';', ...
    'This interaction has no SnapToDataVertex property.', 'Nelson:graphics:interaction:noSnap');
  assert_checkerror('dataTipInteraction(''SnapToDataVertex'', ''maybe'')', ...
    'SnapToDataVertex must be ''on'' or ''off''.');
  % an array mixes kinds and keeps each one
  a = [panInteraction zoomInteraction('Dimensions', 'x') rotateInteraction editInteraction];
  assert_isequal(size(a), [1 4]);
  assert_isequal(a(2).Dimensions, "x");
end
%=============================================================================
function checkDisplay()
  % display
  assert_isequal(evalc('disp(panInteraction)'), ...
    sprintf('  PanInteraction with properties:\n\n    Dimensions: "xyz"\n\n'));
  assert_isequal(evalc('disp(dataTipInteraction)'), ...
    sprintf('  DataTipInteraction with properties:\n\n    SnapToDataVertex: on\n\n'));
  assert_isequal(evalc('disp(rotateInteraction)'), ...
    sprintf('  RotateInteraction with no properties.\n\n'));
  assert_isequal(evalc('disp([panInteraction regionZoomInteraction])'), ...
    sprintf('  1x2 interaction array: PanInteraction, RegionZoomInteraction\n\n'));
  e = editInteraction;
  assert_isequal(evalc('e'), sprintf('e =\n\n  EditInteraction with no properties.\n\n'));
end
%=============================================================================
function checkProperty(f, ax)
  % the property, its default set and InteractionsMode
  I = ax.Interactions;
  assert_istrue(isa(I, 'AxesInteraction'));
  assert_istrue(isscalar(I));
  assert_isequal(evalc('disp(I)'), sprintf('  Default interactions of the axes\n\n'));
  assert_isequal(ax.InteractionsMode, 'auto');
  assert_isfalse(isfield(axesEntry(f, ax), 'drag'));
  ax.Interactions = [panInteraction('Dimensions', 'x') zoomInteraction('Dimensions', 'y') ...
    dataTipInteraction];
  assert_isequal(ax.InteractionsMode, 'manual');
  assert_isequal(size(ax.Interactions), [1 3]);
  assert_isequal(ax.Interactions(1).Dimensions, "x");
  % the value is a copy
  I = ax.Interactions;
  I(1).Dimensions = 'y';
  assert_isequal(ax.Interactions(1).Dimensions, "x");
  % a column and a scalar are kept as given
  ax.Interactions = [panInteraction; zoomInteraction];
  assert_isequal(size(ax.Interactions), [2 1]);
  set(ax, 'Interactions', rotateInteraction);
  assert_istrue(isscalar(get(ax, 'Interactions')));
  msg = 'Value must be an array of interaction objects.';
  assert_checkerror('ax.Interactions = 5;', msg, 'Nelson:graphics:invalidInteractions');
  assert_checkerror('ax.Interactions = {panInteraction};', msg);
  assert_checkerror('ax.Interactions = gobjects(0);', msg);
  assert_checkerror('ax.Interactions = [panInteraction panInteraction];', ...
    'Interactions must not repeat.', 'Nelson:graphics:duplicateInteractions');
  ax.Interactions = zeros(1, 0);
  assert_isequal(size(ax.Interactions), [1 0]);
  assert_isfalse(axesEntry(f, ax).interactive);
  ax.Interactions = [];
  assert_isfalse(axesEntry(f, ax).interactive);
  % back to the defaults
  ax.InteractionsMode = 'auto';
  assert_istrue(isscalar(ax.Interactions));
  assert_isfalse(isfield(axesEntry(f, ax), 'interactive'));
  % the default object given back keeps the defaults
  ax.Interactions = ax.Interactions;
  assert_isfalse(isfield(axesEntry(f, ax), 'drag'));
  assert_isfalse(isfield(axesEntry(f, ax), 'interactive'));
  % enable and disable leave the set as it is
  ax.Interactions = [zoomInteraction regionZoomInteraction];
  disableDefaultInteractivity(ax);
  assert_isequal(size(ax.Interactions), [1 2]);
  assert_isfalse(axesEntry(f, ax).interactive);
  enableDefaultInteractivity(ax);
  assert_isequal(size(ax.Interactions), [1 2]);
  assert_isfalse(isfield(axesEntry(f, ax), 'interactive'));
end
%=============================================================================
function checkPage(f, ax)
  % what the page reads
  entry = axesEntry(f, ax);
  assert_isequal(entry.drag, 'regionzoom');
  assert_isfalse(entry.pan);
  assert_isfalse(entry.rotate);
  assert_isfalse(entry.datatips);
  assert_isfalse(isfield(entry, 'wheelZoom'));
  ax.Interactions = [dataTipInteraction rotateInteraction];
  entry = axesEntry(f, ax);
  assert_isequal(entry.drag, 'rotate');
  assert_isfalse(entry.wheelZoom);
  ax.Interactions = [zoomInteraction dataTipInteraction];
  assert_isequal(axesEntry(f, ax).drag, 'none');
  ax.Interactions = [rulerPanInteraction('Dimensions', 'x') editInteraction panInteraction];
  entry = axesEntry(f, ax);
  assert_isequal(entry.rulerPan, 'x');
  assert_istrue(entry.edit);
  assert_isequal(entry.drag, 'pan');
  ax.Interactions = [panInteraction('Dimensions', 'x') zoomInteraction('Dimensions', 'y') ...
    regionZoomInteraction('Dimensions', 'x')];
  navigation = axesEntry(f, ax).navigation;
  assert_isequal(navigation.panDimensions, 'x');
  assert_isequal(navigation.zoomDimensions, 'y');
  assert_isequal(navigation.regionDimensions, 'x');
  % a mode does what it does whatever the interactions
  pan(f, 'on');
  assert_isfalse(isfield(axesEntry(f, ax).navigation, 'panDimensions'));
  pan(f, 'off');
  % a 3-D axes drags to rotate first
  ax3 = axes(figure('Visible', 'off'));
  surf(ax3, peaks(5));
  ax3.Interactions = [panInteraction rotateInteraction];
  assert_isequal(axesEntry(ancestor(ax3, 'figure'), ax3).drag, 'rotate');
  close(ancestor(ax3, 'figure'));
end
%=============================================================================
function checkEngine(f, ax)
  % the engine: each gesture outside the modes keeps to its Dimensions
  ax.XLim = [0 10];
  ax.YLim = [0 10];
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', 0.1));
  assert_isequal(ax.XLim, [-1 9]);
  assert_isequal(ax.YLim, [0 10]);
  act(f, ax, struct('action', 'zoom', 'factor', 2));
  assert_isequal(ax.XLim, [-1 9]);
  assert_isequal(ax.YLim, [2.5 7.5]);
  act(f, ax, struct('action', 'zoom', 'regionXFrac', [0 0.5], 'regionYFrac', [0 0.5]));
  assert_isequal(ax.XLim, [-1 4]);
  assert_isequal(ax.YLim, [2.5 7.5]);
  % in pan mode both directions move
  pan(f, 'on');
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.2, 'dyFrac', 0.2));
  assert_isequal(ax.XLim, [-2 3]);
  assert_isequal(ax.YLim, [3.5 8.5]);
  pan(f, 'off');
end
%=============================================================================
function checkSnapToDataVertex()
  % SnapToDataVertex 'off' places the tip of a line on its segments
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes('Parent', f, 'Position', [0.1 40 / 300 0.8 200 / 300]);
  set(ax, 'XLim', [0 10], 'YLim', [0 100]);
  line(ax, [0 10], [0 100]);
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 136, 100));
  assert_isequal(point.position(:)', [0 0 0]);
  ax.Interactions = dataTipInteraction('SnapToDataVertex', 'off');
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 136, 100));
  assert_isapprox(point.position(:)', [3 30 0], 1e-9);
  ax.Interactions = dataTipInteraction;
  point = jsondecode(nelson.graphics.internal.webFigurePick(f, 136, 100));
  assert_isequal(point.position(:)', [0 0 0]);
  close(f);
end
%=============================================================================
function checkRulerPan()
  % a drag of the x or y ruler of a 2-D axes pans that dimension alone
  f = figure('Visible', 'off');
  ax = axes(f);
  plot(ax, 0:10, 0:10);
  entry = axesEntry(f, ax);
  assert_isequal(entry.rulerPan, 'xy');
  assert_isequal(entry.rulers.x, 'bottom');
  assert_isequal(entry.rulers.y, 'left');
  ax.XAxisLocation = 'top';
  ax.YAxisLocation = 'right';
  entry = axesEntry(f, ax);
  assert_isequal(entry.rulers.x, 'top');
  assert_isequal(entry.rulers.y, 'right');
  ax.YAxisLocation = 'origin';
  assert_isequal(axesEntry(f, ax).rulerPan, 'x');
  ax.YAxisLocation = 'left';
  ax.Interactions = [panInteraction zoomInteraction];
  assert_isfalse(isfield(axesEntry(f, ax), 'rulerPan'));
  ax.Interactions = rulerPanInteraction('Dimensions', 'y');
  assert_isequal(axesEntry(f, ax).rulerPan, 'y');
  ax.InteractionsMode = 'auto';
  options = ax.InteractionOptions;
  options.PanSupported = 'off';
  ax.InteractionOptions = options;
  assert_isfalse(isfield(axesEntry(f, ax), 'rulerPan'));
  options.PanSupported = 'on';
  ax.InteractionOptions = options;
  % the request of a ruler drag moves its dimension alone
  ax.XLim = [0 10];
  ax.YLim = [0 10];
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', 0.1, 'ruler', 'y'));
  assert_isequal(ax.XLim, [0 10]);
  assert_isequal(ax.YLim, [1 11]);
  act(f, ax, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', 0, 'ruler', 'x'));
  assert_isequal(ax.XLim, [-1 9]);
  assert_isequal(ax.YLim, [1 11]);
  % no ruler drag in 3-D nor in a polar axes
  surf(ax, peaks(5));
  assert_isfalse(isfield(axesEntry(f, ax), 'rulerPan'));
  clf(f);
  pax = polaraxes(f);
  polarplot(pax, 1:3);
  assert_isfalse(isfield(axesEntry(f, pax), 'rulerPan'));
  close(f);
end
%=============================================================================
function act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
function entry = axesEntry(f, ax)
  frame = jsondecode(nelson.graphics.internal.webDisplayList(f));
  entry = [];
  axesList = frame.rotatableAxes;
  if ~iscell(axesList)
    axesList = num2cell(axesList);
  end
  for k = 1:numel(axesList)
    if axesList{k}.handle == nelson.graphics.internal.webGraphicsHandle(ax, 'number')
      entry = axesList{k};
    end
  end
end
%=============================================================================
