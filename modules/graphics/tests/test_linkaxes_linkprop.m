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
% linkaxes keeps limits equal from the union of the axes; linkprop keeps any
% properties equal from the first target, while the link lives and is enabled.
%=============================================================================
function test_linkaxes_linkprop()
  f = figure('Visible', 'off');
  checkLinkaxes(f);
  checkLinkaxesOptions(f);
  checkLinkprop(f);
  checkLinkpropTargets(f);
  checkPageNavigation(f);
  checkPageLinkedList(f);
  close(f);
end
%=============================================================================
function checkPageLinkedList(f)
  % the display list names the axes a pan or a zoom of an axes moves in the page
  clf(f);
  a1 = subplot(1, 3, 1, 'Parent', f);
  a2 = subplot(1, 3, 2, 'Parent', f);
  a3 = subplot(1, 3, 3, 'Parent', f);
  h = @(ax) nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  assert_isfalse(isfield(linkedEntry(f, h(a1)), 'linked'));
  linkaxes([a1 a2], 'x');
  hlink = linkprop([a1 a3], {'YLim', 'XLim', 'Color'});
  entry = linkedEntry(f, h(a1));
  assert_isequal(numel(entry.linked), 2);
  assert_isequal(entry.linked(1).handle, h(a2));
  assert_isequal(entry.linked(1).dimensions, 'x');
  assert_isequal(entry.linked(2).handle, h(a3));
  assert_isequal(entry.linked(2).dimensions, 'xy');
  entry = linkedEntry(f, h(a2));
  assert_isequal(entry.linked.handle, h(a1));
  % a disabled link moves nothing
  hlink.Enabled = 'off';
  entry = linkedEntry(f, h(a3));
  assert_isfalse(isfield(entry, 'linked'));
  linkaxes([a1 a2], 'off');
  entry = linkedEntry(f, h(a1));
  assert_isfalse(isfield(entry, 'linked'));
end
%=============================================================================
function entry = linkedEntry(f, handle)
  list = jsondecode(nelson.graphics.internal.webDisplayList(f));
  axesList = list.rotatableAxes;
  if ~iscell(axesList)
    axesList = num2cell(axesList);
  end
  entry = [];
  for k = 1:numel(axesList)
    if axesList{k}.handle == handle
      entry = axesList{k};
    end
  end
end
%=============================================================================
function checkLinkaxes(f)
  clf(f);
  a1 = subplot(1, 3, 1, 'Parent', f);
  plot(a1, 1:10);
  a2 = subplot(1, 3, 2, 'Parent', f);
  plot(a2, (1:10) * 2 + 5);
  linkaxes([a1 a2]);
  assert_isequal(a1.XLim, [0 10]);
  assert_isequal(a1.YLim, [1 26]);
  assert_isequal(a2.YLim, [1 26]);
  assert_isequal(a1.ZLim, [-1 1]);
  assert_isequal({a1.XLimMode, a1.YLimMode, a1.ZLimMode, a2.XLimMode}, ...
    {'manual', 'manual', 'manual', 'manual'});
  a1.XLim = [2 4];
  assert_isequal(a2.XLim, [2 4]);
  a2.YLim = [0 3];
  assert_isequal(a1.YLim, [0 3]);
  zoom(a1, 2);
  assert_isequal(a2.XLim, [2.5 3.5]);
  assert_isequal(a2.YLim, [0.75 2.25]);
  set(a1, 'XLim', [1 9]);
  assert_isequal(a2.XLim, [1 9]);
  linkaxes([a1 a2], 'off');
  a1.XLim = [0 1];
  assert_isequal(a2.XLim, [1 9]);
end
%=============================================================================
function checkLinkaxesOptions(f)
  clf(f);
  a1 = subplot(1, 3, 1, 'Parent', f);
  plot(a1, 1:10);
  a2 = subplot(1, 3, 2, 'Parent', f);
  plot(a2, (1:10) * 2 + 5);
  a3 = subplot(1, 3, 3, 'Parent', f);
  plot(a3, -3:2);
  linkaxes([a1 a2 a3], 'y');
  assert_isequal(a1.YLim, [-3 26]);
  assert_isequal(a3.YLim, [-3 26]);
  assert_isequal(a1.XLimMode, 'auto');
  assert_isequal(a1.YLimMode, 'manual');
  % a new link takes the axes out of their former one
  linkaxes([a1 a3], 'x');
  a2.YLim = [1 2];
  assert_isequal(a1.YLim, [-3 26]);
  a1.XLim = [3 5];
  assert_isequal(a3.XLim, [3 5]);
  assert_isfalse(isequal(a2.XLim, [3 5]));
  % a deleted target is left out
  delete(a3);
  a1.XLim = [4 6];
  assert_isequal(a1.XLim, [4 6]);
  % options, in any case; one axes links nothing
  linkaxes([a1 a2], 'XY');
  a1.YLim = [5 6];
  assert_isequal(a2.YLim, [5 6]);
  linkaxes(a1);
  assert_checkerror('linkaxes([a1 a2], ''q'')', ...
    'Second argument must be ''x'', ''y'', ''z'', a combination of them, or ''off''.', ...
    'Nelson:linkaxes:invalidOption');
  assert_checkerror('linkaxes([a1 a2], ''xx'')', ...
    'Second argument must be ''x'', ''y'', ''z'', a combination of them, or ''off''.', ...
    'Nelson:linkaxes:invalidOption');
  assert_checkerror('linkaxes(5)', 'There must be at least one valid axes.', ...
    'Nelson:linkaxes:invalidAxes');
  assert_checkerror('x = linkaxes([a1 a2]);', _('Too many output arguments.'));
end
%=============================================================================
function checkLinkprop(f)
  clf(f);
  b1 = subplot(1, 2, 1, 'Parent', f);
  surf(b1, peaks(5));
  b2 = subplot(1, 2, 2, 'Parent', f);
  surf(b2, peaks(5));
  view(b1, 30, 40);
  view(b2, -10, 10);
  lp = linkprop([b1 b2], {'view', 'CameraPosition'});
  assert_isequal(class(lp), 'LinkPropObject');
  assert_isequal(lp.PropertyNames, {'View', 'CameraPosition'});
  assert_isequal(lp.Enabled, 'on');
  assert_isequal(size(lp.Targets), [1 2]);
  % the first target wins
  assert_isapprox(b2.View, [30 40], 1e-10);
  b2.View = [50 20];
  assert_isapprox(b1.View, [50 20], 1e-10);
  view(b1, 0, 90);
  assert_isapprox(b2.View, [0 90], 1e-10);
  lp.Enabled = 'off';
  b1.View = [10 10];
  assert_isapprox(b2.View, [0 90], 1e-10);
  lp.Enabled = 'on';
  assert_isapprox(b2.View, [10 10], 1e-10);
  r = evalc('disp(lp)');
  expected = sprintf(['  LinkPropObject with properties:\n\n          Enabled: ''on''\n', ...
    '    PropertyNames: {''View''  ''CameraPosition''}\n          Targets: [1%s2 Axes]\n\n'], char(215));
  assert_isequal(r, expected);
  % the link ends with its object
  clear lp
  b1.View = [44 44];
  assert_isapprox(b2.View, [10 10], 1e-10);
  lp = linkprop([b1 b2], 'XLim');
  assert_isequal(lp.PropertyNames, {'XLim'});
  lastwarn('');
  lp2 = linkprop([b1 b2], 'Foo');
  assert_isequal(lastwarn(), '''Foo'' is not a property of the targets.');
  assert_isequal(size(lp2.PropertyNames), [1 0]);
  assert_checkerror('linkprop(5, ''XLim'')', 'Targets must be valid graphics objects.', ...
    'Nelson:linkprop:invalidTargets');
  l1 = line(b1, 1:3, 1:3);
  l2 = line(b2, 1:3, 1:3, 'Color', 'k');
  hlink = linkprop([l1 l2], 'Color');
  assert_isequal(hlink.PropertyNames, {'Color'});
  assert_isequal(l2.Color, l1.Color);
end
%=============================================================================
function checkLinkpropTargets(f)
  clf(f);
  b1 = subplot(1, 2, 1, 'Parent', f);
  surf(b1, peaks(5));
  b2 = subplot(1, 2, 2, 'Parent', f);
  surf(b2, peaks(5));
  view(b1, 20, 20);
  lp = linkprop([b1 b2], {'View', 'CameraPosition'});
  b3 = axes(f, 'Position', [0.4 0.4 0.2 0.2]);
  surf(b3, peaks(3));
  view(b3, 5, 5);
  addtarget(lp, b3);
  assert_isapprox(b3.View, [20 20], 1e-10);
  addprop(lp, 'Color');
  b1.Color = 'r';
  assert_isequal(b3.Color, [1 0 0]);
  removeprop(lp, 'color');
  b1.Color = 'g';
  assert_isequal(b3.Color, [1 0 0]);
  removetarget(lp, b3);
  b1.View = [33 33];
  assert_isapprox(b3.View, [20 20], 1e-10);
  assert_isapprox(b2.View, [33 33], 1e-10);
  assert_isequal(size(lp.Targets), [1 2]);
  % a deleted target leaves the link
  delete(b2);
  assert_isequal(size(lp.Targets), [1 1]);
end
%=============================================================================
function checkPageNavigation(f)
  % a pan or a zoom made in the page moves the linked axes too
  clf(f);
  a1 = subplot(1, 2, 1, 'Parent', f);
  plot(a1, 0:10, 0:10);
  a2 = subplot(1, 2, 2, 'Parent', f);
  plot(a2, 0:10, 0:10);
  linkaxes([a1 a2], 'x');
  act(f, a1, struct('action', 'pan', 'dxFrac', 0.1, 'dyFrac', 0));
  assert_isequal(a2.XLim, a1.XLim);
  assert_isfalse(isequal(a1.XLim, [0 10]));
  act(f, a2, struct('action', 'zoom', 'factor', 2));
  assert_isequal(a1.XLim, a2.XLim);
  assert_isapprox(diff(a1.XLim), 5, 1e-12);
  % a rotation dragged in the page turns the linked axes
  clf(f);
  b1 = subplot(1, 2, 1, 'Parent', f);
  surf(b1, peaks(5));
  b2 = subplot(1, 2, 2, 'Parent', f);
  surf(b2, peaks(5));
  hlink = linkprop([b1 b2], 'View');
  nelson.graphics.internal.webDisplayList(f, b1, 40, 25, false);
  assert_isapprox(b2.View, [40 25], 1e-10);
  assert_isequal(hlink.Enabled, 'on');
end
%=============================================================================
function act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
