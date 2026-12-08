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
% isprop sees the hidden properties of a graphics object, which properties does
% not list; a property that does not apply to the object type, or that only Nelson
% uses, stays unseen.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
uf = uifigure('Visible', 'off');
p = uipanel(uf);
%=============================================================================
% hidden: seen by isprop, not listed
hidden = {f, 'ScrollableViewportLocation'; f, 'Toolbar'; uf, 'ScrollableViewportLocation'; ...
  p, 'ScrollableViewportLocation'; ax, 'ToolBar'; uitable(uf), 'DisplayColumnOrder'; ...
  text(ax, 0, 0, 'a'), 'PositionMode'; uitab(uitabgroup(uf)), 'ScrollableViewportLocation'};
for k = 1:size(hidden, 1)
  h = hidden{k, 1};
  name = hidden{k, 2};
  assert_istrue(isprop(h, name));
  assert_isfalse(any(strcmp(properties(h), name)));
end
% case does not matter
assert_istrue(isprop(f, 'scrollableviewportlocation'));
% hidden although the type leaves it out of its list
assert_istrue(isprop(ax, 'PositionMode'));
assert_istrue(isprop(patch(ax, [0 1 1], [0 0 1], 'r'), 'XDataMode'));
assert_istrue(isprop(line(ax, 1:2, 1:2), 'ZDataMode'));
assert_istrue(isprop(scatter(ax, 1:3, 1:3), 'XJitterWidthMode'));
assert_istrue(isprop(polaraxes(figure('Visible', 'off')), 'View'));
assert_isfalse(any(strcmp(properties(ax), 'PositionMode')));
%=============================================================================
% left out for this type: cartesian axes have no polar rulers, a cartesian line has
% no polar data, polar axes no cartesian limits
assert_isfalse(isprop(ax, 'RLim'));
assert_isfalse(isprop(ax, 'ThetaTick'));
assert_isfalse(isprop(line(ax, 1:2, 1:2), 'RData'));
pax = polaraxes(figure('Visible', 'off'));
assert_istrue(isprop(pax, 'RLim'));
assert_isfalse(isprop(pax, 'XLim'));
assert_isfalse(isprop(uitab(uitabgroup(uf)), 'Visible'));
%=============================================================================
% used only by Nelson
assert_isfalse(isprop(f, 'DrawLater'));
assert_isfalse(isprop(f, 'DevicePixelRatio'));
assert_isfalse(isprop(f, 'ScrollableViewportLocationMode'));
assert_isfalse(isprop(ax, 'PolarAxes'));
assert_isfalse(isprop(ax, 'YYAxis'));
assert_isfalse(isprop(uibutton(uf), 'Children'));
assert_isfalse(isprop(uitable(uf), 'Callback'));
assert_isfalse(isprop(groot(), 'FormatSpacing'));
%=============================================================================
% element-wise on an array
assert_isequal(isprop([f, uf], 'Toolbar'), [true, true]);
assert_isequal(isprop([f, ax], 'ScrollableViewportLocation'), [true, false]);
close all
delete(uf);
%=============================================================================
