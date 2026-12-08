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
% the horizontal ('_') and vertical ('|') line markers.
%=============================================================================
f = figure('Visible', 'off');
ax = axes(f);
l = plot(ax, 1:3, '-');
for m = {'_', '|'}
  l.Marker = m{1};
  assert_isequal(l.Marker, m{1});
  drawnow();
end
s = scatter(ax, 1:3, 1:3, 'Marker', '_');
assert_isequal(s.Marker, '_');
s.Marker = '|';
assert_isequal(s.Marker, '|');
p = patch(ax, [0 1 1], [0 0 1], 'r', 'Marker', '|');
assert_isequal(p.Marker, '|');
st = stairs(ax, 1:3, 'Marker', '_');
assert_isequal(st.Marker, '_');
e = errorbar(ax, 1:3, 1:3, [1 1 1], 'Marker', '|');
assert_isequal(e.Marker, '|');
drawnow();
cla(ax);
b = boxchart(ax, [1 2 3 4 10]');
b.MarkerStyle = '_';
assert_isequal(b.MarkerStyle, '_');
drawnow();
delete(f);
%=============================================================================
% a line marker is drawn: the frame differs from the same line without markers
f = figure('Visible', 'off', 'Position', [100 100 300 200]);
ax = axes(f, 'Visible', 'off', 'Position', [0 0 1 1]);
l = line(ax, [0.2 0.5 0.8], [0.5 0.5 0.5], 'LineStyle', 'none', 'Marker', 'none', 'MarkerSize', 20);
xlim(ax, [0 1]); ylim(ax, [0 1]);
plain = getframe(f);
l.Marker = '|';
vertical = getframe(f);
l.Marker = '_';
horizontal = getframe(f);
assert_isfalse(isequal(plain.cdata, vertical.cdata));
assert_isfalse(isequal(plain.cdata, horizontal.cdata));
assert_isfalse(isequal(vertical.cdata, horizontal.cdata));
delete(f);
%=============================================================================
