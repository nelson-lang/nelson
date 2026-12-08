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
% contour FaceColor / EdgeColor / LineColor and fcontour LineColor take 'auto',
% drawn as 'flat' (same frame as in the reference); surface EdgeAlpha takes
% 'texturemap'.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 300 300]);
ax = axes(f);
[~, h] = contour(ax, peaks(20));
assert_isequal(h.FaceColor, 'none');
assert_isequal(h.EdgeColor, 'flat');
h.EdgeColor = 'auto';
assert_isequal(h.EdgeColor, 'auto');
autoEdge = getframe(f);
h.EdgeColor = 'flat';
flatEdge = getframe(f);
assert_isequal(autoEdge.cdata, flatEdge.cdata);
h.LineColor = 'auto';
assert_isequal(h.LineColor, 'auto');
h.FaceColor = 'auto';
assert_isequal(h.FaceColor, 'auto');
autoFace = getframe(f);
h.FaceColor = 'flat';
flatFace = getframe(f);
h.FaceColor = 'none';
noFace = getframe(f);
assert_isequal(autoFace.cdata, flatFace.cdata);
assert_isfalse(isequal(autoFace.cdata, noFace.cdata));
%=============================================================================
cla(ax);
fc = fcontour(ax, @(x, y) x .^ 2 + y .^ 2);
assert_isequal(fc.LineColor, 'flat');
fc.LineColor = 'auto';
assert_isequal(fc.LineColor, 'auto');
autoLine = getframe(f);
fc.LineColor = 'flat';
flatLine = getframe(f);
assert_isequal(autoLine.cdata, flatLine.cdata);
%=============================================================================
cla(ax);
s = surf(ax, peaks(10));
s.EdgeAlpha = 'texturemap';
assert_isequal(s.EdgeAlpha, 'texturemap');
drawnow();
% other objects keep their own EdgeAlpha values
p = patch(ax, [0 1 1], [0 0 1], 'r');
assert_istrue(setFails(p, 'EdgeAlpha', 'texturemap'));
delete(f);
%=============================================================================
function failed = setFails(h, name, value)
  failed = false;
  try
    set(h, name, value);
  catch
    failed = true;
  end
end
%=============================================================================
