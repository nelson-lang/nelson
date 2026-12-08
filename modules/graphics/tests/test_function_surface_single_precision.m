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
% function surfaces are sampled in double and store their vertices rounded to
% single precision; the class stays double
f = figure('Visible', 'off');
ax = axes(f);
s = fsurf(ax, @(x, y) 0.098 * x + 0 * y);
drawnow();
assert_isequal(class(s.ZData), 'double');
assert_isequal(max(s.ZData(:)), double(single(0.49)));
assert_isequal(s.YData(2), double(single(-5 + 10 / 34)));
assert_isequal(ax.ZLim, [-0.5 0.5]);
%=============================================================================
% the function sees the double grid: only the result is rounded
s = fsurf(ax, @(x, y) (x - double(single(x))) * 1e6 + 0 * y, [-5 5]);
drawnow();
assert_isequal(max(abs(s.ZData(:))), double(single(max(abs(s.ZData(:))))));
assert_istrue(max(abs(s.ZData(:))) > 0.1);
%=============================================================================
% a new range resamples with the same rounding
s = fsurf(ax, @(x, y) 0.098 * x + 0 * y);
s.XRange = [-4 4.1];
drawnow();
assert_isequal(s.XData, double(single(s.XData)));
assert_isequal(s.ZData, double(single(s.ZData)));
%=============================================================================
p = fsurf(ax, @(u, v) u, @(u, v) v, @(u, v) 0.098 * u + 0 * v);
drawnow();
assert_isequal(max(p.ZData(:)), double(single(0.49)));
assert_isequal(p.YData, double(single(p.YData)));
%=============================================================================
m = fmesh(ax, @(x, y) 0.098 * x + 0 * y);
drawnow();
assert_isequal(max(m.ZData(:)), double(single(0.49)));
assert_isequal(ax.ZLim, [-0.5 0.5]);
%=============================================================================
% curves keep full double precision
h = fplot(ax, @(x) 0.098 * x, [-5 5]);
drawnow();
assert_isequal(max(h.YData), 0.098 * 5);
close(f);
%=============================================================================
