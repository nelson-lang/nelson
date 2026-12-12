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
% A data tip on a large series follows its data: new values, a new length, a deleted
% series replaced by another one, and stays fast enough for interactive use.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
ax = axes(f);
n = 200000;
x = linspace(0, 100, n);
h = plot(ax, x, sin(x));
dt = datatip(h, x(5001), sin(x(5001)));
assert_isequal(dt.DataIndex, 5001);
assert_isapprox(dt.Y, sin(x(5001)), 1e-12);
%=============================================================================
h.YData = 2 * cos(x);
assert_isequal(dt.DataIndex, 5001);
assert_isapprox(dt.Y, 2 * cos(x(5001)), 1e-12);
%=============================================================================
dt.DataIndex = 9000;
assert_isapprox([dt.X, dt.Y], [x(9000), 2 * cos(x(9000))], 1e-12);
%=============================================================================
h.XData = 1:10;
h.YData = (1:10) .^ 2;
dt2 = datatip(h, 7, 49);
assert_isequal(dt2.DataIndex, 7);
assert_isequal([dt2.X, dt2.Y], [7 49]);
%=============================================================================
delete(h);
h = plot(ax, 1:5, [5 4 3 2 1]);
dt3 = datatip(h, 2, 4);
assert_isequal(dt3.DataIndex, 2);
assert_isequal([dt3.X, dt3.Y], [2 4]);
%=============================================================================
h = plot(ax, x, sin(x));
t0 = tic();
for k = 1:10
  d = datatip(h, x(k * 1000), sin(x(k * 1000)));
  delete(d);
end
assert_istrue(toc(t0) / 10 < 0.5);
delete(f);
%=============================================================================
