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
% Each slice is the center, then its arc in even steps of at most 3.6 degrees, counterclockwise
% from the top (reference values).
f = figure('Visible', 'off');
p = pie([1 2 4]);
assert_isequal(numel(p(1).XData), 18);
assert_isequal(numel(p(3).XData), 32);
assert_isequal(numel(p(5).XData), 61);
theta = linspace(pi / 2, pi / 2 + 2 * pi / 7, 16);
assert_isapprox(p(1).XData(:)', [0, cos(theta), 0], 1e-14);
assert_isapprox(p(1).YData(:)', [0, sin(theta), 0], 1e-14);
assert_isapprox(p(1).XData(5), -0.1785568947986366, 1e-14);
assert_isapprox(p(1).YData(5), 0.98392958859862967, 1e-14);
close(f);
%=============================================================================
% The slices start at the cosine of a quarter turn, as in the reference: a data tip on the
% top of the first slice reads that residue.
f = figure('Visible', 'off');
p = pie([1 1 2]);
assert_isequal(p(1).XData(2), cos(pi / 2));
assert_isequal(p(3).YData(2), sin(pi));
assert_isequal(numel(p(1).XData), 28);
assert_isequal(numel(p(5).XData), 53);
d = datatip(p(1), p(1).XData(2), p(1).YData(2));
assert_isequal(d.X, cos(pi / 2));
assert_isequal(d.Y, 1);
close(f);
%=============================================================================
% An exploded slice moves by a tenth of the radius along its middle, and its label with it.
f = figure('Visible', 'off');
p = pie([1 1 2], [0 1 0]);
middle = pi / 2 + pi * 0.75;
assert_isapprox([p(3).XData(1), p(3).YData(1)], 0.1 * [cos(middle), sin(middle)], 1e-15);
assert_isapprox(p(4).Position(1:2), 1.2 * [cos(middle), sin(middle)], 1e-14);
assert_isapprox(p(4).Position(1:2), [-0.84852813742385724, -0.84852813742385702], 1e-14);
assert_isapprox(p(2).Position(1:2), 1.1 * [cos(pi / 2 + pi / 4), sin(pi / 2 + pi / 4)], 1e-14);
close(f);
%=============================================================================
% Fractions summing below one leave a gap; each slice keeps its own steps.
f = figure('Visible', 'off');
p = pie([0.1 0.25 0.3]);
assert_isequal([numel(p(1).XData), numel(p(3).XData), numel(p(5).XData)], [13 28 33]);
p = pie([1 1e-3 5]);
assert_isequal([numel(p(1).XData), numel(p(3).XData), numel(p(5).XData)], [20 4 87]);
close(f);
%=============================================================================
