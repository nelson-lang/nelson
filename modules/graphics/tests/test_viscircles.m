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
% one line for all circles, 181 points per circle and a NaN after each, over a white outline
figure();
h = viscircles([0 0], 1);
assert_isequal(class(h), 'nelson.graphics.primitive.Group');
lines = get(h, 'Children');
assert_isequal(numel(lines), 2);
assert_isequal(get(lines(1), 'Color'), [1 0 0]);
assert_isequal(get(lines(2), 'Color'), [1 1 1]);
assert_isequal([get(lines(1), 'LineWidth'), get(lines(2), 'LineWidth')], [2 3]);
x = get(lines(1), 'XData');
y = get(lines(1), 'YData');
assert_isequal(size(x), [1 182]);
assert_isequal(isnan(x(end)), true);
assert_isapprox(x(1:2), [1, cos(pi / 90)], 1e-12);
assert_isapprox(y(1:2), [0, sin(pi / 90)], 1e-12);
assert_isequal(get(lines(2), 'XData'), x);
%=============================================================================
figure();
h = viscircles([0 0; 2 2; -1 3], [1; 0.5; 0.25]);
lines = get(h, 'Children');
x = get(lines(1), 'XData');
assert_isequal(numel(x), 3 * 182);
assert_isequal(find(isnan(x)), [182 364 546]);
assert_isapprox(x([1 183 365]), [1 2.5 -0.75], 1e-12);
%=============================================================================
% a scalar radius for every center
figure();
h = viscircles([0 0; 1 1], 2);
lines = get(h, 'Children');
assert_isequal(nnz(isnan(get(lines(1), 'XData'))), 2);
%=============================================================================
figure();
h = viscircles([0 0], 2, 'Color', 'b', 'LineWidth', 1.5, 'LineStyle', '--', 'EnhanceVisibility', false);
lines = get(h, 'Children');
assert_isequal(numel(lines), 1);
assert_isequal(get(lines(1), 'Color'), [0 0 1]);
assert_isequal(get(lines(1), 'LineWidth'), 1.5);
assert_isequal(get(lines(1), 'LineStyle'), '--');
%=============================================================================
% the axes keep their content and their hold state
figure();
ax = gca();
plot(ax, 1:3);
h = viscircles(ax, [1 1], 0.5);
assert_isequal(ancestor(h, 'axes'), ax);
assert_isequal(numel(get(ax, 'Children')), 2);
assert_isfalse(ishold(ax));
%=============================================================================
% no circles: no group
figure();
h = viscircles(zeros(0, 2), zeros(0, 1));
assert_isequal(h, []);
%=============================================================================
% errors
figure();
assert_checkerror('viscircles([0 0 0], 1)', getString(message('Nelson:viscircles:invalidCenters')));
assert_checkerror('viscircles([0 0; 1 1], [1 2 3])', getString(message('Nelson:viscircles:invalidRadii')));
assert_checkerror('viscircles([0 0], -1)', getString(message('Nelson:viscircles:negativeRadii')));
assert_checkerror('viscircles([0 0], 1, ''Foo'', 1)', ...
  sprintf(getString(message('Nelson:viscircles:unknownParameter')), 'foo'));
%=============================================================================
