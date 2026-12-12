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
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = pie3([1 2 3]);
ax = gca();
asserts.isequal(numel(h), 12);
types = arrayfun(@(o) o.Type, h, 'UniformOutput', false);
asserts.isequal(types(1:4), {'patch', 'surface', 'patch', 'text'});
% a slice: as many arc points as its percentage, closed on the centre
asserts.isequal(size(h(1).Vertices), [20 3]);
asserts.isequal(size(h(5).Vertices), [37 3]);
asserts.isequal(size(h(9).Vertices), [53 3]);
asserts.isequal(h(1).Vertices(1, :), [0 0 0]);
asserts.isapprox(h(1).Vertices(2, 1:2), [0 1], 1e-12);
asserts.isequal(unique(h(3).Vertices(:, 3)), 0.35);
asserts.isequal(h(2).ZData(1, :), [0 0.35]);
asserts.isequal(unique(h(5).FaceVertexCData), 2);
asserts.isequal(h(1).CDataMapping, 'scaled');
asserts.isapprox(h(1).EdgeColor, [33 33 33] / 255, 1e-12);
% labels at 1.25, down to the base in front of the side wall
asserts.isequal(h(4).String, '17%');
asserts.isapprox(h(4).Position, [1.25 * cosd(120), 1.25 * sind(120), 0.35], 1e-12);
asserts.isapprox(h(8).Position, [1.25 * cosd(210), 1.25 * sind(210), 0], 1e-12);
asserts.isequal(h(12).String, '50%');
asserts.isapprox(h(12).Position(3), 0.35, 1e-12);
asserts.isequal(ax.View, [-37.5 30]);
asserts.isequal(ax.DataAspectRatio, [1 1 1]);
asserts.isapprox(ax.XLim, [-1.2 1.2], 1e-12);
asserts.isapprox(ax.ZLim, [0 0.35], 1e-12);
asserts.isequal(ax.CLim, [1 3]);
asserts.istrue(strcmp(ax.Visible, 'off'));
%=============================================================================
% explode moves the slice and its label by 0.1
clf(f);
h = pie3([1 2 3], [0 1 0]);
asserts.isapprox(h(5).Vertices(1, :), [0.1 * cosd(210), 0.1 * sind(210), 0], 1e-12);
asserts.isapprox(h(8).Position, [1.35 * cosd(210), 1.35 * sind(210), 0], 1e-12);
% labels, a sum below 1, an empty slice, negative values
clf(f);
h = pie3([1 2 3], {'a', 'b', 'c'});
asserts.isequal(arrayfun(@(o) o.String, h(4:4:end), 'UniformOutput', false), {'a', 'b', 'c'});
clf(f);
h = pie3([0.1 0.2]);
asserts.isequal(numel(h), 8);
asserts.isequal(size(h(1).Vertices, 1), 13);
asserts.isequal(arrayfun(@(o) o.String, h(4:4:end), 'UniformOutput', false), {'10%', '20%'});
clf(f);
h = pie3([1 0 2]);
asserts.isequal(numel(h), 12);
asserts.isequal(size(h(5).Vertices, 1), 4);
asserts.isequal(h(8).String, '0%');
clf(f);
lastwarn('');
h = pie3([1 -2 3]);
asserts.isequal(numel(h), 8);
asserts.isequal(lastwarn(), 'Ignoring negative data.');
% held: the view stays, every label at the top
clf(f);
view(30, 30);
hold on
h = pie3(ones(1, 8));
hold off
asserts.isequal(get(gca(), 'View'), [30 30]);
asserts.isequal(unique(arrayfun(@(o) o.Position(3), h(4:4:end))), 0.35);
clf(f);
h = pie3(gca(), [1 1]);
asserts.isequal(numel(h), 8);
asserts.isequal([h(4).Position(3), h(8).Position(3)], [0 0.35]);
%=============================================================================
msg = 'Labels must have one text per element of X.';
assert_checkerror('pie3([1 2 3], {''a''})', msg, 'Nelson:pie3:labelsSizeMismatch');
msg = 'Explode must have one value per element of X.';
assert_checkerror('pie3([1 2 3], [1 0])', msg, 'Nelson:pie3:explodeSizeMismatch');
assert_checkerror('pie3(''abc'')', 'X must be real numeric.', 'Nelson:pie3:nonNumericInput');
close(f);
%=============================================================================
