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
X = [0 0 0; 1 0 0; 0 1 0; 0 0 1; 1 1 1];
T = [1 2 3 4; 2 3 4 5];
f = figure('Visible', 'off');
h = tetramesh(T, X);
assert_isequal(size(h), [1 2]);
assert_isequal(h(1).Type, 'patch');
% one patch per tetrahedron, its four triangles
assert_isequal(h(1).Faces, [1 2 3; 4 5 6; 7 8 9; 10 11 12]);
assert_isequal(h(1).Vertices, X([1 2 3 1 2 4 1 3 4 2 3 4], :));
assert_isequal(h(2).Vertices, X([2 3 4 2 3 5 2 4 5 3 4 5], :));
assert_isequal(h(1).FaceColor, 'flat');
assert_isapprox(h(1).EdgeColor, [33 33 33] / 255, 1e-12);
assert_isequal(h(1).FaceAlpha, 0.9);
assert_isequal(h(1).FaceVertexCData, [1; 1; 1; 1]);
assert_isequal(h(2).FaceVertexCData, [2; 2; 2; 2]);
assert_isequal(h(1).CDataMapping, 'scaled');
ax = gca();
assert_isequal(ax.View, [-37.5 30]);
assert_isequal(ax.DataAspectRatio, [1 1 1]);
assert_isequal(ax.CLim, [1 2]);
h = tetramesh(T, X, [3 7], 'FaceAlpha', 0.3);
assert_isequal(h(2).FaceVertexCData, [7; 7; 7; 7]);
assert_isequal(h(1).FaceAlpha, 0.3);
h = tetramesh(triangulation(T, X));
assert_isequal(numel(h), 2);
% held axes keep their view
cla(ax, 'reset');
hold(ax, 'on');
tetramesh(T, X);
assert_isequal(ax.View, [0 90]);
hold(ax, 'off');
assert_checkerror('tetramesh(T, X(:, 1:2))', 'Points must have three columns.', 'Nelson:tetramesh:invalidPoints');
msg = 'Tetrahedra must have four columns.';
assert_checkerror('tetramesh(T(:, 1:3), X)', msg, 'Nelson:tetramesh:invalidTetrahedra');
msg = 'The number of colors must equal the number of tetrahedra.';
assert_checkerror('tetramesh(T, X, [1 2 3])', msg, 'Nelson:tetramesh:colorLengthMismatch');
close(f);
%=============================================================================
