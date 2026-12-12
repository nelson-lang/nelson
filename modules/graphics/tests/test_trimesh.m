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
tri = [1 4 2; 5 8 6; 2 5 3; 2 4 5; 6 8 9; 3 5 6; 4 7 5; 5 7 8];
[x, y] = meshgrid(1:3, 1:3);
z = x(:) + y(:);
f = figure('Visible', 'off');
h = trimesh(tri, x(:), y(:), z);
assert_isequal(h.Type, 'patch');
assert_isequal(h.Faces, tri);
assert_isequal(h.Vertices, [x(:), y(:), z]);
% the faces take the axes color, the edges show z
assert_isequal(h.FaceColor, [1 1 1]);
assert_isequal(h.EdgeColor, 'flat');
assert_isequal(h.FaceVertexCData, z);
assert_isequal(h.CDataMapping, 'scaled');
assert_isequal(h.FaceLighting, 'none');
assert_isequal(h.EdgeLighting, 'flat');
ax = gca();
assert_isequal(ax.View, [-37.5 30]);
assert_isequal(char(ax.XGrid), 'on');
h = trimesh(tri, x, y, x + y, 2 * (x + y), 'EdgeColor', 'r');
assert_isequal(h.FaceVertexCData, 2 * z);
assert_isequal(h.EdgeColor, [1 0 0]);
% held axes keep their view and color
cla(ax, 'reset');
ax.Color = [0 0 0];
hold(ax, 'on');
h = trimesh(tri, x(:), y(:), z);
assert_isequal(h.FaceColor, [0 0 0]);
assert_isequal(ax.View, [0 90]);
hold(ax, 'off');
% a 3-D triangulation
h = trimesh(triangulation(tri, x(:), y(:), z));
assert_isequal(size(h.Vertices), [9 3]);
close(f);
%=============================================================================
% without z, each triangle is a closed line in the plane
f = figure('Visible', 'off');
h = trimesh(tri(1:3, :), x(:), y(:));
assert_isequal(size(h), [3 1]);
assert_isequal(h(1).XData, [1 2 1 1]);
assert_isequal(h(1).YData, [1 1 2 1]);
assert_isequal(h(1).Color, [0.066 0.443 0.745]);
assert_isequal(h(2).Color, [0.866 0.329 0]);
h = trimesh(tri(1:3, :), x(:), y(:), 'Color', 'r');
assert_isequal(h(3).Color, [1 0 0]);
assert_isequal(gca().View, [0 90]);
assert_checkerror('trimesh(tri, x(:))', 'Not enough input arguments.', 'Nelson:notEnoughInputs');
msg = 'Coordinate arrays must have the same size.';
assert_checkerror('trimesh(tri, x(:), y(:), z(1:3))', msg, 'Nelson:dimagree:coordinateArraysSize');
msg = 'A triangulation in the plane is drawn with triplot.';
assert_checkerror('trimesh(triangulation(tri, x(:), y(:)))', msg, 'Nelson:trimesh:twoDimensionalTriangulation');
close(f);
%=============================================================================
