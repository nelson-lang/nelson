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
% The bands of a filled contour reach the page as one mesh of flat triangles.
f = figure('Visible', 'off');
[~, h] = contourf(peaks(40), 6);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(numel(frame.webglMeshes), 1);
mesh = frame.webglMeshes(1);
assert_istrue(mesh.drawFaces);
assert_istrue(mesh.triangleIndicesLength > 3 * 2 * 39 * 39);
assert_isequal(mesh.lineIndicesLength, 0);
% One colour per band: the lowest band, then one above each level.
colors = uint8(nelson.io.base64decode(mesh.vertexColorsU8));
colors = unique(reshape(double(colors), 4, [])', 'rows');
assert_isequal(size(colors, 1), numel(h.LevelList));
assert_istrue(all(colors(:, 4) == 255));
revision = mesh.revision;
% Drawing again, or changing the look of the lines, keeps the same geometry.
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(frame.webglMeshes(1).revision, revision);
set(h, 'LineWidth', 2);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(frame.webglMeshes(1).revision, revision);
% New data, new levels or new colours give a new one.
set(h, 'ZData', 2 * peaks(40));
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isfalse(isequal(frame.webglMeshes(1).revision, revision));
revision = frame.webglMeshes(1).revision;
set(h, 'LevelList', [-4 0 4]);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isfalse(isequal(frame.webglMeshes(1).revision, revision));
revision = frame.webglMeshes(1).revision;
colormap(f, gray(16));
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isfalse(isequal(frame.webglMeshes(1).revision, revision));
close(f);
%=============================================================================
% A streamed frame names the mesh without its buffers once the page has them.
f = figure('Visible', 'off');
contourf(peaks(60), 10);
first = nelson.graphics.internal.webFigureFrame(f, true);
second = nelson.graphics.internal.webFigureFrame(f, true);
assert_istrue(numel(second) < numel(first) / 10);
close(f);
%=============================================================================
% The level lines of a contour keep up with its data.
f = figure('Visible', 'off');
[~, h] = contour(peaks(30), [0 0]);
before = h.ContourMatrix;
ax = gca;
ax.XLim = [5 25];
assert_isequal(h.ContourMatrix, before);
h.ZData = peaks(30) + 1;
assert_isfalse(isequal(h.ContourMatrix, before));
h.ZData = peaks(30);
assert_isequal(h.ContourMatrix, before);
close(f);
%=============================================================================
