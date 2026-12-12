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
% hidden figures only: runs in adv-cli, and in the desktop with runtests_web.m
%=============================================================================
% Large wireframe scenes use retained WebGL geometry: the page draws the frame from it.
teapot_directory = [modulepath('graphics', 'root'), '/examples/utah-teapot/'];
load([teapot_directory, 'teapot.nh5']);
f = figure('Visible', 'off');
axis off
axis([-3 3 -3 3 -3 5]);
axis('square');
patch('Faces', teapotFaces, 'Vertices', teapotVertices, 'FaceColor', 'none');
view(720, 360);
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_istrue(isfield(dl, 'webglMeshes'));
assert_isequal(numel(dl.webglMeshes), 1);
assert_istrue(dl.webglMeshes(1).positionsLength > 1000);
assert_istrue(dl.webglMeshes(1).lineIndicesLength > 1000);
assert_istrue(length(dl.webglMeshes(1).positionsBase64) > 1000);
assert_istrue(length(dl.webglMeshes(1).lineIndicesBase64) > 1000);
% A frame carries no picture of the scene: only the page draws it.
assert_isfalse(isfield(dl, 'softwareFallbackImage'));
assert_istrue(numel(dl.primitives) < 100);
close(f);
%=============================================================================
% Standard colored surfaces travel as their vertex grid, which the page meshes.
f = figure('Visible', 'off');
s = surf(peaks);
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isfalse(isfield(dl, 'webglMeshes'));
assert_isequal(numel(dl.surfaceGrids), 1);
surface = dl.surfaceGrids(1);
assert_isequal([surface.rows, surface.cols], size(peaks));
assert_isequal(surface.faceMode, 'flat');
assert_isequal(surface.edgeMode, 'color');
assert_isequal(surface.meshStyle, 'both');
assert_istrue(length(surface.x.base64) > 1000);
assert_istrue(length(surface.y.base64) > 1000);
assert_istrue(length(surface.z.base64) > 1000);
assert_istrue(length(surface.colormap.base64) > 100);
assert_istrue(numel(dl.primitives) < 500);
sameRevision = surface.z.revision;
set(s, 'MeshStyle', 'row');
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(dl.surfaceGrids(1).meshStyle, 'row');
assert_isequal(dl.surfaceGrids(1).z.revision, sameRevision);
set(s, 'LineStyle', 'none');
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_isequal(dl.surfaceGrids(1).edgeMode, 'none');
close(f);
%=============================================================================
% A standalone scene carries a surface as a mesh. A quad arrives in grid order: its
% triangles must share the same diagonal instead of crossing through the cell.
f = figure('Visible', 'off');
surf([0 1; 2 3], 'EdgeColor', 'none');
sceneFile = [tempname(), '.json'];
nelson.graphics.internal.saveFigureScene(f, sceneFile);
scene = jsondecode(fileread(sceneFile));
rmfile(sceneFile);
assert_isequal(scene.webglMeshes(1).triangleIndices(:)', [0 1 3 0 3 2]);
close(f);
%=============================================================================
% Filled patches retain interpolated vertex colors in the same WebGL mesh.
mask_directory = [modulepath('graphics', 'root'), '/examples/nefertiti-mask/'];
load([mask_directory, 'nefertiti-mask.nh5']);
f = figure('Visible', 'off');
patch('Faces', Faces, 'Vertices', Vertices, 'FaceVertexCData', Colors, ...
  'EdgeColor', 'white', 'FaceColor', 'interp', 'FaceAlpha', 1);
axis equal
axis off
view([0, 0, 1]);
dl = jsondecode(nelson.graphics.internal.webDisplayList(f));
assert_istrue(isfield(dl, 'webglMeshes'));
assert_istrue(dl.webglMeshes(1).drawFaces);
assert_isequal(dl.webglMeshes(1).vertexColorsLength, ...
  4 * dl.webglMeshes(1).positionsLength / 3);
assert_istrue(length(dl.webglMeshes(1).vertexColorsU8) > 1000);
assert_istrue(numel(dl.primitives) < 100);
close(f);
%=============================================================================
