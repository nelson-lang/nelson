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
% A streamed frame carries a patch buffer only when its content changed.
f = figure('Visible', 'off');
% Give the patch nondegenerate triangles so moving vertices cannot change
% the triangulation of a polygon or a collapsed face at a pole.
[sx, sy, sz] = peaks(5);
fv = surf2patch(sx, sy, sz, 'triangles');
colors = fv.vertices(:, 3);
h = patch('Faces', fv.faces, 'Vertices', fv.vertices, 'FaceVertexCData', colors, ...
  'FaceColor', 'interp');
view(3);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
mesh = firstMesh(jsondecode(char(bytes(9:8 + headerLength))).webglMeshes);
assert_istrue(isfield(mesh, 'positionsBin'));
assert_istrue(isfield(mesh, 'vertexColorsBin'));
assert_istrue(isfield(mesh, 'triangleIndicesBin'));
positionsRevision = mesh.positionsRevision;
colorsRevision = mesh.colorsRevision;
indicesRevision = mesh.indicesRevision;
%=============================================================================
% Nothing changed: the frame names the buffers without their bytes.
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
mesh = firstMesh(jsondecode(char(bytes(9:8 + headerLength))).webglMeshes);
assert_isfalse(isfield(mesh, 'positionsBin'));
assert_isfalse(isfield(mesh, 'vertexColorsBin'));
assert_isfalse(isfield(mesh, 'triangleIndicesBin'));
assert_isequal(mesh.positionsRevision, positionsRevision);
%=============================================================================
% Only the colours changed: only the colour buffer travels.
set(h, 'FaceVertexCData', -colors);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
mesh = firstMesh(jsondecode(char(bytes(9:8 + headerLength))).webglMeshes);
assert_isfalse(isfield(mesh, 'positionsBin'));
assert_istrue(isfield(mesh, 'vertexColorsBin'));
assert_isfalse(isfield(mesh, 'triangleIndicesBin'));
assert_isequal(mesh.positionsRevision, positionsRevision);
assert_isequal(mesh.indicesRevision, indicesRevision);
assert_isfalse(isequal(mesh.colorsRevision, colorsRevision));
%=============================================================================
% The vertices moved, the faces did not: no index buffer travels.
set(h, 'Vertices', fv.vertices * 1.5);
bytes = nelson.graphics.internal.webFigureFrame(f, true);
headerLength = double(typecast(bytes(5:8), 'uint32'));
mesh = firstMesh(jsondecode(char(bytes(9:8 + headerLength))).webglMeshes);
assert_istrue(isfield(mesh, 'positionsBin'));
assert_isfalse(isfield(mesh, 'triangleIndicesBin'));
assert_isfalse(isequal(mesh.positionsRevision, positionsRevision));
%=============================================================================
% A full frame always carries every buffer.
bytes = nelson.graphics.internal.webFigureFrame(f);
headerLength = double(typecast(bytes(5:8), 'uint32'));
mesh = firstMesh(jsondecode(char(bytes(9:8 + headerLength))).webglMeshes);
assert_istrue(isfield(mesh, 'positionsBin'));
assert_istrue(isfield(mesh, 'vertexColorsBin'));
assert_istrue(isfield(mesh, 'triangleIndicesBin'));
close(f);
%=============================================================================
function mesh = firstMesh(meshes)
  % the face outlines may add a line mesh of other fields: meshes is then a cell
  if iscell(meshes)
    mesh = meshes{1};
  else
    mesh = meshes(1);
  end
end
%=============================================================================
