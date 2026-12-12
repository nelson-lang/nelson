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
% A binary frame carries the same display list as the JSON one, with raw blobs.
f = figure('Visible', 'off');
[sx, sy, sz] = sphere(12);
patch(surf2patch(sx, sy, sz));
view(3);
bytes = nelson.graphics.internal.webFigureFrame(f);
assert_istrue(isa(bytes, 'uint8'));
assert_isequal(char(bytes(1:4)), 'NFB1');
headerLength = double(typecast(bytes(5:8), 'uint32'));
assert_isequal(mod(headerLength, 4), 0);
header = jsondecode(char(bytes(9:8 + headerLength)));
payloadLength = numel(bytes) - 8 - headerLength;
reference = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isequal(header.width, reference.width);
assert_isequal(header.height, reference.height);
assert_isequal(numel(header.primitives), numel(reference.primitives));
assert_isequal(numel(header.webglMeshes), numel(reference.webglMeshes));
mesh = header.webglMeshes(1);
assert_isfalse(isfield(mesh, 'positionsBase64'));
assert_isequal(mesh.positionsBin(2), mesh.positionsLength * 4);
assert_isequal(mesh.vertexColorsBin(2), mesh.vertexColorsLength);
indexBytes = 4;
if strcmp(mesh.triangleIndexType, 'uint16')
  indexBytes = 2;
end
assert_isequal(mesh.triangleIndicesBin(2), mesh.triangleIndicesLength * indexBytes);
blobs = {mesh.positionsBin, mesh.vertexColorsBin, mesh.triangleIndicesBin, mesh.lineIndicesBin};
for k = 1:numel(blobs)
  assert_isequal(mod(blobs{k}(1), 4), 0);
  assert_istrue(blobs{k}(1) + blobs{k}(2) <= payloadLength);
end
% The positions are raw float32 and all finite.
first = 8 + headerLength + mesh.positionsBin(1) + 1;
positions = typecast(bytes(first:first + mesh.positionsBin(2) - 1), 'single');
assert_isequal(numel(positions), mesh.positionsLength);
assert_istrue(all(isfinite(positions)));
close(f);
%=============================================================================
% Polylines and marker batches ship their points as raw blobs too.
f = figure('Visible', 'off');
plot(1:10, (1:10) .^ 2, '-o');
bytes = nelson.graphics.internal.webFigureFrame(f);
headerLength = double(typecast(bytes(5:8), 'uint32'));
header = jsondecode(char(bytes(9:8 + headerLength)));
payloadLength = numel(bytes) - 8 - headerLength;
polylines = 0;
markers = 0;
for k = 1:numel(header.primitives)
  p = header.primitives{k};
  assert_isfalse(isfield(p, 'pointsB64'));
  if strcmp(p.kind, 'polyline')
    polylines = polylines + 1;
    assert_isequal(p.pointsBin(2), p.count * 8);
    assert_istrue(p.pointsBin(1) + p.pointsBin(2) <= payloadLength);
  elseif strcmp(p.kind, 'points')
    markers = markers + 1;
    assert_isequal(p.dataBin(2), p.count * 20);
  end
end
assert_istrue(polylines >= 1);
assert_istrue(markers >= 1);
close(f);
%=============================================================================
