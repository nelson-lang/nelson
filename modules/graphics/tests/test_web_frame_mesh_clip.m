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
% A patch sent to the GPU comes with the axes box it is cut to.
f = figure('Visible', 'off');
[sx, sy, sz] = sphere(12);
patch(surf2patch(sx, sy, sz));
view(3);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
whole = frame.webglMeshes(1).positionsLength;
xlim([-0.5 0.5]);
ylim([-1 1]);
zlim([-2 2]);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
mesh = frame.webglMeshes(1);
assert_istrue(isfield(mesh, 'clip'));
assert_isequal(numel(mesh.clip), 6);
% The box has the size of the limits, whatever point the positions are relative to.
assert_isapprox(mesh.clip(2) - mesh.clip(1), 1, 1e-6);
assert_isapprox(mesh.clip(4) - mesh.clip(3), 2, 1e-6);
assert_isapprox(mesh.clip(6) - mesh.clip(5), 4, 1e-6);
% The whole sphere is still there: the GPU does the cutting.
assert_isequal(mesh.positionsLength, whole);
%=============================================================================
% Clipping off: the mesh is drawn whole.
set(gca, 'Clipping', 'off');
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isfalse(isfield(frame.webglMeshes(1), 'clip'));
close(f);
%=============================================================================
% Edge widths are in points, as for any line.
f = figure('Visible', 'off');
h = surf(peaks(8));
set(h, 'LineWidth', 3);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isapprox(frame.surfaceGrids(1).lineWidth, 3 * 96 / 72, 1e-9);
close(f);
f = figure('Visible', 'off');
h = patch(surf2patch(sx, sy, sz));
set(h, 'LineWidth', 1.5);
view(3);
frame = jsondecode(nelson.graphics.internal.webDisplayList(f, false));
assert_isapprox(frame.webglMeshes(1).lineWidth, 1.5 * 96 / 72, 1e-9);
close(f);
%=============================================================================
