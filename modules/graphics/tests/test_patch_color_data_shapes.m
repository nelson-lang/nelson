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
% patch(X, Y, C) and patch(X, Y, Z, C): the shape of C decides the coloring.
% Faces are the columns of X: one value per face colors 'flat', one value per
% vertex colors 'interp'. A 1x3 row is an RGB triplet, a 3x1 column holds
% indexed values. Indexed values stay indexed, so CLim follows them.
% Every expected value below was measured.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
X = [0 2; 1 3; 1 3];
Y = [0 0; 0 0; 1 1];
%=============================================================================
p = patch(ax, [0 1 1 0], [0 0 1 1], [1 2 3 4]);
drawnow;
asserts.isequal(p.FaceColor, 'interp');
asserts.isequal(p.CData, [1; 2; 3; 4]);
asserts.isequal(p.FaceVertexCData, [1; 2; 3; 4]);
asserts.isequal(ax.CLim, [1 4]);
%=============================================================================
cla(ax);
p = patch(ax, [0 1 1 0], [0 0 1 1], 7);
drawnow;
asserts.isequal(p.FaceColor, 'flat');
asserts.isequal(p.FaceVertexCData, 7);
asserts.isequal(ax.CLim, [6 8]);
%=============================================================================
cla(ax);
p = patch(ax, X, Y, [1 2]);
drawnow;
asserts.isequal(p.FaceColor, 'flat');
asserts.isequal(p.CData, [1; 2]);
asserts.isequal(p.FaceVertexCData, [1; 2]);
asserts.isequal(ax.CLim, [1 2]);
%=============================================================================
cla(ax);
p = patch(ax, X, Y, [1; 2]);
drawnow;
asserts.isequal(p.FaceColor, 'flat');
asserts.isequal(p.FaceVertexCData, [1; 2]);
%=============================================================================
cla(ax);
p = patch(ax, X, Y, [1 2; 3 4; 5 6]);
drawnow;
asserts.isequal(p.FaceColor, 'interp');
asserts.isequal(size(p.CData), [3 2]);
asserts.isequal(p.FaceVertexCData, [1; 3; 5; 2; 4; 6]);
asserts.isequal(ax.CLim, [1 6]);
%=============================================================================
cla(ax);
p = patch(ax, X, Y, cat(3, [0 1], [0 0], [1 0]));
drawnow;
asserts.isequal(p.FaceColor, 'flat');
asserts.isequal(size(p.CData), [2 1 3]);
asserts.isequal(p.FaceVertexCData, [0 0 1; 1 0 0]);
asserts.isequal(ax.CLim, [0 1]);
%=============================================================================
cla(ax);
p = patch(ax, X, Y, rand(3, 2, 3));
drawnow;
asserts.isequal(p.FaceColor, 'interp');
asserts.isequal(size(p.FaceVertexCData), [6 3]);
asserts.isequal(ax.CLim, [0 1]);
%=============================================================================
cla(ax);
p = patch(ax, [0 1 1], [0 0 1], [0 1 0], [1; 2; 3]);
drawnow;
asserts.isequal(p.FaceColor, 'interp');
asserts.isequal(p.FaceVertexCData, [1; 2; 3]);
asserts.isequal(ax.CLim, [1 3]);
%=============================================================================
cla(ax);
p = patch(ax, [0 1 1], [0 0 1], [0 1 0], 5);
drawnow;
asserts.isequal(p.FaceColor, 'flat');
asserts.isequal(ax.CLim, [4 6]);
%=============================================================================
cla(ax);
p = patch(ax, [0 1 1], [0 0 1], [0.2 0.3 0.4]);
drawnow;
asserts.isapprox(p.FaceColor, [0.2 0.3 0.4], 1e-12);
asserts.isequal(ax.CLim, [0 1]);
%=============================================================================
cla(ax);
p = patch([0 1 1], [0 0 1], [2; 3; 4]);
asserts.isequal(p.FaceColor, 'interp');
asserts.isequal(p.FaceVertexCData, [2; 3; 4]);
%=============================================================================
asserts.checkerror('patch(ax, [0 1 1], [0 0 1], [2 3 4])', 'RGB triplet values must be in the range [0 1].');
close(f);
%=============================================================================
