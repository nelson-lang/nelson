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
% Automatic CLim with constant color data. One value v gives [v-1 v+1]
% ([v/10 10v] on a 'log' ColorScale). Only indexed, scaled color data counts:
% RGB colors and a contour without any drawn level leave the default [0 1],
% and the limits go back to [0 1] once the color-mapped objects are cleared.
% Every expected value below was measured.
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
imagesc(ax, 5 * ones(3));
drawnow;
asserts.isequal(ax.CLim, [4 6]);
%=============================================================================
cla(ax);
patch(ax, [0 1 1], [0 0 1], 5);
drawnow;
asserts.isequal(ax.CLim, [4 6]);
%=============================================================================
cla(ax);
mesh(ax, 5 * ones(3));
drawnow;
asserts.isequal(ax.CLim, [4 6]);
%=============================================================================
cla(ax);
pcolor(ax, 5 * ones(3));
drawnow;
asserts.isequal(ax.CLim, [4 6]);
%=============================================================================
cla(ax);
surf(ax, zeros(3));
drawnow;
asserts.isequal(ax.CLim, [-1 1]);
%=============================================================================
cla(ax);
surf(ax, -2 * ones(3));
ax.ColorScale = 'log';
drawnow;
asserts.isapprox(ax.CLim, [-20 -0.2], 1e-12);
ax.ColorScale = 'linear';
%=============================================================================
cla(ax);
surf(ax, 5 * ones(3));
hold(ax, 'on');
surf(ax, 7 * ones(3));
hold(ax, 'off');
drawnow;
asserts.isequal(ax.CLim, [5 7]);
%=============================================================================
cla(ax);
scatter(ax, 1:3, 1:3, 36, [0.2 0.4 0.6]);
drawnow;
asserts.isequal(ax.CLim, [0 1]);
%=============================================================================
cla(ax);
lastwarn('', '');
contour(ax, 5 * ones(3));
drawnow;
asserts.isequal(ax.CLim, [0 1]);
%=============================================================================
cla(ax);
patch(ax, [0 1 1], [0 0 1], [2; 3; 4]);
drawnow;
asserts.isequal(ax.CLim, [2 4]);
%=============================================================================
cla(ax);
patch(ax, [0 1 1], [0 0 1], [0.2; 0.3; 0.4]);
drawnow;
asserts.isapprox(ax.CLim, [0.2 0.4], 1e-12);
%=============================================================================
cla(ax);
fill(ax, [0 1 1], [0 0 1], [0.2 0.5 0.8]);
drawnow;
asserts.isequal(ax.CLim, [0 1]);
%=============================================================================
cla(ax);
patch(ax, 'Faces', [1 2 3], 'Vertices', [0 0; 1 0; 1 1], 'FaceVertexCData', [-3; 0; 3], 'FaceColor', 'interp');
drawnow;
asserts.isequal(ax.CLim, [-3 3]);
%=============================================================================
cla(ax);
patch(ax, [0 1 1], [0 0 1], 'r');
drawnow;
asserts.isequal(ax.CLim, [0 1]);
close(f);
%=============================================================================
