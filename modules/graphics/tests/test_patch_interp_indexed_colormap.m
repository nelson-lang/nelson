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
% Indexed colors with FaceColor 'interp': the value is interpolated across the
% face, then goes through the colormap. Half way between the values 1 and 3 of a
% square colored 1, 2, 3, 4 (CLim [1 4]), the color is the colormap entry of 2,
% not a blend of the corner colors. Changing CLim or the colormap recolors it.
%=============================================================================
f = figure('Position', [100 100 300 300]);
ax = axes('Parent', f, 'Position', [0 0 1 1]);
cmap = parula(64);
colormap(ax, cmap);
p = patch(ax, [0 1 1 0], [0 0 1 1], [1 2 3 4], 'EdgeColor', 'none');
axis(ax, 'off');
ax.XLim = [0 1];
ax.YLim = [0 1];
drawnow;
img = double(getframe(f).cdata) / 255;
[h, w, ~] = size(img);
center = squeeze(img(round(h / 2), round(w / 2), :))';
expected = cmap(floor((2 - 1) / 3 * 64) + 1, :);
asserts.istrue(max(abs(center - expected)) < 0.08);
blend = (cmap(1, :) + cmap(floor(2 / 3 * 64) + 1, :)) / 2;
asserts.istrue(max(abs(center - blend)) > 0.1);
%=============================================================================
ax.CLim = [2 3];
drawnow;
img = double(getframe(f).cdata) / 255;
center = squeeze(img(round(h / 2), round(w / 2), :))';
asserts.istrue(max(abs(center - cmap(1, :))) < 0.08);
%=============================================================================
colormap(ax, gray(64));
ax.CLim = [1 4];
drawnow;
img = double(getframe(f).cdata) / 255;
center = squeeze(img(round(h / 2), round(w / 2), :))';
asserts.istrue(max(abs(center - center(1))) < 0.02);
asserts.istrue(abs(center(1) - 21 / 63) < 0.08);
close(f);
%=============================================================================
