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
% XColor 'none' hides the x axis line, its ticks, tick labels and label.
f = figure('Visible', 'off', 'Position', [100 100 400 300], 'Color', 'w');
ax = axes(f, 'Units', 'pixels', 'Position', [60 60 300 200]);
plot(ax, 1:10, 'w');
xlabel(ax, 'xlab');
ax.XColor = 'none';
assert_isequal(ax.XLabel.Color, 'none');
dl = nelson.graphics.internal.webDisplayList(f);
assert_istrue(isempty(strfind(dl, '-255')));
fr = getframe(f);
c = fr.cdata;
% The frame can be at the device scale. Rows from 12 pixels under the axes box,
% past the lowest y tick label, hold only the x axis decorations.
scale = size(c, 2) / 400;
below = c(end - floor(48 * scale) + 1:end, :, :);
assert_isequal(nnz(min(below, [], 3) < 128), 0);
left = c(:, 1:floor(58 * scale), :);
assert_istrue(nnz(min(left, [], 3) < 128) > 0);
close(f);
%=============================================================================
