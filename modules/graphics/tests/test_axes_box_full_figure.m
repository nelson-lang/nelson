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
% <--RELEASE ONLY-->
%=============================================================================
skip_if_portable_graphics_backend('native figure windows are not available.');
% A boxed axes filling the figure keeps its right and top lines on the last
% pixel column and row, as the reference draws them.
f = figure('Visible', 'off', 'Position', [100 100 300 200]);
ax = axes(f, 'Position', [0 0 1 1], 'Box', 'on', 'XTick', [], 'YTick', [], ...
  'XColor', [1 0 0], 'YColor', [1 0 0]);
fr = getframe(f);
close(f);
img = double(fr.cdata);
isRed = img(:, :, 1) > 150 & img(:, :, 2) < 120 & img(:, :, 3) < 120;
[h, w] = size(isRed);
assert_istrue(sum(isRed(:, 1)) > h / 2);
assert_istrue(sum(isRed(:, w)) > h / 2);
assert_istrue(sum(isRed(1, :)) > w / 2);
assert_istrue(sum(isRed(h, :)) > w / 2);
%=============================================================================
