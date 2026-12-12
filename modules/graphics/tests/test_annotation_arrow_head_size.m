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
% A figure holding only annotations is captured at the device scale, as one with an axes;
% a uicontrol keeps the layout size (reference).
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
axes(f);
deviceWidth = size(getframe(f).cdata, 2);
close(f);
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
annotation(f, 'line', [0.1 0.9], [0.5 0.5], 'Visible', 'off');
assert_isequal(size(getframe(f).cdata, 2), deviceWidth);
uicontrol(f);
assert_isequal(size(getframe(f).cdata, 2), 560);
close(f);
%=============================================================================
% HeadLength and HeadWidth are in points; the vback heads are three quarters as wide.
% Measured on the frame: the ink of the head behind the tip and across the shaft.
[headLength, headWidth] = headExtent('plain', 40, 40);
assert_isapprox(headLength, 40 * 96 / 72, 2.5);
assert_isapprox(headWidth, 40 * 96 / 72, 2.5);
[headLength, headWidth] = headExtent('vback2', 40, 40);
assert_isapprox(headLength, 40 * 96 / 72, 2.5);
assert_isapprox(headWidth, 0.75 * 40 * 96 / 72, 2.5);
[headLength, headWidth] = headExtent('vback1', 30, 20);
assert_isapprox(headLength, 30 * 96 / 72, 2.5);
assert_isapprox(headWidth, 0.75 * 20 * 96 / 72, 2.5);
% a deltoid head is three quarters of the head long
[headLength, headWidth] = headExtent('deltoid', 40, 40);
assert_isapprox(headLength, 0.75 * 40 * 96 / 72, 2.5);
assert_isapprox(headWidth, 0.866 * 40 * 96 / 72, 2.5);
%=============================================================================
function [headLength, headWidth] = headExtent(style, len, width)
  % extent in pixels of the head of an arrow pointing right along the middle of the figure
  f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', 'w');
  annotation(f, 'arrow', [0.1 0.7], [0.5 0.5], 'HeadStyle', style, 'HeadLength', len, ...
    'HeadWidth', width, 'LineWidth', 0.5);
  img = double(getframe(f).cdata);
  close(f);
  scale = size(img, 2) / 560;
  ink = mean(img, 3) < 128;
  % columns where the ink spans more than the shaft
  span = sum(ink, 1);
  columns = find(span > 3 * scale);
  headLength = (columns(end) - columns(1) + 1) / scale;
  rows = find(any(ink(:, columns), 2));
  headWidth = (rows(end) - rows(1) + 1) / scale;
end
%=============================================================================
