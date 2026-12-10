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
% web figure: a closed lit patch that touches the axes box shows no single dark
% pixel of its far side through its near side. A multisampled pixel at a corner
% of a face must not drop a covered sample to the clip box test.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
[P, Q, R] = meshgrid(linspace(-1, 1, 20));
fv = isosurface(P, Q, R, P .^ 2 + Q .^ 2 + R .^ 2, 0.5);
patch(fv, 'FaceColor', [0.8 0.3 0.3], 'EdgeColor', 'none');
view(3);
axis('equal');
light('Position', [1 1 1]);
lighting('gouraud');
frame = getframe(f);
close(f);
img = double(frame.cdata);
red = img(:, :, 1);
green = img(:, :, 2);
[h, w] = size(red);
inner = red(2:h-1, 2:w-1);
% A neighbour on the bright red sphere, not on white paper or grey text.
bright = @(rows, cols) red(rows, cols) > inner + 60 & red(rows, cols) - green(rows, cols) > 60;
speck = inner < 180 & bright(1:h-2, 2:w-1) & bright(3:h, 2:w-1) & ...
  bright(2:h-1, 1:w-2) & bright(2:h-1, 3:w);
assert_isequal(nnz(speck), 0);
% The sphere is there and lit, whatever the pixel ratio of the capture.
assert_istrue(nnz(red > 200 & red - green > 60) > 0.002 * h * w);
%=============================================================================
