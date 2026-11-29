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
% web figure: two translucent spheres that intersect blend in depth order at each
% pixel. Where the far side of the small sphere passes out of the big one, the
% blend changes along a smooth curve, so each pixel row crosses from one blend
% to the other once, without the steps of whole triangles.
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
[A, B, C] = sphere(30);
surf(A, B, C, 'FaceAlpha', 0.4, 'EdgeColor', 'none', 'FaceColor', [0 0.4 0.8]);
hold('on');
surf(A * 0.5 + 0.6, B * 0.5, C * 0.5, 'FaceAlpha', 0.6, 'EdgeColor', 'none', 'FaceColor', [0.9 0.2 0.1]);
hold('off');
axis('equal');
frame = getframe(f);
close(f);
img = double(frame.cdata);
blue = [0 0.4 0.8];
red = [0.9 0.2 0.1];
over = @(color, alpha, below) alpha * color + (1 - alpha) * below;
% From front to back over the white axes: blue, red, red, blue where the small
% sphere lies inside the big one; blue, red, blue, red where it passes out.
inside = 255 * over(blue, 0.4, over(red, 0.6, over(red, 0.6, over(blue, 0.4, [1 1 1]))));
outside = 255 * over(blue, 0.4, over(red, 0.6, over(blue, 0.4, over(red, 0.6, [1 1 1]))));
nearInside = max(abs(img - reshape(inside, 1, 1, 3)), [], 3) < 10;
nearOutside = max(abs(img - reshape(outside, 1, 1, 3)), [], 3) < 10;
labels = nearInside + 2 * nearOutside;
labels(labels == 3) = 0;
total = numel(labels);
assert_istrue(sum(labels(:) == 1) > 0.005 * total);
assert_istrue(sum(labels(:) == 2) > 0.004 * total);
rows = 0;
changes = 0;
for r = 1:size(labels, 1)
  sequence = labels(r, labels(r, :) > 0);
  if any(sequence == 1) && any(sequence == 2)
    rows = rows + 1;
    changes = changes + sum(diff(sequence) ~= 0);
  end
end
assert_istrue(rows > 0);
assert_istrue(changes / rows < 1.3);
%=============================================================================
