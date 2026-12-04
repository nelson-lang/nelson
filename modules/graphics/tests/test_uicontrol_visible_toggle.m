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
% A uicontrol created with Visible 'off' is drawn as soon as Visible becomes 'on',
% through the scalar and the vector forms of set, also above an axes.
f = figure('Position', [100 100 400 300], 'Color', [1 1 1]);
ax = axes(f, 'Units', 'normalized', 'Position', [0.1 0.4 0.8 0.55]);
plot(ax, 1:10);
colors = [1 0 0; 0 0.8 0; 0 0 1; 1 0 1];
positions = [0.05 0.05 0.2 0.2; 0.3 0.05 0.2 0.2; 0.55 0.05 0.2 0.2; 0.4 0.6 0.2 0.2];
h = gobjects(1, 4);
h(1) = uicontrol(f, 'Style', 'pushbutton', 'String', '', 'Units', 'normalized', ...
  'Position', positions(1, :), 'BackgroundColor', colors(1, :));
for k = 2:4
  h(k) = uicontrol(f, 'Style', 'pushbutton', 'String', '', 'Units', 'normalized', ...
    'Position', positions(k, :), 'BackgroundColor', colors(k, :), 'Visible', 'off');
end
drawnow();
frame = getframe(f);
assert_istrue(colorShown(frame.cdata, colors(1, :), positions(1, :)));
for k = 2:4
  assert_isfalse(colorShown(frame.cdata, colors(k, :), positions(k, :)));
end
%=============================================================================
set(h(2), 'Visible', 'on');
set(h(3:4), 'Visible', 'on');
drawnow();
frame = getframe(f);
for k = 1:4
  assert_istrue(colorShown(frame.cdata, colors(k, :), positions(k, :)));
end
%=============================================================================
set(h(2), 'Visible', 'off');
drawnow();
frame = getframe(f);
assert_isfalse(colorShown(frame.cdata, colors(2, :), positions(2, :)));
set(h(2), 'Visible', 'on');
drawnow();
frame = getframe(f);
assert_istrue(colorShown(frame.cdata, colors(2, :), positions(2, :)));
close(f);
%=============================================================================
function shown = colorShown(cdata, color, position)
  % The Qt style may shade the fill (Fusion, the Linux default, desaturates it into a
  % gradient), so match the dominant channels of the color inside the button area:
  % its strong channels stay well above its weak ones.
  [height, width, ~] = size(cdata);
  c1 = floor(position(1) * width) + 1;
  c2 = floor((position(1) + position(3)) * width);
  r1 = floor((1 - position(2) - position(4)) * height) + 1;
  r2 = floor((1 - position(2)) * height);
  pixels = reshape(double(cdata(r1:r2, c1:c2, :)), [], 3);
  strong = color > 0.5;
  margin = min(pixels(:, strong), [], 2) - max(pixels(:, ~strong), [], 2);
  shown = nnz(margin > 40) > 0.15 * size(pixels, 1);
end
%=============================================================================
