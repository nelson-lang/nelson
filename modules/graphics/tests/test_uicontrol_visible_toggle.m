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
assert_istrue(colorShown(frame.cdata, colors(1, :)));
for k = 2:4
  assert_isfalse(colorShown(frame.cdata, colors(k, :)));
end
%=============================================================================
set(h(2), 'Visible', 'on');
set(h(3:4), 'Visible', 'on');
drawnow();
frame = getframe(f);
for k = 1:4
  assert_istrue(colorShown(frame.cdata, colors(k, :)));
end
%=============================================================================
set(h(2), 'Visible', 'off');
drawnow();
frame = getframe(f);
assert_isfalse(colorShown(frame.cdata, colors(2, :)));
set(h(2), 'Visible', 'on');
drawnow();
frame = getframe(f);
assert_istrue(colorShown(frame.cdata, colors(2, :)));
close(f);
%=============================================================================
function shown = colorShown(cdata, color)
  % a filled button covers thousands of pixels of its color
  target = reshape(uint8(round(color * 255)), 1, 1, 3);
  delta = abs(double(cdata) - double(target));
  shown = nnz(all(delta <= 24, 3)) > 500;
end
%=============================================================================
