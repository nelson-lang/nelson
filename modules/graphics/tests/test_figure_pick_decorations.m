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
% Legends, colorbars and annotations take clicks over the axes.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [40 40 320 200]);
plot(ax, 1:10);
lg = legend(ax, 'data');
cb = colorbar(ax);
drawnow();
assert_isequal(pick_center(f, lg), lg);
assert_isequal(pick_center(f, cb), cb);
%=============================================================================
an = annotation(f, 'rectangle', [0.4 0.4 0.2 0.2], 'FaceColor', 'r');
drawnow();
assert_isequal(pick_center(f, an), an);
an.HitTest = 'off';
assert_isequal(pick_center(f, an), ax);
an.HitTest = 'on';
an.Visible = 'off';
assert_isequal(pick_center(f, an), ax);
delete(an);
%=============================================================================
tb = annotation(f, 'textbox', [0.3 0.5 0.3 0.1], 'String', 'note', ...
  'BackgroundColor', 'y');
drawnow();
assert_isequal(pick_center(f, tb), tb);
close(f);
%=============================================================================
function h = pick_center(f, object)
  drawnow();
  units = get(object, 'Units');
  set(object, 'Units', 'pixels');
  p = get(object, 'Position');
  set(object, 'Units', units);
  point = [p(1) + p(3) / 2, p(2) + p(4) / 2];
  nelson.graphics.internal.figureMouseEvent(f, 'press', point, 'web');
  nelson.graphics.internal.figureMouseEvent(f, 'release', point, 'web');
  h = nelson.graphics.internal.figurePointerState(f).HitObject;
end
%=============================================================================
