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
% Drawing a 3D axes places its labels; that placement is no user set, so the
% labels keep their automatic orientation when the view goes back to 2D.
%=============================================================================
f = figure('Visible', 'off');
plot3([0 1], [0 1], [0 1]);
ax = gca();
xlabel(ax, 'X');
ylabel(ax, 'Y');
zlabel(ax, 'Z');
drawnow();
d = nelson.graphics.internal.webDisplayList(f);
view(ax, 2);
drawnow();
assert_labels_back_to_2d(ax);
close(f);
%=============================================================================
f = figure('Visible', 'off');
plot3([0 1], [0 1], [0 1]);
ax = gca();
xlabel(ax, 'X');
ylabel(ax, 'Y');
zlabel(ax, 'Z');
for az = [-37.5 30 120 -150]
  view(ax, az, 30);
  d = nelson.graphics.internal.webDisplayList(f);
end
view(ax, 2);
drawnow();
assert_labels_back_to_2d(ax);
close(f);
%=============================================================================
function assert_labels_back_to_2d(ax)
  names = {'XLabel', 'YLabel', 'ZLabel'};
  for k = 1:numel(names)
    label = ax.(names{k});
    assert_isequal(label.RotationMode, 'auto');
    assert_isequal(label.HorizontalAlignmentMode, 'auto');
    assert_isequal(label.VerticalAlignmentMode, 'auto');
  end
  assert_isequal(ax.XLabel.VerticalAlignment, 'top');
  assert_isequal(ax.YLabel.Rotation, 90);
  assert_isequal(ax.YLabel.VerticalAlignment, 'bottom');
  assert_isequal(ax.ZLabel.VerticalAlignment, 'middle');
end
%=============================================================================
