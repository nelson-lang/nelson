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
% a pie label leans away from the pie: alignment by octant of its angle
f = figure('Visible', 'off');
h = pie([1 2 3 4]);
texts = h(2:2:end);
assert_isequal({texts.HorizontalAlignment}, {'center', 'right', 'center', 'left'});
assert_isequal({texts.VerticalAlignment}, {'bottom', 'middle', 'top', 'middle'});
close(f);
%=============================================================================
% the eight octants, by a small slice turned around the circle
f = figure('Visible', 'off');
expected = {'left', 'middle'; 'left', 'bottom'; 'center', 'bottom'; 'right', 'bottom'; ...
  'right', 'middle'; 'right', 'top'; 'center', 'top'; 'left', 'top'};
for k = 0:7
  % the label of the small slice stands at the angle 90 + 360 * (lead + 1 / 144)
  target = 45 * k + 10;
  lead = mod((target - 90) / 360 - 1 / 144, 1);
  cla();
  h = pie([lead, 1 / 72, 1 - lead - 1 / 72]);
  t = h(4);
  angle = mod(atan2d(t.Position(2), t.Position(1)), 360);
  assert_isapprox(angle, target, 1e-6);
  assert_isequal({t.HorizontalAlignment, t.VerticalAlignment}, expected(k + 1, :));
end
close(f);
%=============================================================================
