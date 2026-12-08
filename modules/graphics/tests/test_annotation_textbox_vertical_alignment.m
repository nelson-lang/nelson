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
% annotation textbox VerticalAlignment: 'top', 'cap', 'middle', 'baseline', 'bottom'.
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 300 200], 'Color', 'w');
t = annotation(f, 'textbox', [0.1 0.1 0.8 0.8], 'String', 'HELLO', ...
  'EdgeColor', 'none', 'FontSize', 20);
rows = struct();
for v = {'top', 'cap', 'middle', 'baseline', 'bottom'}
  t.VerticalAlignment = v{1};
  assert_isequal(t.VerticalAlignment, v{1});
  frame = getframe(f);
  dark = find(any(all(double(frame.cdata) < 128, 3), 2));
  assert_isfalse(isempty(dark));
  rows.(v{1}) = [dark(1), dark(end)];
end
% a text box lays 'cap' out as 'top' and 'baseline' as 'bottom'
assert_isequal(rows.cap, rows.top);
assert_isequal(rows.baseline, rows.bottom);
assert_istrue(rows.top(1) < rows.middle(1) && rows.middle(1) < rows.bottom(1));
delete(f);
%=============================================================================
