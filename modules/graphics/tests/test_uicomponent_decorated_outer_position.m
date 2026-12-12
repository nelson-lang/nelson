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
% OuterPosition of sliders, knobs and switches holds their ticks and labels; knobs
% stay round and switches keep their 45 x 20 shape (values of the reference).
%=============================================================================
f = uifigure('Visible', 'off', 'Position', [100 100 900 700]);
s = uislider(f);
assert_isequal(s.OuterPosition, [93 70 166 39]);
s = uislider(f, 'Position', [50 50 300 3]);
assert_isequal(s.OuterPosition, [43 20 316 39]);
s = uislider(f, 'Orientation', 'vertical');
assert_isequal(s.Position, [100 100 3 150]);
assert_isequal(s.OuterPosition, [93 70 39 166]);
s = uislider(f, 'range');
assert_isequal(s.OuterPosition, [93 70 166 39]);
assert_istrue(setFails(s, 'OuterPosition', [10 10 200 50]));
%=============================================================================
k = uiknob(f);
assert_isequal(k.OuterPosition, [74 81 114 103]);
k = uiknob(f, 'Position', [100 100 100 100]);
assert_isequal(k.OuterPosition, [74 81 154 143]);
k = uiknob(f, 'discrete');
assert_isequal(k.OuterPosition, [73 100 127 78]);
k = uiknob(f);
k.Position = [10 10 100 50];
assert_isequal(k.Position, [10 10 50 50]);
assert_isequal(k.OuterPosition, [-16 -9 104 93]);
%=============================================================================
w = uiswitch(f);
assert_isequal(w.Position, [100 100 45 20]);
assert_isequal(w.OuterPosition, [79 100 88 20]);
w = uiswitch(f, 'Orientation', 'vertical');
assert_isequal(w.Position, [100 100 20 45]);
assert_isequal(w.OuterPosition, [99 80 22 85]);
w = uiswitch(f, 'Position', [100 100 100 30]);
assert_isequal(w.Position, [100 100 67.5 30]);
assert_isequal(w.OuterPosition, [79 100 110.5 30]);
w = uiswitch(f, 'Position', [100 100 40 90]);
assert_isapprox(w.Position, [100 100 40 160 / 9], 1e-12);
w = uiswitch(f);
w.InnerPosition = [10 10 100 30];
assert_isequal(w.Position, [10 10 67.5 30]);
w.Orientation = 'vertical';
assert_isequal(w.Position, [10 10 30 67.5]);
w.Orientation = 'horizontal';
assert_isequal(w.Position, [10 10 67.5 30]);
%=============================================================================
t = uiswitch(f, 'toggle');
assert_isequal(t.Position, [100 100 20 45]);
assert_isequal(t.OuterPosition, [100 79 20 87]);
t = uiswitch(f, 'rocker', 'Orientation', 'horizontal');
assert_isequal(t.Position, [100 100 45 20]);
assert_isequal(t.OuterPosition, [80 99 85 21]);
t = uiswitch(f, 'toggle');
t.Position = [10 10 100 30];
assert_isapprox(t.Position, [10 10 40 / 3 30], 1e-12);
delete(f);
%=============================================================================
function failed = setFails(h, name, value)
  failed = false;
  try
    set(h, name, value);
  catch
    failed = true;
  end
end
%=============================================================================
