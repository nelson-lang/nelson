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
% A numeric field refuses a typed value outside Limits, at an excluded limit
% (LowerLimitInclusive / UpperLimitInclusive 'off'), a text that is not a number, and an
% empty text unless AllowEmpty is 'on'. RoundFractionalValues rounds the entry. A text
% field refuses an entry outside CharacterLimits. A refused entry keeps Value and runs no
% callback.
%=============================================================================
function test_uieditfield_entry_validation()
  global CHANGES
  CHANGES = 0;
  uf = uifigure('Visible', 'off');
  e = uieditfield(uf, 'numeric', 'Limits', [0 1], 'Value', 0.5, ...
    'ValueChangedFcn', @(src, evt) count_change());
  nelson.graphics.internal.webUicontrolAction(e, 0, '0.25');
  assert_isequal(e.Value, 0.25);
  nelson.graphics.internal.webUicontrolAction(e, 0, '0');
  assert_isequal(e.Value, 0);
  nelson.graphics.internal.webUicontrolAction(e, 0, '2');
  assert_isequal(e.Value, 0);
  nelson.graphics.internal.webUicontrolAction(e, 0, 'abc');
  assert_isequal(e.Value, 0);
  nelson.graphics.internal.webUicontrolAction(e, 0, '');
  assert_isequal(e.Value, 0);
  e.LowerLimitInclusive = 'off';
  e.Value = 0.5;
  nelson.graphics.internal.webUicontrolAction(e, 0, '0');
  assert_isequal(e.Value, 0.5);
  e.UpperLimitInclusive = 'off';
  nelson.graphics.internal.webUicontrolAction(e, 0, '1');
  assert_isequal(e.Value, 0.5);
  nelson.graphics.internal.webUicontrolAction(e, 0, '0.75');
  assert_isequal(e.Value, 0.75);
  drain_callbacks();
  assert_isequal(CHANGES, 3);
  %---------------------------------------------------------------------------
  r = uieditfield(uf, 'numeric', 'RoundFractionalValues', 'on', 'Limits', [0 10]);
  nelson.graphics.internal.webUicontrolAction(r, 0, '2.6');
  assert_isequal(r.Value, 3);
  nelson.graphics.internal.webUicontrolAction(r, 0, '10.4');
  assert_isequal(r.Value, 10);
  %---------------------------------------------------------------------------
  a = uieditfield(uf, 'numeric', 'AllowEmpty', 'on', 'Value', 4);
  nelson.graphics.internal.webUicontrolAction(a, 0, '  ');
  assert_isequal(a.Value, []);
  nelson.graphics.internal.webUicontrolAction(a, 0, '7');
  assert_isequal(a.Value, 7);
  %---------------------------------------------------------------------------
  sp = uispinner(uf, 'Limits', [1 5], 'Value', 2, 'RoundFractionalValues', 'on');
  nelson.graphics.internal.webUicontrolAction(sp, 0, '3.4');
  assert_isequal(sp.Value, 3);
  nelson.graphics.internal.webUicontrolAction(sp, 0, '9');
  assert_isequal(sp.Value, 3);
  %---------------------------------------------------------------------------
  t = uieditfield(uf, 'text', 'CharacterLimits', [2 4], 'Value', 'ab');
  nelson.graphics.internal.webUicontrolAction(t, 0, 'abcd');
  assert_isequal(t.Value, 'abcd');
  nelson.graphics.internal.webUicontrolAction(t, 0, 'abcde');
  assert_isequal(t.Value, 'abcd');
  nelson.graphics.internal.webUicontrolAction(t, 0, 'a');
  assert_isequal(t.Value, 'abcd');
  delete(uf);
  clear global CHANGES
end
%=============================================================================
function count_change()
  global CHANGES
  CHANGES = CHANGES + 1;
end
%=============================================================================
function drain_callbacks()
  for k = 1:8
    drawnow();
  end
end
%=============================================================================
