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
% A key moves a slider uicontrol by SliderStep: the arrows by SliderStep(1) of the
% range, Page Up / Page Down by SliderStep(2), Home / End to Min / Max, within the range.
% Each move runs the Callback.
%=============================================================================
function test_uicontrol_slider_step()
  f = figure('Visible', 'off');
  s = uicontrol(f, 'Style', 'slider', 'Min', 0, 'Max', 20, 'Value', 10, ...
    'Position', [10 10 150 20], 'Callback', @(src, evt) set(f, 'UserData', src.Value));
  assert_isequal(s.SliderStep, [0.01 0.1]);
  __uicontrol_key_event__(s, 'up');
  drain_callbacks();
  assert_isapprox(s.Value, 10.2, 1e-12);
  assert_isapprox(f.UserData, 10.2, 1e-12);
  s.SliderStep = [0.1 0.25];
  __uicontrol_key_event__(s, 'left');
  assert_isapprox(s.Value, 8.2, 1e-12);
  __uicontrol_key_event__(s, 'right');
  assert_isapprox(s.Value, 10.2, 1e-12);
  __uicontrol_key_event__(s, 'pageup');
  assert_isapprox(s.Value, 15.2, 1e-12);
  __uicontrol_key_event__(s, 'pageup');
  assert_isequal(s.Value, 20);
  __uicontrol_key_event__(s, 'pagedown');
  assert_isequal(s.Value, 15);
  __uicontrol_key_event__(s, 'home');
  assert_isequal(s.Value, 0);
  __uicontrol_key_event__(s, 'down');
  assert_isequal(s.Value, 0);
  __uicontrol_key_event__(s, 'end');
  drain_callbacks();
  assert_isequal(s.Value, 20);
  assert_isequal(f.UserData, 20);
  close(f);
end
%=============================================================================
function drain_callbacks()
  for k = 1:8
    drawnow();
  end
end
%=============================================================================
