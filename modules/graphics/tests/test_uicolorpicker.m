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
% uicolorpicker: Value as an RGB triplet, color names, picking a color
uf = uifigure('Visible', 'off');
cp = uicolorpicker(uf);
assert_isequal(cp.Type, 'uicolorpicker');
assert_isequal(cp.Value, [1 0 0]);
assert_isequal(cp.Position, [100 100 38 22]);
assert_isapprox(cp.BackgroundColor, [0.9608 0.9608 0.9608], 1e-4);
assert_isequal(cp.Icon, '');
assert_isfalse(any(strcmp(properties(cp), 'Units')));
%=============================================================================
cp.Value = 'blue';
assert_isequal(cp.Value, [0 0 1]);
cp.Value = '#00ff00';
assert_isequal(cp.Value, [0 1 0]);
failed = false;
try
  cp.Value = [2 0 0];
catch
  failed = true;
end
assert_istrue(failed);
%=============================================================================
c = controlOfStyle(jsondecode(nelson.graphics.internal.webDisplayList(uf)), 'colorpicker');
assert_isequal(c.text, 'rgb(0,255,0)');
%=============================================================================
% a picked color updates Value, then ValueChangedFcn sees both values
cp.ValueChangedFcn = @(src, event) set(src, 'UserData', [event.PreviousValue; event.Value]);
nelson.graphics.internal.webUicontrolAction(cp, 0, '#336699');
drawnow();
assert_isapprox(cp.Value, [0.2 0.4 0.6], 1e-12);
assert_isapprox(cp.UserData, [0 1 0; 0.2 0.4 0.6], 1e-12);
delete(uf);
%=============================================================================
%=============================================================================
function c = controlOfStyle(dl, style)
  c = [];
  controls = dl.controls;
  for k = 1:numel(controls)
    if iscell(controls)
      item = controls{k};
    else
      item = controls(k);
    end
    if strcmp(item.style, style)
      c = item;
      return
    end
  end
end
%=============================================================================
