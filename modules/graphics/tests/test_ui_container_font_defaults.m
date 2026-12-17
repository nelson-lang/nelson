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
% Panels, button groups and tables use the font of the figure controls in a figure,
% and 12 pixels in a uifigure. A FontUnits change converts FontSize. A uiaxes keeps
% FontSizeMode 'auto' with its 12 pixels.
%=============================================================================
f = figure('Visible', 'off');
objects = {uicontrol(f), uipanel(f), uibuttongroup(f), uitable(f)};
if ispc()
  expectedFont = 'MS Sans Serif';
else
  expectedFont = 'Helvetica';
end
for k = 1:numel(objects)
  assert_isequal(objects{k}.FontName, expectedFont);
  assert_isequal(objects{k}.FontSize, 8);
  assert_isequal(objects{k}.FontUnits, 'points');
end
p = uipanel(f);
p.FontUnits = 'pixels';
assert_isapprox(p.FontSize, 32 / 3, 1e-12);
t = uitable(f);
t.FontUnits = 'pixels';
assert_isapprox(t.FontSize, 32 / 3, 1e-12);
close(f);
%=============================================================================
uf = uifigure('Visible', 'off');
objects = {uipanel(uf), uibuttongroup(uf), uitable(uf)};
for k = 1:numel(objects)
  assert_isequal(objects{k}.FontName, 'Helvetica');
  assert_isequal(objects{k}.FontSize, 12);
  assert_isequal(objects{k}.FontUnits, 'pixels');
end
p = uipanel(uf);
p.FontUnits = 'points';
assert_isapprox(p.FontSize, 9, 1e-12);
q = uipanel(uf);
set(q, 'FontUnits', 'points', 'FontSize', 20);
assert_isequal(q.FontSize, 20);
%=============================================================================
a = uiaxes(uf);
assert_isequal(a.FontSizeMode, 'auto');
assert_isequal(a.FontSize, 12);
assert_isequal(a.FontUnits, 'pixels');
a.FontSize = 14;
assert_isequal(a.FontSizeMode, 'manual');
b = uiaxes(uf, 'FontSize', 20);
assert_isequal(b.FontSizeMode, 'manual');
delete(uf);
%=============================================================================
