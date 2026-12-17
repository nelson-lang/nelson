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
% border colors of the panels and button groups, by kind of figure
grey = [125 125 125] / 255;
uf = uifigure('Visible', 'off');
bg = uibuttongroup(uf);
p = uipanel(uf);
assert_isapprox(bg.BorderColor, grey, 1e-6);
assert_isapprox(bg.HighlightColor, grey, 1e-6);
assert_isapprox(p.BorderColor, grey, 1e-6);
assert_isequal(bg.ShadowColor, [0.7 0.7 0.7]);
assert_isequal(p.ShadowColor, [0.7 0.7 0.7]);
delete(uf);
f = figure('Visible', 'off');
bg2 = uibuttongroup(f);
p2 = uipanel(f);
assert_isequal(bg2.BorderColor, [1 1 1]);
assert_isequal(bg2.HighlightColor, [1 1 1]);
assert_isapprox(p2.BorderColor, grey, 1e-6);
assert_isequal(bg2.ShadowColor, [0.7 0.7 0.7]);
p2.ShadowColor = [1 0 0];
assert_isequal(p2.ShadowColor, [1 0 0]);
% the tabs of a figure write in the font of the figure controls
t = uitab(uitabgroup(f));
if ispc()
  expectedFont = 'MS Sans Serif';
else
  expectedFont = 'Helvetica';
end
assert_isequal(t.FontName, expectedFont);
close(f);
uf = uifigure('Visible', 'off');
t2 = uitab(uitabgroup(uf));
assert_isequal(t2.FontName, 'Helvetica');
delete(uf);
%=============================================================================
