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
f = figure('Visible', 'off');
ax = axes(f);
title(ax, 'T');
ylabel(ax, 'Y');
t = text(ax, 1, 1, 'a');
u = uicontrol(f, 'Style', 'text', 'String', 'u');
c = colorbar(ax);
fontname(f, 'Courier New');
names = {ax.FontName, ax.Title.FontName, ax.YLabel.FontName, t.FontName, u.FontName, c.FontName};
assert_isequal(unique(names), {'Courier New'});
% default: ui controls have their own font
fontname(f, 'default');
assert_isequal(ax.FontName, 'Helvetica');
assert_isequal(ax.YLabel.FontName, 'Helvetica');
if ispc()
  assert_isequal(u.FontName, 'MS Sans Serif');
else
  assert_isequal(u.FontName, 'Helvetica');
end
% only the objects given, and the current figure by default
fontname(t, 'Arial');
assert_isequal(t.FontName, 'Arial');
assert_isequal(ax.FontName, 'Helvetica');
fontname("Times");
assert_isequal(ax.FontName, 'Times');
msg = 'Value must be a character vector or string scalar.';
assert_checkerror('fontname(f, 5)', msg, 'Nelson:fontname:invalidName');
close(f);
%=============================================================================
