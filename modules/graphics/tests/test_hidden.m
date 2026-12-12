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
m = mesh(ax, peaks(5));
assert_isequal(m.FaceColor, [1 1 1]);
hidden(ax, 'off');
assert_isequal(m.FaceColor, 'none');
hidden(ax, 'on');
assert_isequal(m.FaceColor, [1 1 1]);
hidden(ax);
assert_isequal(m.FaceColor, 'none');
hidden(ax);
assert_isequal(m.FaceColor, [1 1 1]);
hidden off
assert_isequal(m.FaceColor, 'none');
hidden ON
assert_isequal(m.FaceColor, [1 1 1]);
% a colored face and a surface are left as they are
m.FaceColor = [0 1 0];
hidden(ax, 'off');
assert_isequal(m.FaceColor, [0 1 0]);
s = surf(ax, peaks(4));
hidden(ax, 'off');
assert_isequal(s.FaceColor, 'flat');
p = patch(ax, [0 1 1], [0 0 1], 'r');
hidden(ax, 'off');
assert_isequal(p.FaceColor, [1 0 0]);
%=============================================================================
assert_checkerror('hidden(ax, ''foo'');', _('Option must be ''on'' or ''off''.'), 'Nelson:hidden:invalidOption');
assert_checkerror('hidden(f, ''on'');', _('First argument must be an axes.'), 'Nelson:hidden:invalidAxes');
close(f);
%=============================================================================
