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
% a current axes given to the figure rises above the other axes, as axes(ax) does
f = figure('Visible', 'off');
a = axes(f);
b = axes(f);
asserts.isequal(f.Children(1), b);
axes(a);
asserts.isequal(f.Children(1), a);
set(f, 'CurrentAxes', b);
asserts.isequal(f.Children(1), b);
f.CurrentAxes = a;
asserts.isequal(f.Children(1), a);
asserts.isequal(gca(), a);
% the stacking order can then be changed without changing the current axes
uistack(b, 'top');
asserts.isequal(f.Children(1), b);
asserts.isequal(gca(), a);
%=============================================================================
% UI components stay above the axes
c = uicontrol(f, 'Style', 'pushbutton');
set(f, 'CurrentAxes', b);
asserts.isequal(f.Children(1), c);
asserts.isequal(f.Children(2), b);
close(f);
%=============================================================================
